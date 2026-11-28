(ns hive-mcp.channel.wrap-receipt
  "Pure projection over a wrap receipt journal plus the thin I/O boundary.

   DESIGN 20261128022024-433bd72c + ALL FIVE DELTAS of 20261128022332-45c11773.

   Monotone terminal states. Repeated non-consuming reads. Exact owner/job
   lookup only. Degraded acceptance still runs the work. Live sibling
   recovery (pid-based). Shared journal mechanism via journal-core."
  (:require [hive-mcp.channel.wrap-receipt-journal :as j]
            [hive-mcp.channel.journal-core :as jc]
            [malli.core :as m]))

;; ---------------------------------------------------------------- id

(defn new-job-id
  "Mint a fresh wrap job id."
  []
  (str "wrap-" (random-uuid)))

(m/=> new-job-id [:=> [:cat] [:string {:min 1}]])

;; ---------------------------------------------------------------- boundary: record

(defn record-accepted!
  "Journal that `owner` accepted `job-id` with `meta`. Returns {:durable? bool :degraded reason-or-nil}.

   Idempotent: if an :accepted record for [owner job-id] already exists,
   appends nothing and returns {:durable? true :degraded nil :already-accepted? true}.

   Degraded path (Delta 3): the append failed, but the work still runs.
   Returns {:durable? false :degraded <<reason>> :already-accepted? false}.

   `meta` keys: :directory :project-id :agent-id :kind."
  [owner job-id meta]
  (let [existing (->> (j/read-records)
                      (filter (fn [r] (and (= :accepted (:op r))
                                          (= owner (:owner r))
                                          (= job-id (:job-id r)))))
                      first)]
    (if existing
      {:durable? true :degraded nil :already-accepted? true}
      (let [ok? (j/record-accepted! owner job-id meta)]
        (if ok?
          {:durable? true :degraded nil :already-accepted? false}
          ;; Delta 3: the degraded reason is ALWAYS typed. The latch explains
          ;; a real disk failure; a seamed/replaced append that simply answered
          ;; false never reached `append!`, so no latch was set. Reporting
          ;; :durable? false with a nil reason would hand the caller an
          ;; untyped failure it cannot distinguish from success-with-no-detail.
          {:durable? false
           :degraded (or (-> (jc/status j/default-path-sub) :degraded)
                         "the acceptance append answered false without latching a cause")
           :already-accepted? false})))))

(m/=> record-accepted! [:=> [:cat :string :string :map] [:map [:durable? :boolean] [:degraded [:maybe :string]] [:already-accepted? :boolean]]])

(defn record-stage!
  "Journal that `owner`'s `job-id` reached `stage`."
  [owner job-id stage]
  (j/record-stage! owner job-id stage))

(defn record-completed!
  "Journal that `owner`'s `job-id` completed."
  [owner job-id result-map]
  (j/record-completed! owner job-id result-map))

(defn record-failed!
  "Journal that `owner`'s `job-id` failed at `stage` with `error`."
  [owner job-id {:keys [stage error]}]
  (j/record-failed! owner job-id {:stage stage :error error}))

;; ---------------------------------------------------------------- pure projection

(def ^:const terminal-ops #{:completed :failed})

(defn- derived-state
  "Monotone derivation from the latest record for [owner job-id].
   A terminal state is never demoted by a later record.

   Returns one of:
     nil               - no record found (absent)
     :accepted         - only :accepted, no terminal op
     :pending/harvest... :latest :stage stage (non-terminal)
     :completed        - terminal :completed without partial-failures
     :completed-partial - :completed with :partial-failures
     :failed           - terminal :failed
     :interrupted      - terminal :failed with {:stage :process-dropped}"
  [records owner job-id]
  (let [relevant (filter (fn [r] (and (= owner (:owner r)) (= job-id (:job-id r)))) records)
        ;; Find terminal record if any, maintaining order
        terminal (last (filter (fn [r] (terminal-ops (:op r))) relevant))
        latest   (last relevant)]
    (cond
      (nil? latest) nil

      (= :failed (:op terminal))
      (if (= :process-dropped (:stage terminal))
        :interrupted
        :failed)

      (= :completed (:op terminal))
      (if (:partial-failures terminal)
        :completed-partial
        :completed)

      (= :accepted (:op latest)) :accepted

      (= :stage (:op latest))
      (keyword (str "pending-" (name (:stage latest))))

      :else :accepted)))

(defn project
  "Pure. Project records into a receipt for [owner job-id]. Monotone:
   a terminal state is never demoted by a later record. The latest :stage
   wins while non-terminal. Nil when unknown."
  [records owner job-id]
  (let [relevant (filter (fn [r] (and (= owner (:owner r)) (= job-id (:job-id r)))) records)
        terminal (last (filter (fn [r] (terminal-ops (:op r))) relevant))
        accepted (first (filter #(= :accepted (:op %)) relevant))
        latest   (last relevant)
        state    (derived-state records owner job-id)]
    (when state
      (cond-> {:job-id job-id :owner owner :state state}
        latest
        ;; :accepted-at is the ACCEPTANCE time, read from the :accepted record.
        ;; Reading it from the latest record made it drift forward on every
        ;; stage append, so a caller polling never saw a stable start.
        (assoc :accepted-at (:started-at accepted)
               :updated-at (or (:at latest) (:started-at latest)))

        (and terminal (= :completed (:op terminal)))
        (assoc :summary-id (:summary-id terminal)
               :created-ids (:created-ids terminal)
               :stats (:stats terminal)
               :skipped (:skipped terminal)
               :partial-failures (:partial-failures terminal))

        (and terminal (= :failed (:op terminal)))
        (assoc :failed-stage (:stage terminal)
               :error (:error terminal))))))

(m/=> project [:=> [:cat [:sequential :map] :string :string] [:maybe :map]])

;; ---------------------------------------------------------------- read-only lookup

(defn lookup
  "Read-only lookup for [owner job-id]. Touches nothing: no prune, no mark,
   no cursor, no TTL. Safe to poll.

   Returns nil when the job is unknown."
  [owner job-id]
  (project (j/read-records) owner job-id))

(m/=> lookup [:=> [:cat :string :string] [:maybe :map]])

;; ---------------------------------------------------------------- recovery

(def ^:const start-time-tolerance-ms
  "How far the recorded process start time may differ from the OS answer and
   still be the same process. Two sources (RuntimeMXBean vs ProcessHandle.info)
   round differently by a few ms; seconds apart is a different process."
  5000)

(def ^:dynamic *pid-alive*
  "The liveness port: one `instance` -> boolean. Rebound by tests (Delta 4
   case 24 injects an answer that throws, and a stubbed-alive sibling). The
   production value reads the OS."
  (fn [{:keys [pid started-at]}]
    (try
      (let [^java.util.Optional h (java.lang.ProcessHandle/of (long pid))]
        (if-not (.isPresent h)
          false
          (let [^java.lang.ProcessHandle p (.get h)]
            (cond
              (not (.isAlive p)) false
              ;; No recorded start time: fall back to liveness alone.
              (nil? started-at) true
              :else (let [recorded (long started-at)
                          actual   (some-> (.info p) (.startInstant) (.toEpochMilli))]
                      (if (nil? actual)
                        true
                        (<= (Math/abs (- (long actual) recorded))
                            (long start-time-tolerance-ms))))))))
      (catch Throwable _ true))))

(defn pid-alive?
  "True when the recorded `instance` is a live process that is STILL THE SAME
   process that journalled the row.

   A pid alone is not identity: the OS reuses process numbers, and a reused
   pid read as the original would report a dead job as :accepted-live forever,
   so recover! would bury nothing and the caller would poll a corpse. The
   recorded process start time settles it: same pid, wildly different start
   time is a DIFFERENT process wearing the number, hence dead for our purposes.

   FAIL-OPEN: the catch answers alive, so an unreadable OS answer can never
   fabricate a death and a live sibling is never killed on paper."
  [inst]
  ;; FAIL-OPEN AT THE CALL SITE, not only inside the default port: a port that
  ;; throws (a replaced impl, a permissions error, a JVM without /proc) must
  ;; still classify as alive. Otherwise the exception escapes recover!, which
  ;; would abort the WHOLE reconciliation instead of leaving one row alone, and
  ;; a live sibling could be buried on paper by a later pass.
  (try (boolean (*pid-alive* inst))
       (catch Throwable _ true)))

(defn recover!
  "Startup reconciler: for each :accepted row with no terminal whose pid is
   not the current process and not still alive, append ONE :failed
   {:stage :process-dropped}. Idempotent: if such a record already exists for
   that job, append nothing. Never re-executes anything.

   Returns the count of :process-dropped records appended."
  []
  (let [records (j/read-records)
        me      (j/instance-identity)
        my-pid  (long (:pid me))
        ;; Every accepted job-id per owner
        accepted (filter #(= :accepted (:op %)) records)
        ;; Which [owner job-id] pairs have a terminal
        terminal-pairs (into #{}
                             (map (fn [r] [(:owner r) (:job-id r)]))
                             (filter #(terminal-ops (:op %)) records))
        ;; Which were already process-dropped
        dropped-pairs (into #{}
                            (map (fn [r] [(:owner r) (:job-id r)]))
                            (filter #(and (= :failed (:op %))
                                          (= :process-dropped (:stage %)))
                                    records))
        ;; Non-terminal, not already dropped
        candidates (remove (fn [r]
                             (let [k [(:owner r) (:job-id r)]]
                               (or (terminal-pairs k) (dropped-pairs k))))
                           accepted)
        ;; Same PROCESS (pid AND start time) -> leave, this instance wrote it.
        ;; A live sibling -> leave. Everything else, including a pid that was
        ;; reused by an unrelated process, is dead and buried exactly once.
        ;; Comparing pid alone would leave a reused-pid row :accepted forever.
        same-process? (fn [inst]
                        (and inst
                             (= (long (:pid inst)) my-pid)
                             (= (:started-at inst) (:started-at me))))
        bury (filter (fn [r]
                       (let [inst (:instance r)]
                         (and (some? (:pid inst))
                              (not (same-process? inst))
                              (not (pid-alive? inst)))))
                     candidates)]
    (doseq [r bury]
      (record-failed! (:owner r) (:job-id r) {:stage :process-dropped
                                              :error "the coordinator that accepted this job is no longer running"}))
    (count bury)))

(m/=> recover! [:=> [:cat] [:int {:min 0}]])

;; ---------------------------------------------------------------- compaction

(def ^:const default-retention-days
  "How many days terminal receipts are kept before compaction drops them."
  7)

(defn compact!
  "Compact the journal: terminal receipts whose `:at` is older than
   `retention-days` ago are dropped; non-terminal never dropped.
   Bounds the file without making a recent status query answer unknown."
  ([]
   (compact! default-retention-days))
  ([retention-days]
   (let [records (j/read-records)
         cutoff (- (System/currentTimeMillis) (* retention-days 24 3600 1000))
         keep? (fn [r]
                 (or (not (terminal-ops (:op r)))
                     (>= (:at r 0) cutoff)))
         to-keep (filterv keep? records)]
     (j/compact! to-keep))))

(m/=> compact! [:=> [:cat [:maybe [:int {:min 0}]]] [:maybe [:int {:min 0}]]])
