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
          {:durable? false :degraded (-> (jc/status j/default-path-sub) :degraded) :already-accepted? false})))))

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
        latest   (last relevant)
        state    (derived-state records owner job-id)]
    (when state
      (cond-> {:job-id job-id :owner owner :state state}
        latest
        (assoc :accepted-at (:started-at latest)
               :updated-at (:at latest))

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

(defn- pid-alive?
  "True when `pid` names a live OS process. FAIL-OPEN: the catch answers
   alive, so an unreadable OS answer can never fabricate a death and a live
   sibling is never killed on paper. From tools/kanban/claim.clj:127-129."
  [pid]
  (try (let [^java.util.Optional h (java.lang.ProcessHandle/of (long pid))]
         (and (.isPresent h) (.isAlive ^java.lang.ProcessHandle (.get h))))
       (catch Throwable _ true)))

(defn recover!
  "Startup reconciler: for each :accepted row with no terminal whose pid is
   not the current process and not still alive, append ONE :failed
   {:stage :process-dropped}. Idempotent: if such a record already exists for
   that job, append nothing. Never re-executes anything.

   Returns the count of :process-dropped records appended."
  []
  (let [records (j/read-records)
        my-pid  (long (.pid (java.lang.ProcessHandle/current)))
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
        ;; Filter: same pid -> leave; different pid, still alive -> leave
        bury (filter (fn [r]
                       (let [pid (:pid (:instance r))]
                         (when pid
                           (and (not= pid my-pid)
                                (not (pid-alive? pid))))))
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

(m/=> compact! [:=> [:cat] [:maybe [:int {:min 0}]]])
