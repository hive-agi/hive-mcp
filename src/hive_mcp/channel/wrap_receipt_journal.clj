(ns hive-mcp.channel.wrap-receipt-journal
  "Receipt journal: append-only ledger with ops :accepted, :stage, :completed,
   :failed. Built on hive-mcp.channel.journal-core so the append/read/compact
   discipline is shared with async-result-journal.

   DESIGN 20261128022024-433bd72c + Deltas 20261128022332-45c11773.

   Key = [owner job-id], per Delta 1: owner comes from the trusted transport
   context, never from payload."
  (:require [hive-mcp.channel.journal-core :as jc]
            [malli.core :as m]))

(def ^:const default-path-sub
  "The journal file lives under the data root, beside async-result."
  "wrap-receipts/journal.edn")

;; ---------------------------------------------------------------- instance

(defonce ^:private instance
  ;; The identity of THIS JVM, computed once. Delta 4 needs pid AND a start
  ;; time: a bare pid cannot tell a live sibling from an unrelated process
  ;; that later reused the number. The previous :session-id was
  ;; (System/identityHashCode (Thread/currentThread)) — not a session id at
  ;; all, and different on every thread that journalled.
  (let [rt (java.lang.management.ManagementFactory/getRuntimeMXBean)]
    {:pid (long (.pid (java.lang.ProcessHandle/current)))
     :started-at (.getStartTime rt)
     :session-id (str (java.util.UUID/randomUUID))}))

(defn instance-identity
  "Stable per-JVM {:pid :started-at :session-id}. Used by recover! to tell a
   live sibling from a crash and from a PID later reused."
  []
  instance)

(m/=> instance-identity [:=> [:cat] [:map [:pid :int] [:started-at :int] [:session-id :string]]])

;; ---------------------------------------------------------------- ops

(defn record-accepted!
  "Journal that `owner` accepted `job-id` with the given `meta` map
   (at least {:directory :project-id :agent-id :kind}).

   Carries the pid, process start time and session id of THIS JVM so
   recover! can distinguish a live sibling (Delta 4). The instance is never
   taken from `meta`: a caller may describe the job, never claim another
   process wrote it. Returns true when the record reached the file."
  [owner job-id {:keys [directory project-id agent-id kind started-at]}]
  (jc/append-seamed!
   default-path-sub
   {:op :accepted :owner owner :job-id job-id
    :directory directory :project-id project-id :agent-id agent-id :kind kind
    :instance (instance-identity)
    :started-at (or started-at (System/currentTimeMillis))}))

(m/=> record-accepted! [:=> [:cat :string :string :map] :boolean])

(defn record-stage!
  "Journal that `job-id` for `owner` entered `stage`.
   Stage in #{:harvest :crystallize :summarize :notify :evict}."
  [owner job-id stage]
  (jc/append-seamed!
   default-path-sub
   {:op :stage :owner owner :job-id job-id :stage stage
    :at (System/currentTimeMillis)}))

(m/=> record-stage! [:=> [:cat :string :string :any] :boolean])

(defn record-completed!
  "Journal that `job-id` for `owner` completed with the given result map
   (at least {:summary-id ...} or {:created-ids ...} or {:stats ...})."
  [owner job-id result-map]
  (jc/append-seamed!
   default-path-sub
   (merge {:op :completed :owner owner :job-id job-id
           :at (System/currentTimeMillis)}
          result-map)))

(m/=> record-completed! [:=> [:cat :string :string [:or :map :nil]] :boolean])

(defn record-failed!
  "Journal that `job-id` for `owner` failed at `stage` with the given `error`."
  [owner job-id {:keys [stage error]}]
  (jc/append-seamed!
   default-path-sub
   {:op :failed :owner owner :job-id job-id :stage stage :error (str error)
    :at (System/currentTimeMillis)}))

(m/=> record-failed! [:=> [:cat :string :string :map] :boolean])

;; ---------------------------------------------------------------- read

(defn read-records
  "Every readable receipt record in the journal, in order. Never throws."
  []
  (jc/read-records-seamed default-path-sub))

(m/=> read-records [:=> [:cat] [:vector :map]])

;; ---------------------------------------------------------------- compact

(defn compact!
  "Rewrite the journal so it carries only `records-to-keep`."
  [records-to-keep]
  (jc/compact-impl! default-path-sub records-to-keep))

(m/=> compact! [:=> [:cat [:sequential :map]] [:maybe [:int {:min 0}]]])
