(ns hive-mcp.tools.swarm.channel
  "Channel-based event management for swarm task tracking via core.async and NATS."
  (:require [clojure.core.async :as async :refer [go-loop <!]]
            [hive-dsl.bounded-atom :refer [bounded-atom bput! bget bclear! register-sweepable! sweep!]]
            [hive-dsl.result :refer [rescue]]
            [taoensso.timbre :as log]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; Event journal — FIFO eviction, 1000 entries, 1hr TTL.
;; Events are write-heavy, read-on-demand. FIFO suits journal semantics.
(defonce ^:private event-journal
  (bounded-atom {:max-entries 1000
                 :ttl-ms 3600000    ;; 1 hour
                 :eviction-policy :fifo}))
(register-sweepable! event-journal :event-journal)

;; Dispatched-task registry — ids minted by a JVM-side dispatch.
;; FIFO eviction, 1000 entries, 24hr TTL. Each entry holds when the task was
;; dispatched and, when the dispatcher named it, the ling it went to.
(defonce ^:private dispatched-tasks
  (bounded-atom {:max-entries 1000
                 :ttl-ms 86400000   ;; 24 hours
                 :eviction-policy :fifo}))
(register-sweepable! dispatched-tasks :dispatched-tasks)

;; Channel subscriptions — keyed by event-type keyword.
;; Max 50 entries (typically only 3 event types). No TTL — subs live until stop.
(defonce ^:private channel-subscriptions
  (bounded-atom {:max-entries 50
                 :eviction-policy :fifo}))
(register-sweepable! channel-subscriptions :channel-subscriptions)

(defn- try-require-channel
  "Attempt to require the channel namespace, returns true if available."
  []
  (rescue false
          (require 'hive-mcp.channel.core)
          true))

(defn- channel-subscribe!
  "Subscribe to an event type if channel is available."
  [event-type]
  (when (try-require-channel)
    (when-let [subscribe-fn (resolve 'hive-mcp.channel.core/subscribe!)]
      (subscribe-fn event-type))))

(defn- handle-task-completed
  "Handle task-completed event from channel."
  [event]
  (let [task-id (get event "task-id")
        slave-id (get event "slave-id")
        result (get event "result")
        timestamp (get event "timestamp")]
    (log/info "Channel: task-completed" task-id "from" slave-id)
    (bput! event-journal (str task-id)
           {:status "completed"
            :result result
            :slave-id slave-id
            :timestamp (or timestamp (System/currentTimeMillis))})))

(defn- handle-task-failed
  "Handle task-failed event from channel."
  [event]
  (let [task-id (get event "task-id")
        slave-id (get event "slave-id")
        error (get event "error")
        timestamp (get event "timestamp")]
    (log/info "Channel: task-failed" task-id "from" slave-id ":" error)
    (bput! event-journal (str task-id)
           {:status "failed"
            :error error
            :slave-id slave-id
            :timestamp (or timestamp (System/currentTimeMillis))})))

(defn- handle-prompt-shown
  "Handle prompt-shown event from channel."
  [event]
  (let [slave-id (get event "slave-id")
        _prompt (get event "prompt")
        _timestamp (get event "timestamp")]
    (log/info "Channel: prompt-shown from" slave-id)
    ;; For now just log - could add to a prompts journal if needed
    ))

(defn start-channel-subscriptions!
  "Start listening for swarm events via channel subscriptions.
   Stores event-type -> sub-ch in bounded map atom for proper unsubscribe on stop."
  []
  (when (try-require-channel)
    (log/info "Starting channel subscriptions for swarm events...")

    ;; Subscribe to task-completed
    (when-let [sub (channel-subscribe! :task-completed)]
      (bput! channel-subscriptions :task-completed sub)
      (go-loop []
        (when-let [event (<! sub)]
          (handle-task-completed event)
          (recur))))

    ;; Subscribe to task-failed
    (when-let [sub (channel-subscribe! :task-failed)]
      (bput! channel-subscriptions :task-failed sub)
      (go-loop []
        (when-let [event (<! sub)]
          (handle-task-failed event)
          (recur))))

    ;; Subscribe to prompt-shown
    (when-let [sub (channel-subscribe! :prompt-shown)]
      (bput! channel-subscriptions :prompt-shown sub)
      (go-loop []
        (when-let [event (<! sub)]
          (handle-prompt-shown event)
          (recur))))

    (log/info "Channel subscriptions started")))

(defn stop-channel-subscriptions!
  "Stop all channel subscriptions. Uses channel/unsubscribe! to properly
   unsub from pub before closing channels."
  []
  (doseq [[event-type entry] @(:atom channel-subscriptions)]
    (let [sub-ch (:data entry)]
      (rescue nil
              (when-let [unsub-fn (requiring-resolve 'hive-mcp.channel.core/unsubscribe!)]
                (unsub-fn event-type sub-ch)))))
  (bclear! channel-subscriptions)
  (log/info "Channel subscriptions stopped"))

;; =============================================================================
;; Contracts
;; =============================================================================

(def TaskId
  "A task id; the bounded maps key it as (str task-id)."
  [:or :string :keyword :int])

(def BoundedPut
  "What a bounded-map write answers."
  [:map [:evicted-count [:int {:min 0}]] [:result :map]])

(m/=> check-event-journal [:=> [:cat [:maybe TaskId]] :any])

(m/=> clear-dispatched-tasks! [:=> [:cat] :nil])

(m/=> clear-event-journal! [:=> [:cat] :nil])

(m/=> dispatched-task? [:=> [:cat [:maybe TaskId]] :boolean])

(m/=> dispatched-at [:=> [:cat [:maybe TaskId]] [:maybe :int]])

(m/=> dispatched-ling [:=> [:cat [:maybe TaskId]] [:maybe :string]])

(def DispatchedRow
  "A dispatched task shaped like a swarm registry task row."
  [:map [:task/id :string] [:task/slave :string] [:task/started-at inst?]])

(m/=> dispatched-rows [:=> [:cat [:maybe TaskId]] [:vector DispatchedRow]])

(m/=> expire-event-journal! [:=> [:cat] [:map [:evicted-count :int] [:remaining [:int {:min 0}]]]])

(m/=> record-dispatched-task!
      [:function
       [:=> [:cat TaskId] BoundedPut]
       [:=> [:cat TaskId [:maybe TaskId]] BoundedPut]])

(m/=> record-task-result! [:=> [:cat TaskId [:maybe :map]] [:maybe BoundedPut]])

;; Boundary: answers the subscription go-loop's channel, or nil without a
;; channel layer; callers ignore it.
(m/=> start-channel-subscriptions! [:=> [:cat] :any])

(m/=> stop-channel-subscriptions! [:=> [:cat] :nil])

(defn check-event-journal
  "Check event journal for task completion, returns the event or nil."
  [task-id]
  (bget event-journal (str task-id)))

(defn clear-event-journal!
  "Clear all entries from the event journal."
  []
  (bclear! event-journal))

(defn expire-event-journal!
  "Evict the journal entries past their TTL and keep the rest, so a task
   result stays collectable for as long as the journal promises. Answers
   {:evicted-count n :remaining n}."
  []
  (select-keys (sweep! event-journal :event-journal) [:evicted-count :remaining]))

;; =============================================================================
;; Journal write port — single entry point for all external adapters
;; =============================================================================

(defn- write-to-journal!
  "Single write path into the event journal.
   Shared by all adapter-facing public fns (NATS, headless, etc.).
   DIP: callers depend on this abstraction, not on bput! directly."
  [task-id event-data]
  (bput! event-journal (str task-id) event-data))

(defn record-task-result!
  "Write a task result directly to the JVM event journal.
   Works without NATS or Emacs. Used by headless backends."
  [task-id result-map]
  (write-to-journal! task-id result-map))

;; =============================================================================
;; Dispatched-task registry port — which task ids this JVM handed out
;; =============================================================================

(defn record-dispatched-task!
  "Record TASK-ID as handed out by a JVM-side dispatch, to LING-ID when the
   dispatcher names it. The ling's registry row is retracted when its run
   ends; this entry is what still names the ling of an ended task.
   Bounded: FIFO eviction past 1000 ids, 24hr TTL."
  ([task-id] (record-dispatched-task! task-id nil))
  ([task-id ling-id]
   (bput! dispatched-tasks (str task-id)
          (cond-> {:dispatched-at (System/currentTimeMillis)}
            (some? ling-id) (assoc :ling-id (str ling-id))))))

(defn dispatched-task?
  "True when TASK-ID was recorded by `record-dispatched-task!` and not evicted."
  [task-id]
  (some? (bget dispatched-tasks (str task-id))))

(defn dispatched-at
  "Epoch ms at which TASK-ID was recorded by `record-dispatched-task!`, or nil
   when it was never recorded (or was evicted). A result read for the task
   from anywhere but the journal must be at least this new: anything older
   belongs to an earlier run of the same ling."
  [task-id]
  (some-> (bget dispatched-tasks (str task-id)) :dispatched-at long))

(defn dispatched-ling
  "The ling TASK-ID was dispatched to, or nil when nobody named it."
  [task-id]
  (:ling-id (bget dispatched-tasks (str task-id))))

(defn dispatched-rows
  "The tasks dispatched to LING-ID, as swarm registry task rows: what is left
   to read once the registry has retracted the ling and its tasks."
  [ling-id]
  (into []
        (keep (fn [[task-id {:keys [data]}]]
                (when (= (str ling-id) (:ling-id data))
                  {:task/id         task-id
                   :task/slave      (:ling-id data)
                   :task/started-at (java.util.Date. (long (:dispatched-at data)))})))
        @(:atom dispatched-tasks)))

(defn clear-dispatched-tasks!
  "Clear all entries from the dispatched-task registry."
  []
  (bclear! dispatched-tasks))
