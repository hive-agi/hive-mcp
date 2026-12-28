(ns hive-mcp.tools.swarm.collect
  "Swarm collect handler — JVM-first, Emacs-optional.

   Domain: retrieve a task result, with journal-immediate priority.
   Application: orchestrate poll strategy selection (emacs vs jvm).
   Infrastructure: Emacs eval and event-journal are injected via protocols.

   Bounded contexts:
   - Journal domain   → channel ns (pure atom reads/writes)
   - Emacs infra      → emacs.client (I/O adapter)
   - Strategy domain  → PollStrategy ADT (closed variant set)"
  (:require [hive-mcp.tools.swarm.core    :as core]
            [hive-mcp.tools.swarm.channel :as channel]
            [hive-spi.editor.services     :as svc]
            [hive-dsl.adt                 :refer [defadt adt-case]]
            [clojure.data.json            :as json]
            [taoensso.timbre              :as log]
            [hive-dsl.result              :as r :refer [rescue]]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Domain ADT — closed poll strategy set (OCP: extend by adding variants)
;; =============================================================================

(defadt PollStrategy
  "Closed set of strategies for collecting a task result.
   :strategy/emacs — delegate to Emacs swarm addon (fallback poll).
   :strategy/jvm   — pure JVM bounded-atom backoff poll. No Emacs required."
  :strategy/emacs
  :strategy/jvm)

(defn select-strategy
  "Determine the poll strategy. Pure selector. The default is :strategy/jvm:
   results land in the JVM event journal whether or not an Emacs daemon runs,
   so the JVM poll needs no vessel. The Emacs poll is taken only when the
   caller asks for it (`requested` \"emacs\" or :strategy/emacs) AND the swarm
   addon answers through `emacs-available?`."
  ([requested] (select-strategy requested core/swarm-addon-available?))
  ([requested emacs-available?]
   (let [want-emacs? (contains? #{"emacs" :emacs :strategy/emacs} requested)]
     (poll-strategy
      (if (and want-emacs? (emacs-available?)) :strategy/emacs :strategy/jvm)))))

;; =============================================================================
;; Response builders — one level of abstraction, one concern each (SRP)
;; =============================================================================

(defn chat-point->response
  "Pure: a journal event's chat point {:run-id :tip :resumable?} in the
   response's snake_case, shaped so run_id feeds spawn `resume` unchanged."
  [{:keys [run-id tip resumable?]}]
  {:run_id run-id :tip tip :resumable (boolean resumable?)})

(defn- build-journal-response
  "Build MCP response from event-journal entry."
  [task_id journal-event start-time via]
  (let [{:keys [status result error slave-id chat-point]} journal-event]
    (core/mcp-success
     (cond-> {:task_id   task_id
              :status    status
              :result    result
              :error     error
              :slave_id  slave-id
              :via       via
              :elapsed_ms (- (System/currentTimeMillis) start-time)}
       chat-point (assoc :chat_point (chat-point->response chat-point))))))

(defn- build-timeout-response
  "Build MCP response for collection timeout. `via` names the polling path."
  [task_id elapsed via]
  {:type "text"
   :text (json/write-str {:task_id    task_id
                          :status     "timeout"
                          :error      (format "Collection timed out after %dms (via: %s)" elapsed via)
                          :elapsed_ms elapsed})})

(defn- build-elisp-timeout-response
  "Build MCP response for an Elisp eval timeout."
  [task_id elapsed]
  {:type    "text"
   :text    (json/write-str {:task_id    task_id
                             :status     "error"
                             :error      "Elisp evaluation timed out"
                             :elapsed_ms elapsed})
   :isError true})

(defn- build-parse-error-response
  "Build MCP response when JSON parsing of Elisp output fails."
  [task_id elapsed raw-result]
  {:type    "text"
   :text    (json/write-str {:task_id    task_id
                             :status     "error"
                             :error      "Failed to parse elisp response"
                             :raw_result raw-result
                             :elapsed_ms elapsed})
   :isError true})

(defn- build-unknown-task-response
  "Build MCP response for a task id neither the journal, Emacs nor the
   dispatched-task registry knows."
  [task_id elapsed]
  {:type    "text"
   :text    (json/write-str {:task_id    task_id
                             :status     "error"
                             :error      (str "Unknown task id: " task_id)
                             :elapsed_ms elapsed})
   :isError true})

;; =============================================================================
;; Domain predicates — named, single-purpose (CLARITY + SLAP)
;; =============================================================================

(defn- terminal-status?
  "True when the parsed Elisp result represents a final (non-polling) state."
  [parsed]
  (contains? #{"completed" "timeout" "error"} (:status parsed)))

(defn- unknown-to-emacs?
  "True when Emacs answered that it holds no such task."
  [parsed]
  (and (= "error" (:status parsed))
       (= "Task not found" (:error parsed))))

(defn- parse-collect-result
  "Parse raw Elisp JSON string. Returns keyword-keyed map or nil on failure."
  [raw]
  (rescue nil (json/read-str raw :key-fn keyword)))

;; =============================================================================
;; Emacs infra adapter — one concern: execute a single Elisp poll round
;; =============================================================================

(defn- poll-once
  "Execute one Elisp poll against the swarm addon.
   Returns a final response map when done, nil when should keep polling.
   \"Task not found\" keeps polling only for an id the JVM dispatched;
   an id unknown to both Emacs and the JVM fails at once.
   SLAP: operates at infrastructure level — Elisp I/O only."
  [task_id timeout_ms start-time elisp-timeout]
  (let [elapsed (- (System/currentTimeMillis) start-time)
        {:keys [success result error timed-out]}
        (svc/invoke :vessel :dispatch {:op :swarm/collect :task-id task_id :timeout-ms timeout_ms} elisp-timeout)]
    (cond
      timed-out
      (build-elisp-timeout-response task_id elapsed)

      (not success)
      (core/mcp-error (str "Error: " error))

      :else
      (let [parsed (parse-collect-result result)]
        (cond
          (nil? parsed)          (build-parse-error-response task_id elapsed result)
          (unknown-to-emacs? parsed) (when-not (channel/dispatched-task? task_id)
                                       (build-unknown-task-response task_id elapsed))
          (terminal-status? parsed) (core/mcp-success parsed)
          (= "polling" (:status parsed)) nil  ;; continue polling
          :else                  (build-timeout-response task_id elapsed "unknown-status"))))))

;; =============================================================================
;; Poll strategies — each is a single-purpose loop (SRP, OCP via ADT dispatch)
;; =============================================================================

(defn- late-var
  "The var NS-STR/SYM, or nil when its namespace is not on the classpath.
   Resolved late so the swarm tool namespace adds no load edge to the
   transcript store it only reads when a headless result is collected."
  [ns-str sym]
  (rescue nil (requiring-resolve (symbol ns-str (name sym)))))

(defn- task->ling-id
  "Boundary: the ling id a task row names, else the one its dispatch recorded
   (the row is retracted when the run ends), or nil when neither knows it. A
   headless spawn registers its task under the ling id it starts, so this is
   the bridge from a task id to the run whose result is in the transcript
   store."
  [task-id]
  (or (rescue nil
              (when-let [get-task (late-var "hive-mcp.swarm.datascript.queries" :get-task)]
                (or (:task/slave (get-task task-id))
                    (:task/slave (get-task (str task-id))))))
      (channel/dispatched-ling task-id)))

(defn- transcript-ports
  "The transcript reading ports, resolved late: {:read (fn [agent-id] ->
   Result<[entry]>)} or nil when the transcript store is not on the
   classpath. A host without it answers nil, so the journal poll is unchanged."
  []
  (when-let [default-source (late-var "hive-mcp.agent.transcript-source" :default-source)]
    (when-let [read-entries (late-var "hive-mcp.agent.transcript-source" :read-entries)]
      (when-let [final-report (late-var "hive-mcp.agent.transcript-insight" :final-report)]
        {:read  #(read-entries (default-source) %)
         :report final-report}))))

(defn- ling-running?
  "True when a registered headless backend reports LING-ID's loop :running.
   Its transcript is then still being written, so its last assistant text is
   not a finished result and the journal poll keeps waiting. A host with no
   backend registry, or a ling that backend does not know, answers false."
  [ling-id]
  (boolean
   (rescue false
           (when-let [backend-for (late-var "hive-mcp.agent.ling.headless-registry" :get-headless-backend)]
             (when-let [get-slave (late-var "hive-mcp.swarm.datascript.queries" :get-slave)]
               (when-let [status-fn (late-var "hive-spi.addon.headless" :headless-status)]
                 (let [mode (:ling/spawn-mode (get-slave ling-id))]
                   (when-let [backend (and mode (backend-for mode))]
                     (= :running (:slave/status (status-fn backend {:id ling-id} nil)))))))))))

(defn- in-window-fn
  "The entry window predicate (fn [entry since-ms] -> bool), resolved late from
   the transcript insight namespace: the same `entry-in-window?` the
   transcript find verbs bound their reads with. An entry with no timestamp is
   outside any window. nil when the namespace is not on the classpath."
  []
  (late-var "hive-mcp.agent.transcript-insight" :entry-in-window?))

(defn entries-since
  "Pure: the transcript ENTRIES written at or after SINCE-MS, read through
   IN-WINDOW? (fn [entry since-ms] -> bool). A nil SINCE-MS keeps every entry.
   This is what binds a collected result to the task it answers: entries older
   than the task's dispatch belong to an earlier run of the same ling, and an
   entry that carries no timestamp cannot be shown to be newer, so it is
   dropped too."
  [entries since-ms in-window?]
  (if (nil? since-ms)
    (vec entries)
    (filterv #(in-window? % since-ms) entries)))

(defn event-from-entries
  "Pure: the journal-shaped event for a FINISHED run, read from its transcript
   ENTRIES through REPORT (a `final-report` fn). nil when the transcript holds
   no final assistant text, or when its last assistant turn only called tools
   (:ending \"tool-calls\": the run is mid-work, so its last text is not the
   result). `:chat-point` is attached when the report names the run, so a
   coordinator can resume it."
  [agent-id entries report]
  (let [rep (report agent-id entries)]
    (when (and (:final-text rep)
               (not= "tool-calls" (:ending rep)))
      (cond-> {:status   "completed"
               :result   (:final-text rep)
               :slave-id agent-id}
        (:final-run-id rep)
        (assoc :chat-point {:run-id (:final-run-id rep)
                            :tip (:final-turn rep)
                            :resumable? true})))))

(defn headless-run-result
  "Boundary: the finished-run result of a HEADLESS ling, read from its
   transcript when the event journal holds nothing for TASK-ID.

   A headless run that ended before its journal write landed (or whose journal
   entry was evicted) used to leave `collect` polling to its timeout: the
   operator's `agent collect task_id=<headless task>` answer was 'Collection
   timed out ... (via: jvm-poll)' for a run that had completed. The transcript
   store still holds the run: its final report IS the result.

   BOUND TO THE TASK. One transcript holds every run of a ling, so only the
   entries written at or after the task's dispatch (`:since-ms`, by default
   `channel/dispatched-at`) are read; the same time bound agent collect puts
   on a ling's task rows (tools.agent.lifecycle/current-run-tasks). A ling
   dispatched again after a finished run therefore answers nil (still
   pending), never the previous run's final text. A task with no recorded
   dispatch time is unbounded (a transcript-only id).

   TASK-ID is resolved to a ling id through the task row, else taken to BE the
   ling id (a spawn registers its task under the ling id it starts). Answers a
   journal-shaped event map {:status :result :slave-id :chat-point}, or nil
   when no transcript answers, nothing was written since the dispatch, or the
   ling is still running (its transcript is mid-write, so its last text is not
   a finished result).

   Ports (:task-ling :read :report :running? :in-window? :since-ms) are
   injected for a caller that has them; by default the swarm registry task
   row, the transcript store, the headless backend liveness and the dispatch
   registry, all resolved late so this namespace carries no load edge to any
   of them."
  ([task-id] (headless-run-result task-id {:default? true}))
  ([task-id {:keys [task-ling read report running? in-window?] :as opts}]
   (let [ports      (or (when (and read report) {:read read :report report})
                        (transcript-ports))
         running?   (or running? (when (:default? opts) ling-running?))
         since-ms   (if (contains? opts :since-ms)
                      (:since-ms opts)
                      (channel/dispatched-at task-id))
         in-window? (or in-window? (in-window-fn))
         ling-id    (or (when task-ling (task-ling task-id))
                        (task->ling-id task-id)
                        (some-> task-id str not-empty))]
     (when (and ports (:read ports) (:report ports) ling-id
                (or (nil? since-ms) in-window?))
       (when-not (and running? (running? ling-id))
         (rescue nil
                 (let [entries-res ((:read ports) ling-id)]
                   (when (r/ok? entries-res)
                     (let [entries (entries-since (:ok entries-res) since-ms in-window?)]
                       (when (seq entries)
                         (event-from-entries ling-id entries (:report ports))))))))))))

(def Port
  "A function-valued port: ifn?, generated as a few callables so the contract
   gate can sample both sides."
  [:fn {:gen/elements [(constantly nil) (constantly false) identity]} ifn?])

(def HeadlessPorts
  "headless-run-result ports: task-id -> ling-id, the transcript read and the
   final report, plus the liveness probe that keeps a still-running ling's
   mid-write transcript from reading as a finished result."
  [:maybe [:map
           [:task-ling {:optional true} [:maybe Port]]
           [:read {:optional true} [:maybe Port]]
           [:report {:optional true} [:maybe Port]]
           [:running? {:optional true} [:maybe Port]]
           [:in-window? {:optional true} [:maybe Port]]
           [:since-ms {:optional true} [:maybe :int]]
           [:default? {:optional true} [:maybe :boolean]]]])

(m/=> entries-since
      [:=> [:cat [:maybe [:sequential :map]] [:maybe :int] [:maybe Port]]
       [:vector :map]])

(m/=> headless-run-result
      [:function
       [:=> [:cat :any] [:maybe :map]]
       [:=> [:cat :any HeadlessPorts] [:maybe :map]]])

(m/=> event-from-entries
      [:=> [:cat :any [:maybe [:sequential :map]] ifn?] [:maybe :map]])

(defn- jvm-poll-loop
  "Poll event journal with exponential backoff. No Emacs dependency.
   Starts at 100ms, doubles up to 2000ms ceiling.
   An id with no journal entry that was never dispatched fails at once.

   A HEADLESS run's result is also read from its transcript when the journal
   has nothing for the id: a headless ling that finished before its journal
   write landed (or whose entry was evicted) answers its final report instead
   of polling out its timeout."
  [task_id timeout-ms start-time]
  (let [poll-interval (atom 100)
        max-interval  2000]
    (loop []
      (if-let [ev (channel/check-event-journal task_id)]
        (build-journal-response task_id ev start-time "journal-jvm-poll")
        (let [elapsed (- (System/currentTimeMillis) start-time)]
          (cond
            (not (channel/dispatched-task? task_id))
            (build-unknown-task-response task_id elapsed)

            (>= elapsed timeout-ms)
            (if-let [ev (headless-run-result task_id)]
              (build-journal-response task_id ev start-time "transcript-report")
              (build-timeout-response task_id elapsed "jvm-poll"))

            :else
            (do (Thread/sleep @poll-interval)
                (swap! poll-interval #(min max-interval (* 2 %)))
                (recur))))))))

(defn- emacs-poll-loop
  "Emacs-backed poll loop — journal check first, then Elisp eval fallback.
   Used only when the swarm addon is confirmed available."
  [task_id timeout-ms start-time]
  (let [poll-interval (atom 500)
        max-interval  5000
        elisp-timeout 10000]
    (loop []
      (if-let [ev (channel/check-event-journal task_id)]
        (build-journal-response task_id ev start-time "channel-push-delayed")
        (let [response (poll-once task_id timeout-ms start-time elisp-timeout)]
          (if (some? response)
            response
            (let [elapsed (- (System/currentTimeMillis) start-time)]
              (if (>= elapsed timeout-ms)
                (build-timeout-response task_id elapsed "emacs-polling")
                (do (Thread/sleep @poll-interval)
                    (swap! poll-interval #(min max-interval (* 2 %)))
                    (recur))))))))))

;; =============================================================================
;; Application service — orchestrates strategy selection (DIP)
;; =============================================================================

(defn handle-swarm-collect
  "Collect task result. JVM-first: no Emacs gate.

   Phase 1 — immediate journal check (always, zero latency for headless results).
   Phase 2 — strategy dispatch via PollStrategy ADT (compile-time exhaustive).
     :strategy/emacs  → Emacs swarm addon poll (existing Emacs path, unchanged)
     :strategy/jvm    → bounded-atom backoff poll (headless / Emacs-absent)"
  [{:keys [task_id timeout_ms strategy]}]
  (let [timeout-ms (or timeout_ms 300000)
        start-time (System/currentTimeMillis)]
    ;; Phase 1: immediate hit — bypasses all polling
    (if-let [ev (channel/check-event-journal task_id)]
      (do
        (log/info "Task" task_id "found in event journal (immediate)")
        (build-journal-response task_id ev start-time "journal-immediate"))
      ;; Phase 2: closed dispatch over PollStrategy variants
      (adt-case PollStrategy (select-strategy strategy)
                :strategy/emacs (emacs-poll-loop task_id timeout-ms start-time)
                :strategy/jvm   (or (when (channel/dispatched-task? task_id)
                                      (when-let [ev (headless-run-result task_id)]
                                        (build-journal-response task_id ev start-time
                                                                "transcript-immediate")))
                                    (jvm-poll-loop task_id timeout-ms start-time))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ChatPoint
  [:map [:run-id {:optional true} [:maybe :string]]
   [:tip {:optional true} [:maybe :int]]
   [:resumable? {:optional true} :any]])

(def ChatPointResponse
  [:map [:run_id [:maybe :string]] [:tip [:maybe :int]] [:resumable :boolean]])

(m/=> chat-point->response [:=> [:cat [:maybe ChatPoint]] ChatPointResponse])

(m/=> select-strategy
      [:function
       [:=> [:cat :any] :map]
       [:=> [:cat :any [:=> [:cat] :any]] :map]])

(m/=> handle-swarm-collect [:=> [:cat [:maybe :map]] core/SwarmResponse])
