(ns hive-mcp.tools.agent.lifecycle
  "Agent lifecycle handlers: interrupt, cleanup, claims, collect, broadcast."
  (:require [hive-mcp.tools.core :refer [mcp-error mcp-json]]
            [hive-mcp.tools.agent.helpers :as helpers]
            [hive-mcp.tools.agent.reconcile :as reconcile]
            [hive-spi.editor.services :as svc]
            [hive-mcp.agent.grant :as grant]
            [hive-mcp.agent.ling :as ling]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.swarm.registry :as registry]
            [hive-mcp.swarm.logic :as logic]
            [hive-mcp.tools.swarm.channel :as swarm-channel]
            [hive-mcp.tools.swarm.collect :as swarm-collect]
            [hive-mcp.tools.swarm.status :as swarm-status]
            [taoensso.timbre :as log]
            [clojure.string :as str]
            [hive-mcp.swarm.sync :as sync]
            [hive-mcp.agent.ling.headless-registry :as headless-registry]
            [hive-spi.addon.headless :as headless]
            [hive-system.process.liveness :as liveness]
            [malli.core :as m]
            [hive-mcp.tools.result-bridge :as rb]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn handle-interrupt
  "Interrupt a running ling through its strategy. On the headless
   backend this ends the ling's whole run (the same end as kill's abort, row
   kept), not just its current query or tool call; a loop still inside a tool
   call answers :aborting."
  [{:keys [agent_id]}]
  (if (str/blank? agent_id)
    (mcp-error "agent_id is required for interrupt")
    (let [result (ling/interrupt-ling! agent_id)]
      (if (:success? result)
        (mcp-json result)
        (mcp-error (str "Interrupt failed: " (str/join ", " (:errors result))))))))

(defn- reap-orphaned-elisp-lings!
  "Drop from Emacs' slave table every ling reconciled `:orphaned`: its
   registry row is retired, so no loop in this JVM backs it. `kill-fn` takes
   a slave id and answers truthy when Emacs forgot it. Returns reaped ids."
  [elisp-lings probe kill-fn]
  (let [ghosts (->> (reconcile/reconcile probe elisp-lings {:include-stale? true})
                    (filter reconcile/orphaned-row?)
                    (map :slave/id))]
    (vec (for [id ghosts
               :when (try (kill-fn id)
                          (catch Exception e
                            (log/warn "Reaping orphaned ling failed" {:slave-id id :error (ex-message e)})
                            false))]
           (do (log/info "Reaped orphaned ling from Emacs" {:slave-id id})
               id)))))

(defn- emacs-forget!
  [slave-id]
  (:success (svc/invoke :vessel :dispatch {:op :swarm/kill :slave-id slave-id} 5000)))

(def ^:private terminal-headless-statuses
  "Headless statuses that mean the ling's loop is gone for good. Every other
   status a backend answers (:running, :idle, :aborting -- a loop told to
   stop that is still finishing its turn -- or any status a backend adds)
   means something in this JVM still holds the ling, so cleanup keeps it.
   A destructive sweep treats the unknown as alive."
  #{:done :error :killed :dead :terminated :exited})

(defn backed-status?
  "Pure: true when a headless backend's STATUS for a ling means its loop
   still exists. nil (the backend does not know the id) is not backed; a
   terminal status is not backed; anything else, :aborting included, is."
  [status]
  (boolean (and (some? status)
                (not (contains? terminal-headless-statuses (keyword status))))))

(defn- headless-backing?
  "True when a registered headless backend reports the row's ling still
   holding a loop (see `backed-status?`). A row with no registered backend
   for its spawn mode, or a backend that does not know the id, is not backed."
  [row]
  (when-let [backend (some-> (:ling/spawn-mode row)
                             headless-registry/get-headless-backend)]
    (try
      (backed-status?
       (:slave/status (headless/headless-status backend {:id (:slave/id row)} nil)))
      (catch Exception _ false))))

(defn- row-pid
  "Pure: the process pid a registry row records. Rows read from the registry
   (queries/get-all-slaves) carry it as :slave/process-pid; the bootstrap
   snapshot shape carries :process-pid. Either is honoured."
  [row]
  (or (:slave/process-pid row) (:process-pid row)))

(defn- process-backing?
  "True when the row's recorded process pid is alive."
  [row]
  (boolean
   (when-let [pid (row-pid row)]
     (= :liveness/alive (:adt/variant (liveness/check-pid-alive pid))))))

(defn- live-row?
  "True when something in THIS JVM or the OS still backs the registry row:
   the headless backend answers for it or its process pid is alive."
  [row]
  (or (headless-backing? row) (process-backing? row)))

(defn- orphan-ling-ids
  "The ling rows of DS-AGENTS nothing backs.

   With an editor answering (`elisp-lings` a sequence, never nil) a row is an
   orphan when the editor's slave table lacks it — the legacy membership
   check. Without one (`elisp-lings` nil) membership answers nothing, so a row
   is an orphan only when nothing else backs it either: no registered
   headless backend reports it live and its process pid is dead. The editor
   is an optional vessel, never the judge of a headless ling's liveness."
  [ds-agents elisp-lings]
  (let [lings (->> ds-agents (filter grant/ling-row?))]
    (if (some? elisp-lings)
      (let [elisp-ids (set (map :slave/id elisp-lings))]
        (->> lings
             (filter #(sync/missing-from-emacs? (:slave/id %) elisp-ids))
             (map :slave/id)))
      (->> lings
           (remove live-row?)
           (map :slave/id)))))

(defn handle-cleanup
  "Reconcile the DataScript registry with the lings that actually exist,
   removing orphan agents, and drop editor-side lings orphaned by a JVM
   restart (their registry row is retired and no loop in this JVM backs them).

   Headless by default: a ling row is judged against its headless backend and
   process liveness, and the Emacs slave table is consulted only when a vessel
   is registered and its swarm addon answers. With no editor the vessel half
   is skipped instead of emptying the registry."
  [_params]
  (try
    (let [ds-agents (queries/get-all-slaves)
          ;; nil = the editor did not answer (no vessel, or addon unloaded)
          elisp-lings (helpers/query-elisp-lings)
          orphan-lings (orphan-ling-ids ds-agents elisp-lings)
          removed (doall
                   (for [slave-id orphan-lings]
                     (do
                       (log/info "Removing orphan ling from DataScript" {:slave-id slave-id})
                       (registry/remove-slave! slave-id)
                       slave-id)))
          reaped (if (some? elisp-lings)
                   (reap-orphaned-elisp-lings! elisp-lings (reconcile/live-evidence) emacs-forget!)
                   [])]
      (log/info "Cleanup completed" {:orphans-removed (count removed)
                                     :orphaned-reaped (count reaped)
                                     :ds-total (count ds-agents)
                                     :elisp-lings (count elisp-lings)
                                     :vessel? (some? elisp-lings)})
      (mcp-json {:success true
                 :orphans-removed (count removed)
                 :removed-ids (vec removed)
                 :orphaned-reaped (count reaped)
                 :reaped-ids reaped
                 :ds-agents-before (count ds-agents)
                 :elisp-lings-found (count elisp-lings)
                 :vessel (if (some? elisp-lings) "emacs" "absent")}))
    (catch Exception e
      (log/error "Cleanup failed" {:error (ex-message e)})
      (mcp-error (str "Cleanup failed: " (ex-message e))))))

(defn handle-claims
  "Get file ownership claims for an agent or all agents."
  [{:keys [agent_id]}]
  (try
    (if agent_id
      (let [logic-claims (logic/get-all-claims)
            agent-claims (->> logic-claims
                              (filter #(= agent_id (:slave-id %)))
                              (mapv (fn [{:keys [file slave-id]}]
                                      {:file file :owner slave-id})))]
        (mcp-json {:agent-id agent_id
                   :claims agent-claims
                   :count (count agent-claims)}))
      (let [all-claims (logic/get-all-claims)
            formatted (->> all-claims
                           (mapv (fn [{:keys [file slave-id]}]
                                   {:file file :owner slave-id})))]
        (mcp-json {:claims formatted
                   :count (count formatted)
                   :by-owner (frequencies (map :owner formatted))})))
    (catch Exception e
      (log/error "Failed to get claims" {:error (ex-message e)})
      (mcp-error (str "Failed to get claims: " (ex-message e))))))

(defn latest-task-id
  "Pure: id of the most recently started task in `tasks` (swarm task rows
   {:task/id :task/started-at}), or nil."
  [tasks]
  (some->> (seq tasks)
           (sort-by #(some-> ^java.util.Date (:task/started-at %) .getTime) #(compare %2 %1))
           first
           :task/id))

(defn- ->epoch-ms
  "Epoch milliseconds of a timestamp as the swarm registry stores it: a
   java.util.Date or an epoch number. Anything else is nil."
  [t]
  (cond
    (instance? java.util.Date t) (.getTime ^java.util.Date t)
    (number? t) (long t)
    :else nil))

(defn current-run-tasks
  "Pure: the tasks of an agent's CURRENT run. `tasks` are the swarm task rows
   recorded under the agent name; `spawned-at` is when the registry row for
   the current spawn was created (a Date or epoch ms), or nil when the caller
   has no spawn time to bound by, in which case every task is kept.

   A task belongs to the current run only when its :task/started-at is at or
   after the spawn time, so a task finished by a previous run under the same
   name is never returned. A task row without a readable :task/started-at
   cannot be placed in the current run and is dropped when a bound is given."
  [tasks spawned-at]
  (let [spawn-ms (->epoch-ms spawned-at)]
    (cond
      (nil? spawn-ms) (vec tasks)
      (empty? tasks) []
      :else (into []
                  (filter (fn [{:keys [task/started-at]}]
                            (let [ms (->epoch-ms started-at)]
                              (and (some? ms) (>= ms spawn-ms)))))
                  tasks))))

(defn known-tasks
  "The task rows `registry-tasks` (fn [agent-id] -> rows) answers for one
   agent, else the tasks dispatched to it (`swarm-channel/dispatched-rows`):
   the registry drops an ended ling with its tasks, and its result is still
   to be collected."
  [registry-tasks agent-id]
  (or (seq (registry-tasks agent-id))
      (swarm-channel/dispatched-rows agent-id)))

(defn- registry-tasks-for
  "Boundary: `known-tasks` over the swarm registry."
  [agent-id]
  (known-tasks queries/get-tasks-for-slave agent-id))

(defn- row-spawn-time
  "Pure: the spawn time a registry ROW bounds `current-run-tasks` by, or nil
   (unbounded) when the row gives no trustworthy spawn time.

   `:slave/spawned-at` (epoch ms, stamped by the spawn) wins. A row that
   carries `:slave/restored-at` was written by swarm.sync's restore, which
   copies `:slave/created-at` only when the snapshot had one, so a restored row
   without it carries the RESTORE time as its creation time — bounding by that
   answers \"no task yet\" for the task a ling that survived the restart is
   really working on. A restored row with no spawned-at is unbounded."
  [row]
  (cond
    (not (map? row)) nil
    (some? (:slave/spawned-at row)) (:slave/spawned-at row)
    (some? (:slave/restored-at row)) nil
    :else (:slave/created-at row)))

(defn- registry-spawned-at
  "Boundary: when the current registry row for AGENT-ID was spawned, or nil
   when the row is unknown, carries no trustworthy spawn time, or the swarm
   addon is absent (nothing to bound by)."
  [agent-id]
  (try
    (row-spawn-time (queries/get-slave-by-name-or-id agent-id))
    (catch Exception _ nil)))

(defn- state-name
  "Pure: a run state as the string collect answers (`:succeeded` -> \"succeeded\")."
  [state]
  (if (keyword? state) (name state) (str state)))

(defn run-answer
  "The answer a running or finished ling's own backend reports for AGENT-ID,
   as part of the collect response body: {:status .. :result .. :error ..},
   or nil when the ling has no backend status at all.

   A native subscription run never records a dispatched task, so
   `collect agent_id=<id>` has no task row to read. Its backend
   (`headless-status`) answers the run's state and, for a succeeded run whose
   transcript the backend can read, `:result {:result <final assistant
   text>}`; a failed run's reason (`:run/error`, else `:ling/error-message`)
   is passed through as :error. This is the fallback that answers for such a
   run instead of a bare 'no task'. A run still in progress answers a
   :status with NO :result.

   `status-of` is the port (fn [agent-id] -> the backend status map, or nil);
   the default reads the ling's registered headless backend by its
   `:ling/spawn-mode`."
  [agent-id status-of]
  (let [st (try (status-of agent-id) (catch Exception e
                                       (log/debug "collect run-answer status failed:"
                                                  (ex-message e))
                                       nil))]
    (when (map? st)
      (let [text (get-in st [:result :result])
            state (or (:run/state st) (:slave/status st))
            err (or (:run/error st) (:ling/error-message st))]
        (when (or (string? text) (some? state))
          (cond-> {}
            state (assoc :status (state-name state))
            (string? text) (assoc :result text)
            (some? err) (assoc :error (str err))))))))

(m/=> run-answer [:=> [:cat :string [:=> [:cat :string] [:maybe :map]]] [:maybe :map]])

(defn- registry-status-for
  "Boundary: the headless status of AGENT-ID's backend, or nil when the ling
   has no row, names no registered backend, or the backend is unreachable.
   The row is read by its exact id (`queries/get-slave`), never by the fuzzy
   name/keyword match, so an older or unrelated row is never asked."
  [agent-id]
  (try
    (when-let [row (queries/get-slave agent-id)]
      (when-let [backend (some-> (:ling/spawn-mode row)
                                 headless-registry/get-headless-backend)]
        (headless/headless-status backend {:id agent-id} nil)))
    (catch Exception e
      (log/debug "collect registry-status-for failed:" (ex-message e))
      nil)))

(defn- run-status-body
  "Pure: the collect body of a task-less answer — the BASE map plus, when
   the ling's backend answers (`run-answer`), its :status/:result/:error and
   :source \"run-status\"."
  [base answer]
  (cond-> base
    answer (merge answer {:source "run-status"})))

(defn handle-collect
  "Collect response from a dispatched task.

   task_id names the task; with agent_id alone, the agent's most recently
   started task of its CURRENT run is collected — a task row of an earlier
   run under the same name is never returned.

   Ports (each defaults to the swarm registry in the 1-arity form):
   `tasks-for` (fn [agent-id] -> task rows); `spawned-at-for` (fn [agent-id]
   -> the current registry row's spawn time, Date or epoch ms; nil when
   unbounded); `status-of` (fn [agent-id] -> the ling's headless backend
   status map, or nil). The narrower arities keep the ports they omit
   closed: no spawn bound, no backend fallback.

   When the ling has no task of its current run — a native subscription run
   never records one — the answer comes from its own headless backend
   (`run-answer`): the run's state, its final assistant text when the run
   succeeded and its transcript is readable, and the failure reason when it
   failed. Such a SUCCESS may therefore carry a :status and NO :result (the
   run is still working, or its transcript is unreadable); read the run with
   `transcript report` then.

   With no task at all AND no backend status the answer is an MCP error; with
   tasks of earlier runs only, it is a non-error status saying no task exists
   yet for the current run (plus the backend's run status when there is one)."
  ([params] (handle-collect registry-tasks-for registry-spawned-at registry-status-for params))
  ([tasks-for params]
   (handle-collect tasks-for (constantly nil) (constantly nil) params))
  ([tasks-for spawned-at-for params]
   (handle-collect tasks-for spawned-at-for (constantly nil) params))
  ([tasks-for spawned-at-for status-of {:keys [task_id agent_id] :as params}]
   (cond
     (not (str/blank? (str task_id)))
     (swarm-collect/handle-swarm-collect params)

     (str/blank? (str agent_id))
     (mcp-error "task_id or agent_id is required")

     :else
     (let [tasks (tasks-for agent_id)
           run-tasks (current-run-tasks tasks (spawned-at-for agent_id))]
       (if-let [tid (latest-task-id run-tasks)]
         (swarm-collect/handle-swarm-collect (assoc params :task_id tid))
         (let [answer (run-answer agent_id status-of)]
           (cond
             (seq tasks)
             (mcp-json (run-status-body
                        {:agent_id agent_id
                         :task_id nil
                         :message (str "no task yet for the current run of " agent_id)}
                        answer))

             answer
             (mcp-json (run-status-body {:agent_id agent_id :task_id nil} answer))

             :else
             (mcp-error (str "No dispatched task recorded for agent " agent_id
                             "; pass task_id, or read the run with transcript report")))))))))

(defn handle-broadcast
  "Broadcast a prompt to all active lings."
  [{:keys [prompt] :as params}]
  (if (empty? prompt)
    (mcp-error "prompt is required")
    (swarm-status/handle-swarm-broadcast params)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def LifecycleParams
  "Params of a lifecycle handler: an open map. Required keys are checked by
   the body (a missing one answers an MCP error), so all are optional here."
  [:maybe [:map
           [:agent_id {:optional true} [:maybe :string]]
           [:task_id {:optional true} [:maybe :string]]
           [:prompt {:optional true} [:maybe :string]]]])

(def TaskRow
  "A swarm task row as the registry stores it."
  [:map
   [:task/id :string]
   [:task/started-at {:optional true} [:maybe inst?]]])

(def LifecycleHandler
  [:=> [:cat LifecycleParams] rb/McpResponse])

(m/=> handle-interrupt LifecycleHandler)

(m/=> handle-cleanup [:=> [:cat :any] rb/McpResponse])

(m/=> backed-status? [:=> [:cat [:maybe [:or :keyword :string]]] :boolean])

(m/=> handle-claims LifecycleHandler)

(m/=> known-tasks [:=> [:cat ifn? [:maybe :string]] [:maybe [:sequential TaskRow]]])
(m/=> latest-task-id [:=> [:cat [:maybe [:sequential TaskRow]]] [:maybe :string]])

(def SpawnedAt
  "When the current registry row was created: a Date or epoch ms, or nil when
   the caller has no bound to apply."
  [:maybe [:or inst? :int]])

(m/=> current-run-tasks
      [:=> [:cat [:maybe [:sequential TaskRow]] SpawnedAt]
       [:sequential TaskRow]])

(m/=> handle-collect
      [:function
       [:=> [:cat LifecycleParams] rb/McpResponse]
       [:=> [:cat helpers/Port LifecycleParams] rb/McpResponse]
       [:=> [:cat helpers/Port helpers/Port LifecycleParams] rb/McpResponse]
       [:=> [:cat helpers/Port helpers/Port helpers/Port LifecycleParams] rb/McpResponse]])

(m/=> handle-broadcast LifecycleHandler)
