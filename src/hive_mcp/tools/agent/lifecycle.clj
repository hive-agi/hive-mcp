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
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(defn- headless-backing?
  "True when a registered headless backend reports the row's ling ALIVE: its
   loop is :running or :idle. A row with no registered backend for its spawn
   mode, or a backend that does not know the id, is not backed."
  [row]
  (when-let [backend (some-> (:ling/spawn-mode row)
                             headless-registry/get-headless-backend)]
    (try
      (contains? #{:running :idle}
                 (:slave/status (headless/headless-status backend {:id (:slave/id row)} nil)))
      (catch Exception _ false))))

(defn- process-backing?
  "True when the row's recorded process pid is alive."
  [row]
  (boolean
   (when-let [pid (:process-pid row)]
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

(defn- registry-tasks-for
  "Boundary: the swarm registry's task rows for one agent."
  [agent-id]
  (queries/get-tasks-for-slave agent-id))

(defn handle-collect
  "Collect response from a dispatched task.

   task_id names the task; with agent_id alone, the agent's most recently
   started task is collected. `tasks-for` is the task-lookup port
   (fn [agent-id] -> task rows), the swarm registry by default."
  ([params] (handle-collect registry-tasks-for params))
  ([tasks-for {:keys [task_id agent_id] :as params}]
   (cond
     (not (str/blank? (str task_id)))
     (swarm-collect/handle-swarm-collect params)

     (str/blank? (str agent_id))
     (mcp-error "task_id or agent_id is required")

     :else
     (if-let [tid (latest-task-id (tasks-for agent_id))]
       (swarm-collect/handle-swarm-collect (assoc params :task_id tid))
       (mcp-error (str "No dispatched task recorded for agent " agent_id
                       "; pass task_id, or read the run with transcript report"))))))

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

(m/=> handle-claims LifecycleHandler)

(m/=> latest-task-id [:=> [:cat [:maybe [:sequential TaskRow]]] [:maybe :string]])

(m/=> handle-collect
      [:function
       [:=> [:cat LifecycleParams] rb/McpResponse]
       [:=> [:cat helpers/Port LifecycleParams] rb/McpResponse]])

(m/=> handle-broadcast LifecycleHandler)
