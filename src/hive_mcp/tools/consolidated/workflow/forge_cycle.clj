(ns hive-mcp.tools.consolidated.workflow.forge-cycle
  "Forge cycle orchestration: FSM resource building and strike execution.

   Handles the forge-strike lifecycle (smite→survey→spark) in both
   FSM and legacy (imperative) modes. build-fsm-resources creates the
   closures needed by forge-belt/run-single-strike.

   Extracted from forge-ops to reduce cyclomatic complexity."
  (:require [hive-mcp.tools.consolidated.workflow.forge-ops :as forge-ops]
            [hive-mcp.tools.consolidated.workflow.spawn :as spawn]
            [hive-mcp.tools.memory.scope :as scope]
            [hive-mcp.workflows.forge-belt :as forge-belt]
            [hive-mcp.dns.result :as result]
            [taoensso.timbre :as log]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; ── FSM Resource Builder Helpers ──────────────────────────────────────────────

(defn- merge-spawn-opts
  "Merge default config values into spawn opts map. Avoids repeated cond-> chains."
  [opts defaults]
  (reduce-kv (fn [m k v]
               (if (and v (not (get m k)))
                 (assoc m k v)
                 m))
             opts defaults))

(defn- make-agent-ops
  "Build the agent-ops map for forge-belt FSM resources.
   `ports` {:spark spark!-ports :smite smite!-ports}; absent keys use each fn's defaults."
  [{:keys [spawn-mode model preset seeds ctx-refs kg-node-ids cleanup-scope]} ports]
  (let [defaults {:spawn-mode spawn-mode :model model :preset preset
                  :seeds seeds :ctx-refs ctx-refs :kg-node-ids kg-node-ids}
        spark-ports (:spark ports {})
        smite-ports (:smite ports {})]
    {:kill-fn  (fn [dir _project-id]
                 (forge-ops/smite! (assoc cleanup-scope :directory dir) smite-ports))
     :spawn-fn (fn [opts]
                 (spawn/spark!
                  (-> opts
                      (merge-spawn-opts {:spawn-mode (:spawn-mode defaults)
                                         :model      (:model defaults)
                                         :preset     (:preset defaults)
                                         :seeds      (:seeds defaults)})
                      (cond->
                       (or (:ctx-refs opts) (:ctx-refs defaults))
                        (assoc :ctx_refs (or (:ctx-refs opts) (:ctx-refs defaults)))
                        (or (:kg-node-ids opts) (:kg-node-ids defaults))
                        (assoc :kg_node_ids (or (:kg-node-ids opts) (:kg-node-ids defaults)))))
                  spark-ports))
     :dispatch-fn   (fn [_agent-id _task] true)
     :wait-ready-fn (fn [_agent-id] true)}))

(defn- make-kanban-ops
  "Build the kanban-ops map for forge-belt FSM resources."
  [survey-opts]
  {:list-fn   (fn [dir]
                (forge-ops/survey (merge survey-opts {:directory dir})))
   :update-fn (fn [_opts] nil)})

;; ── FSM Resource Builder ──────────────────────────────────────────────────────

(defn build-fsm-resources
  "Build the resources map for the Forge Belt FSM.
   Extra keys in params flow through to survey via kanban-ops/list-fn (OCP).
   `ports` {:spark spark!-ports :smite smite!-ports} reaches the agent-ops effects;
   the 1-arity passes {} so every effect uses its default."
  ([params] (build-fsm-resources params {}))
  ([{:keys [directory max_slots presets spawn_mode model effort
            preset seeds ctx_refs kg_node_ids] :as params}
    ports]
   (let [effective-spawn-mode (when spawn_mode (keyword spawn_mode))
         survey-opts          (dissoc params :directory :max_slots :presets :spawn_mode :model :effort
                                      :preset :seeds :ctx_refs :kg_node_ids)]
     {:directory directory
      :config    (cond-> {:max-slots   (or max_slots 10)
                          :presets     (or presets ["ling" "mcp-first" "saa"])
                          :spawn-mode  effective-spawn-mode
                          :model       model
                          :preset      preset
                          :seeds       seeds
                          :ctx-refs    ctx_refs
                          :kg-node-ids kg_node_ids}
                   (some? effort) (assoc :effort effort))
      :agent-ops (make-agent-ops {:cleanup-scope (select-keys params [:plan_id :task_ids])
                                  :spawn-mode effective-spawn-mode :model model
                                  :preset preset :seeds seeds
                                  :ctx-refs ctx_refs :kg-node-ids kg_node_ids}
                                 ports)
      :kanban-ops (make-kanban-ops survey-opts)
      :scope-fn   (fn [dir]
                    (when dir (scope/get-current-project-id dir)))
      :clock-fn   #(java.time.Instant/now)})))

(def FsmResources
  "The Forge Belt FSM resources map build-fsm-resources answers."
  [:map
   [:directory [:maybe :string]]
   [:config [:map [:max-slots :int] [:presets [:sequential :string]]
             [:spawn-mode [:maybe :keyword]]]]
   [:agent-ops :map]
   [:kanban-ops :map]
   [:scope-fn ifn?]
   [:clock-fn ifn?]])

(m/=> build-fsm-resources [:function
                           [:=> [:cat [:maybe :map]] FsmResources]
                           [:=> [:cat [:maybe :map] [:maybe :map]] FsmResources]])

;; ── Forge Strike: Legacy (Imperative) ─────────────────────────────────────────

(defn- update-forge-state-after-strike!
  "Swap forge-state atom after a strike cycle completes."
  [forge-state smite-count spark-count]
  (swap! forge-state
         (fn [s]
           (-> s
               (update :total-smited + smite-count)
               (update :total-sparked + spark-count)
               (update :total-strikes inc)
               (assoc :last-strike (str (java.time.Instant/now)))))))

(defn forge-strike-legacy*
  "Execute a legacy forge cycle (imperative smite->survey->spark).
   Returns Result. Accepts forge-state atom for state updates."
  [{:keys [directory max_slots presets spawn_mode model] :as params}
   forge-state]
  (log/info "FORGE STRIKE (legacy): Starting cycle" {:directory  directory
                                                     :max-slots  max_slots
                                                     :spawn-mode (or spawn_mode "default")
                                                     :model      model})
  (let [smite-result  (forge-ops/smite! params)
        _             (log/info "FORGE STRIKE: SMITE complete" {:killed (:count smite-result)})
        survey-result (forge-ops/survey params)
        _             (log/info "FORGE STRIKE: SURVEY complete" {:tasks (:count survey-result)})
        spark-result  (spawn/spark! (assoc params
                                           :tasks     (:tasks survey-result)
                                           :max_slots max_slots
                                           :presets   presets
                                           :model     model))
        _             (log/info "FORGE STRIKE: SPARK complete" {:spawned (:count spark-result)})]
    (update-forge-state-after-strike! forge-state (:count smite-result) (:count spark-result))
    (result/ok {:success    true
                :mode       :imperative
                :deprecated true
                :spawn-mode (or spawn_mode "default")
                :model      model
                :smite      smite-result
                :survey     {:todo-count   (:count survey-result)
                             :task-titles  (mapv :title (:tasks survey-result))}
                :spark      spark-result
                :summary    (str "DEPRECATED legacy: Smited " (:count smite-result)
                                 ", surveyed " (:count survey-result) " tasks"
                                 ", sparked " (:count spark-result) " lings"
                                 " (mode: " (or spawn_mode "default")
                                 ", model: " (or model "agent-defaults") ")")})))

(m/=> forge-strike-legacy* [:=> [:cat [:maybe :map] hive-mcp.tools.consolidated.workflow.forge-ops/AtomRef]
                            [:map [:ok [:map [:success [:= true]] [:mode [:= :imperative]]
                                        [:deprecated [:= true]] [:summary :string]]]]])

;; ── Forge Strike: FSM ─────────────────────────────────────────────────────────

(defn fsm-forge-strike*
  "Execute an FSM forge strike cycle. Returns Result.
   Accepts forge-state atom for state updates."
  [{:keys [directory max_slots spawn_mode model] :as params} forge-state]
  (log/info "FORGE STRIKE: Starting FSM cycle" {:directory  directory
                                                :max-slots  max_slots
                                                :spawn-mode (or spawn_mode "default")
                                                :model      model})
  (let [resources  (build-fsm-resources params)
        fsm-result (forge-belt/run-single-strike resources)
        survey     (:survey-result fsm-result)
        selection-status (:selection-status survey)
        outcome    (if (and (zero? (:count survey 0))
                           (or (:plan-id survey) (= :blocked selection-status)))
                     (or selection-status :no-ready)
                     (or (:outcome fsm-result) :clean))]
    (swap! forge-state
           (fn [s]
             (-> s
                 (update :total-smited + (:total-smited fsm-result 0))
                 (update :total-sparked + (:total-sparked fsm-result 0))
                 (update :total-strikes inc)
                 (assoc :last-strike (:last-strike fsm-result)))))
    (result/ok {:success    (case outcome
                              (:blocked :no-ready :error) false
                              :complete true
                              (:success fsm-result true))
                :selection-status selection-status
                :plan-complete? (boolean (:plan-complete? survey))
                :outcome    outcome
                :mode       :fsm
                :spawn-mode (or spawn_mode "default")
                :model      model
                :smite      (:smite-result fsm-result)
                :survey     (assoc (select-keys survey [:blocked :blocked-count :scoped-count
                                                     :plan-id :plan-task-count :plan-states
                                                     :plan-completed-count :plan-complete?
                                                     :selection-status :error])
                                   :todo-count (:count survey 0)
                                   :task-titles (mapv :title (:tasks survey [])))
                :spark      (:spark-result fsm-result)
                :summary    (str (case outcome
                                   :blocked "BLOCKED: "
                                   :no-ready "NO READY TASKS: "
                                   :complete "PLAN COMPLETE: "
                                   "")
                                 (when (= :partial outcome) "PARTIAL: ")
                                 (when (= :failure outcome) "FAILED: ")
                                 "Smited " (:total-smited fsm-result 0)
                                 ", surveyed " (get-in fsm-result [:survey-result :count] 0) " tasks"
                                 ", sparked " (:total-sparked fsm-result 0) " lings"
                                 " (mode: " (or spawn_mode "default")
                                 ", model: " (or model "agent-defaults") ")")})))

(m/=> fsm-forge-strike* [:=> [:cat [:maybe :map] hive-mcp.tools.consolidated.workflow.forge-ops/AtomRef]
                         [:map [:ok [:map [:success :boolean] [:mode [:= :fsm]]
                                     [:outcome :keyword] [:summary :string]]]]])
