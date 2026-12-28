(ns hive-mcp.tools.consolidated.workflow.forge-ops
  "Forge operational primitives: smite (reap terminal agents), survey
   (query + prioritize kanban tasks), and forge status dashboard.

   Extracted from workflow.clj to reduce cyclomatic complexity.
   Pure operational logic — no MCP handler concerns.

   Forge cycle logic (build-fsm-resources, forge-strike*) lives in
   workflow.forge-cycle to keep CC per-file under 50."
  (:require [hive-mcp.tools.consolidated.kanban :as c-kanban]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.agent.protocol :as proto]
            [hive-mcp.agent.ling :as ling]
            [hive-mcp.agent.grant :as grant]
            [hive-mcp.tools.memory.scope :as scope]
            [hive-mcp.config.core :as config]
            [hive-mcp.agent.budget-router :as budget-router]
            [hive-mcp.scheduler.vulcan :as vulcan]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.dns.result :as result]
            [clojure.data.json :as json]
            [taoensso.timbre :as log]
            [clojure.string :as str]
            [hive-mcp.vectordb.facade :as memory]
            [hive-mcp.vectordb.kanban-facade :as kanban]
            [hive-mcp.plan.parser :as plan-parser]
            [hive-mcp.tools.kanban.transitions :as kt]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; ── Smite (reap terminal agents) ────────────────────────────────────────────

(def ^:private terminal-statuses
  "Agent statuses considered terminal for smiting."
  #{:completed :done :error :zombie})

(defn- forja-agent?
  "True if agent was spawned by the forja belt."
  [agent]
  (some-> (:slave/id agent) (str/starts-with? "swarm-forja-")))

(defn- smitable?
  "True if an agent is eligible for smiting (terminal or idle-forja)."
  [agent]
  (let [status (:slave/status agent)]
    (or (terminal-statuses status)
        (and (= :idle status) (forja-agent? agent)))))

(defn- kill-agent!
  "Attempt to kill a single agent. Returns map with :id, :killed, :error."
  [agent]
  (let [id (:slave/id agent)
        r  (result/rescue
            {:id id :killed false}
            (let [ling-agent (ling/->ling id {:cwd        (:slave/cwd agent)
                                              :presets    (or (:slave/presets agent) [])
                                              :project-id (:slave/project-id agent)
                                              :spawn-mode (or (:ling/spawn-mode agent) :claude)})
                  _result    (proto/kill! ling-agent)]
              (log/info "SMITE: killed" {:id id :status (:slave/status agent)})
              {:id id :status (name (:slave/status agent)) :killed true}))]
    (cond-> r
      (and (not (:killed r)) (not (:error r)) (::result/error (meta r)))
      (assoc :error (get-in (meta r) [::result/error :message] "unknown")))))

(declare plan-task-ids)

(defn smite!
  "Reap eligible agents; explicit plan/task scopes require exact project and task ownership."
  ([opts] (smite! opts {}))
  ([{:keys [directory plan_id task_ids] :as opts}
    {:keys [agents-fn kill-fn plan-ids-fn project-id-fn]
     :or {agents-fn queries/get-all-slaves
          kill-fn kill-agent!
          plan-ids-fn #(plan-task-ids % {})
          project-id-fn scope/get-current-project-id}}]
   (let [scoped? (or (contains? opts :plan_id) (contains? opts :task_ids))
         project-id (when directory (project-id-fn directory))
         _ (when (and scoped? (or (not (string? project-id)) (str/blank? project-id)))
             (throw (ex-info "Scoped forge cleanup requires an explicit project directory" {})))
         _ (when (and (contains? opts :task_ids)
                      (not (and (sequential? task_ids)
                                (every? #(and (string? %) (not (str/blank? %))) task_ids))))
             (throw (ex-info "Forge task_ids must be a sequence of non-blank IDs" {})))
         plan-ids (when (contains? opts :plan_id) (set (plan-ids-fn plan_id)))
         task-scope (cond
                      (and plan-ids (contains? opts :task_ids)) (set (filter plan-ids task_ids))
                      plan-ids plan-ids
                      (contains? opts :task_ids) (set task_ids))
         candidates (->> (agents-fn)
                         (filter grant/ling-row?)
                         (filter smitable?)
                         (filter #(if scoped?
                                    (and (= project-id (:slave/project-id %))
                                         (contains? task-scope (:slave/kanban-task-id %)))
                                    (or (nil? project-id)
                                        (nil? (:slave/project-id %))
                                        (= project-id (:slave/project-id %))))))
         results (mapv kill-fn candidates)]
     {:smited (filterv :killed results)
      :failed (filterv (complement :killed) results)
      :count (count (filter :killed results))})))

(def SmiteReport
  "What smite! reaped: the killed results, the failed ones, and the count."
  [:map [:smited [:vector :any]] [:failed [:vector :any]] [:count nat-int?]])

(m/=> smite! [:function
              [:=> [:cat [:maybe :map]] SmiteReport]
              [:=> [:cat [:maybe :map] [:maybe :map]] SmiteReport]])

;; ── Survey (query + prioritize kanban) ──────────────────────────────────────

(defn parse-kanban-tasks
  "Parse kanban list handler response into a vector of task maps."
  [result]
  (let [text   (if (map? result) (:text result) result)
        parsed (when (string? text)
                 (result/rescue nil (json/read-str text :key-fn keyword)))]
    (cond
      (sequential? parsed) parsed
      (map? parsed)        (or (:tasks parsed) [])
      :else                [])))

(m/=> parse-kanban-tasks [:=> [:cat :any] [:sequential :any]])

(defn sort-by-priority-then-created
  "Sort tasks by priority DESC then creation-date ASC."
  [tasks]
  (let [priority-order {"high" 0 "priority-high" 0
                        "medium" 1 "priority-medium" 1
                        "low" 2 "priority-low" 2}]
    (vec (sort (fn [a b]
                 (let [pa (get priority-order (or (:priority a) "medium") 1)
                       pb (get priority-order (or (:priority b) "medium") 1)]
                   (if (= pa pb)
                     (compare (str (:id a)) (str (:id b)))
                     (compare pa pb))))
               tasks))))

(m/=> sort-by-priority-then-created [:=> [:cat [:maybe [:sequential :map]]] [:vector :map]])

(defn- apply-milestone-boundary-filter
  "Post-filter: exclude tasks from milestones whose prerequisites are incomplete.
   Config-gated via [:forge :milestone-boundary]. Graceful degradation."
  ([prioritized]
   (apply-milestone-boundary-filter
    prioritized
    {:enabled?  (config/get-service-value :forge :milestone-boundary :default false)
     :filter-fn (ext/get-extension :fb/milestone-boundary-filter)}))
  ([prioritized {:keys [enabled? filter-fn]}]
   (if (and enabled? filter-fn)
     (result/rescue prioritized
                    (let [{:keys [tasks excluded-count reason]} (filter-fn (:tasks prioritized))]
                      (when (pos? (or excluded-count 0))
                        (log/info "SURVEY: milestone-boundary excluded" excluded-count "tasks:" reason))
                      (-> prioritized
                          (assoc :tasks tasks)
                          (assoc :count (count tasks))
                          (update :blocked-count + (or excluded-count 0)))))
     prioritized)))

(defn plan-task-ids
  "Resolve a complete converted plan to its kanban IDs. Missing membership or dependency edges fail closed.
   Until cards carry stable step IDs, unique titles provide the conversion witness."
  [plan-id {:keys [plan-entry-fn task-entry-fn deps-fn]
            :or {plan-entry-fn memory/get-entry-by-id
                 task-entry-fn kanban/get-entry-by-id
                 deps-fn vulcan/get-task-deps}}]
  (when (or (not (string? plan-id)) (str/blank? plan-id))
    (throw (ex-info "Forge plan_id must be a non-blank memory ID" {:plan-id plan-id})))
  (let [entry (plan-entry-fn plan-id)
        _ (when-not (#{:plan "plan"} (:type entry))
            (throw (ex-info "Forge plan not found or not type plan" {:plan-id plan-id})))
        parsed (plan-parser/parse-plan (:content entry))
        steps (get-in parsed [:plan :steps])
        ids (set (deps-fn plan-id))
        cards (mapv (fn [id]
                      (let [entry (task-entry-fn id)
                            raw (:content entry)
                            content (if (string? raw) (json/read-str raw :key-fn keyword) raw)]
                        (when (#{:missing :invalid} (vulcan/entry-state entry))
                          (throw (ex-info "Forge plan references missing or invalid kanban card"
                                          {:plan-id plan-id :task-id id})))
                        (assoc content :id id)))
                    ids)
        by-title (group-by :title cards)]
    (when-not (and (:success parsed) (seq steps)
                   (= (count steps) (count ids))
                   (= (count steps) (count (set (map :title steps))))
                   (every? #(= 1 (count (get by-title (:title %)))) steps))
      (throw (ex-info "Forge plan conversion is incomplete or ambiguous; repair plan-to-kanban links before dispatch"
                      {:plan-id plan-id :step-count (count steps) :task-count (count ids)
                       :parse-error (:error parsed)})))
    (let [mapping (into {} (map (fn [step]
                                 [(:id step) (:id (first (get by-title (:title step))))]))
                        steps)]
      (doseq [step steps
              :let [id (get mapping (:id step))
                    actual (set (deps-fn id))]
              dependency (:depends-on step)
              :when (not (contains? actual (get mapping dependency)))]
        (throw (ex-info "Forge plan dependency edge missing; repair conversion before dispatch"
                        {:plan-id plan-id :task-id id :dependency-step dependency}))))
    ids))

(m/=> plan-task-ids [:=> [:cat :any [:maybe :map]] [:set :any]])

(defn- hydrate-task
  "Outcome of filling a ready task from its stored card read through `lookup`:
   {:task task-merged-with-card-detail}, or {:blocked {:task-id :state ...}} with
   :state :missing, :invalid, :not-todo (card no longer todo) or :lookup-error."
  [task lookup]
  (let [id (:id task)]
    (try
      (let [entry (lookup id)
            state (vulcan/entry-state entry)
            detail (when-not (#{:missing :invalid} state) (kt/task->detail entry))
            status (some-> (:status detail) name)]
        (cond
          (#{:missing :invalid} state) {:blocked {:task-id id :state state}}
          (not= "todo" status) {:blocked {:task-id id :state :not-todo :status status}}
          :else {:task (merge task (dissoc detail :id))}))
      (catch Exception e
        {:blocked {:task-id id :state :lookup-error :error (ex-message e)}}))))

(defn- hydrate-selection
  "Fill every ready task of a prioritized selection from its stored card.
   Tasks that cannot be filled leave :tasks for :blocked; :count and
   :blocked-count follow. Task order is kept."
  [{:keys [tasks] :as prioritized} lookup]
  (let [outcomes (mapv #(hydrate-task % lookup) tasks)
        ready (vec (keep :task outcomes))
        blocked (keep :blocked outcomes)]
    (-> prioritized
        (assoc :tasks ready :count (count ready))
        (update :blocked (fnil into []) blocked)
        (update :blocked-count (fnil + 0) (count blocked)))))

(defn survey
  "Query ready todo tasks. A supplied plan_id must resolve a complete conversion.
   task_ids intersects the plan scope; an explicit empty whitelist selects nothing.
   Every ready task is filled from its stored card (kt/task->detail over the entry
   read through :task-entry-fn, default kanban-facade/get-entry-by-id), so it carries
   :description and :context; a card that is missing, unreadable, not a kanban card
   or no longer todo is moved to :blocked instead of being selected. A plan card is
   read at most twice. Selection status distinguishes ready, blocked, no-ready, and
   proven plan completion."
  [{:keys [directory plan_id task_ids task_filter] :as opts}]
  (try
    (let [plan-ids (when (contains? opts :plan_id) (plan-task-ids plan_id opts))
          entry-fn (or (:task-entry-fn opts) kanban/get-entry-by-id)
          plan-entries (when plan-ids (into {} (map (fn [id] [id (entry-fn id)])) plan-ids))
          plan-states (when plan-entries
                        (into {} (map (fn [[id entry]] [id (vulcan/entry-state entry)])) plan-entries))
          plan-complete? (boolean (and (seq plan-states) (every? #{:done} (vals plan-states))))
          lookup (if plan-entries
                   (fn [id] (if (contains? plan-entries id) (get plan-entries id) (entry-fn id)))
                   entry-fn)
          response (c-kanban/handle-kanban {:command "list" :status "todo" :directory directory})
          _ (when (:isError response)
              (throw (ex-info "Forge kanban lookup failed" {:response response})))
          all-tasks (parse-kanban-tasks response)
          tasks (cond->> all-tasks
                  (some? plan-ids) (filterv #(contains? plan-ids (:id %)))
                  (some? task_ids) (filterv #(contains? (set task_ids) (:id %)))
                  (some? task_filter) (filterv #(str/starts-with? (or (:title %) "") task_filter)))
          prioritized (vulcan/prioritize-tasks
                       tasks #{} (dissoc opts :directory :plan_id :task_ids :task_filter))
          filtered (apply-milestone-boundary-filter (hydrate-selection prioritized lookup))
          selection-status (cond
                             (pos? (:count filtered 0)) :ready
                             (pos? (:blocked-count filtered 0)) :blocked
                             plan-complete? :complete
                             :else :no-ready)]
      (cond-> (assoc filtered :selection-status selection-status)
        (contains? opts :plan_id)
        (assoc :plan-id plan_id :plan-task-count (count plan-ids)
               :plan-states plan-states
               :plan-completed-count (count (filter #{:done} (vals plan-states)))
               :plan-complete? plan-complete?)))
    (catch Exception e
      (if (contains? opts :plan_id)
        (throw (ex-info "Forge plan survey failed; no tasks selected"
                        {:plan-id plan_id :error (ex-message e)} e))
        {:tasks [] :count 0 :selection-status :error :error (ex-message e)}))))

(def SurveyResult
  "A survey selection: the tasks it picked, how many, and why."
  [:map
   [:tasks [:sequential :map]]
   [:count nat-int?]
   [:selection-status [:enum :ready :blocked :no-ready :complete :error]]])

(m/=> survey [:=> [:cat [:maybe :map]] SurveyResult])

(defn survey-view
  "A survey result shaped for an MCP answer. Each task keeps :id :title :priority
   :project :wave-number, gains :execution (its card's provider, model, spawn-mode
   and presets) and :persona? true when the card routes it, and drops every other
   key, card :description and :context included. Keys outside :tasks are unchanged."
  [survey-result]
  (cond-> survey-result
    (contains? survey-result :tasks)
    (update :tasks
            (fn [tasks]
              (mapv (fn [task]
                      (let [execution (get-in task [:context :execution])]
                        (cond-> (select-keys task [:id :title :priority :project :wave-number])
                          (seq execution)
                          (assoc :execution (select-keys execution [:provider :model :spawn-mode :presets]))
                          (:persona execution)
                          (assoc :persona? true))))
                    tasks)))))

(m/=> survey-view [:=> [:cat :map] :map])

;; ── Forge Status ────────────────────────────────────────────────────────────

(defn forge-status*
  "Compute forge status dashboard data. Returns Result.
   Accepts forge-state atom for reading current state."
  [{:keys [directory]} forge-state]
  (let [state          @forge-state
        all-agents     (queries/get-all-slaves)
        lings          (->> all-agents (filter grant/ling-row?))
        active-lings   (filter #(#{:active :running :idle :spawning} (:slave/status %)) lings)
        terminal-lings (filter #(terminal-statuses (:slave/status %)) lings)
        kanban-result  (result/rescue nil
                                      (c-kanban/handle-kanban {:command "status" :directory directory}))
        budget-routing? (boolean (config/get-service-value :forge :budget-routing :default false))
        budget-summary  (when budget-routing?
                          (result/rescue {:error "budget-summary-failed"}
                                         (budget-router/fleet-budget-summary)))]
    (result/ok (cond-> {:forge  (assoc state :modes {:fsm            true
                                                     :legacy         (boolean (config/get-service-value :forge :legacy :default false))
                                                     :budget-routing budget-routing?})
                        :lings  {:total    (count lings)
                                 :active   (count active-lings)
                                 :terminal (count terminal-lings)
                                 :ids      (mapv :slave/id active-lings)}
                        :kanban kanban-result}
                 budget-summary (assoc :budget budget-summary)))))

(def AtomRef
  "A derefable state holder (the forge-state atom)."
  [:fn {:gen/fmap (fn [m] (atom m)) :gen/schema :map} #(instance? clojure.lang.IDeref %)])

(m/=> forge-status* [:=> [:cat [:maybe :map] AtomRef]
                     [:map [:ok [:map [:forge :map] [:lings [:map [:total nat-int?] [:active nat-int?]
                                                             [:terminal nat-int?] [:ids [:vector :any]]]]
                                 [:kanban :any] [:budget {:optional true} :any]]]]])
