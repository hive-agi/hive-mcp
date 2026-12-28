(ns hive-mcp.workflows.wrap-session
  "hive-events FSM spec for the Wrap Session (crystallization) workflow.

   The wrap workflow crystallizes session learnings into long-term memory:
     ::fsm/start -> ::gather -> ::adopt -> ::crystallize -> ::kg-edges -> ::notify -> ::evict -> ::end

   This is the Clojure handler implementation matching resources/fsm/wrap-session.edn.
   The EDN spec uses keyword handlers (:start, :gather, :crystallize, etc.) that are
   resolved to these functions at compile time via the handler-map.

   Design constraints (same as forge-belt):
   - Handlers are PURE functions: (resources, data) -> data'
   - Side effects flow through the resources map (territory)
   - The FSM is the map -- deterministic state transitions
   - Dispatch predicates are pure functions of state data
   - The degrade-continue envelope + evict + trace-log + always seams live in
     hive-mcp.workflows.support (boundary-step / continue / handle-evict /
     trace-log-enter / always / default-handle-error).

   Resources map (injected at run time):
     :harvest-fn     -- (fn [{:directory :agent-id :session-ref :parent-of}]
                        -> harvested-data). Takes the OPTS MAP so the
                        SessionRef reaches the harvest and its reads come back
                        scoped to the rows this wrap owns.
     :crystallize-fn -- (fn [harvested] -> {:summary-id str, :stats map, ...})
     :kg-edge-fn     -- (fn [summary-id source-ids project-id agent-id] -> {:created-count N})
     :contains-edge-fn -- (fn [summary-id child-ids project-id agent-id] -> {:created-count N})
                        Links this summary to the entries of the wraps it
                        ADOPTED, with :contains. Absent: no nesting edges.
     :notify-fn      -- (fn [agent-id session-id project-id stats] -> nil)
     :evict-fn       -- (fn [agent-id] -> {:evicted N})
     :session-ref-fn -- (fn [{:agent-id :project-id}] -> SessionRef) — the
                        identity this wrap runs as (hive-mcp.session.identity).
                        Absent: the wrap runs unscoped, as it did before.
     :adopt-fn       -- (fn [session-ref] -> [absorbed-wrap ...]) — this
                        coordinator's own lings' wraps plus adopted ad-hoc
                        sessions, each marked processed so it is consumed once.
     :parent-of      -- session-id -> parent session-id, for ownership walks
     :scope-fn       -- (fn [directory] -> project-id)
     :source-ids-fn  -- (fn [harvested] -> [string])
     :directory      -- string (working directory for project scoping)
     :agent-id       -- string (ling's slave-id for attribution)

   State data shape:
     {:agent-id       string   ;; ling identity for attribution
      :directory      string   ;; working directory
      :project-id     string   ;; derived from directory via scope-fn
      :harvested      map      ;; crystal harvest result
      :crystal-result map      ;; crystallize result (:summary-id, :stats)
      :source-ids     [string] ;; memory entry IDs for KG edges
      :kg-result      map      ;; KG edge creation result
      :notify-sent?   bool     ;; wrap_notify dispatched
      :eviction       map      ;; context eviction result
      :error          any}     ;; error info if in error state"

  (:require [hive.events.fsm :as fsm]
            [hive-mcp.workflows.support :as support]
            [malli.core :as m]
            [hive-mcp.workflows.schema :as wfs]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Dispatch Predicates (pure functions of state data)
;; =============================================================================

(defn harvested?
  "Check if harvest/gather produced data."
  [data]
  (some? (:harvested data)))

(m/=> harvested? [:=> [:cat wfs/Data] :boolean])

(defn crystallized?
  "Check if crystallization succeeded (no error in result).
   Degraded/skipped results are treated as non-fatal: the flow continues."
  [data]
  (and (some? (:crystal-result data))
       (or (:degraded (:crystal-result data))
           (:skipped (:crystal-result data))
           (not (get-in data [:crystal-result :error])))))

(m/=> crystallized? [:=> [:cat wfs/Data] wfs/Truthy])

(defn crystal-error?
  "Check if crystallization returned a FATAL error.
   A result marked :degraded or :skipped is NOT treated as a fatal error —
   the wrap flow continues in degraded mode (see 'Git Commit Optional'
   decision 20260213005110)."
  [data]
  (let [cr (:crystal-result data)]
    (and (some? (:error cr))
         (not (:degraded cr))
         (not (:skipped cr)))))

(m/=> crystal-error? [:=> [:cat wfs/Data] :boolean])

(def always
  "Dispatch predicate — always true. Shared seam (support/always)."
  #'support/always)

;; =============================================================================
;; Handlers (pure functions: resources x data -> data')
;;
;; EDN handler-map keys: :start, :gather, :crystallize, :kg-edges,
;;                       :notify, :evict, :end, :error
;; =============================================================================

(defn handle-start
  "Initialize a wrap session.
   Resolves agent-id and directory, derives project-id, and resolves the
   SessionRef this wrap runs as.
   EDN handler key: :start

   The SessionRef is what scopes everything downstream: which rows this wrap may
   harvest, which ling wraps it absorbs, and which rows it is allowed to clear.
   :session-ref-fn is injected (DIP) so the FSM stays testable without a swarm;
   when absent the wrap runs unscoped, exactly as it did before."
  [resources data]
  (let [{:keys [agent-id directory project-id]}
        (support/resolve-session-identity resources data)
        session-ref-fn (:session-ref-fn resources)
        session-ref (when session-ref-fn
                      (session-ref-fn {:agent-id agent-id :project-id project-id}))]
    (assoc data
           :agent-id agent-id
           :directory directory
           :project-id project-id
           :session-ref session-ref
           :parent-of (or (:parent-of resources) {})
           :error nil)))

(m/=> handle-start
  [:=> [:cat wfs/Resources wfs/Data]
   [:map [:agent-id :any] [:directory :any] [:project-id :any]
    [:session-ref :any] [:parent-of :any] [:error :nil]]])

(defn handle-adopt
  "Absorb the wraps this session OWNS before crystallizing.
   EDN handler key: :adopt

   Two sources, both scoped by the SessionRef from :start:
     - the wraps of this coordinator's own lings (by parent-session-id, not by
       project: two coordinators share a project and would eat each other's);
     - ad-hoc sessions this coordinator adopts under the HCR rules.

   Each absorbed wrap is marked processed, so it is consumed exactly once. A
   ling adopts nothing: its own wrap permeates UP instead.

   Degraded mode: adoption is additive context, never the point of the wrap, so
   a failure here leaves :adopted empty and the flow continues."
  [resources data]
  (let [adopt-fn (:adopt-fn resources)
        ref (:session-ref data)]
    (support/boundary-step data
      {:present? (boolean (and adopt-fn ref (= :coordinator (:session/kind ref))))
       :run    (fn [d] (assoc d :adopted (adopt-fn ref)))
       :absent (fn [d] (assoc d :adopted []))
       :policy support/continue
       :spec   {:log-msg "wrap-session: adopt failed — continuing without child wraps:"
                :delta (fn [t] {:adopted []
                                :adopt-degraded true
                                :adopt-error (ex-message t)})}})))

(m/=> handle-adopt [:=> [:cat wfs/Resources wfs/Data] [:map [:adopted :any]]])

(defn handle-gather
  "Harvest session data for crystallization.
   EDN handler key: :gather

   harvest-fn takes the OPTS MAP, not a bare directory, so the SessionRef
   resolved at ::start reaches the harvest and the reads come back scoped to
   the rows this wrap owns. A harvest given no ref stays fleet-wide, which is
   the pre-2026-09-15 behaviour. Kanban 20260915164015-7e057e5b.

   Degraded mode: if harvest-fn throws (e.g. nREPL/HTTP down), logs a
   warning, marks :harvested as {:degraded true}, and attaches an empty
   placeholder so the FSM can continue."
  [resources data]
  (let [harvest-fn (:harvest-fn resources)
        {:keys [directory session-ref parent-of agent-id]} data]
    (support/boundary-step data
      {:run   (fn [d] (assoc d :harvested (harvest-fn {:directory directory
                                                       :agent-id agent-id
                                                       :session-ref session-ref
                                                       :parent-of parent-of})))
       :policy support/continue
       :spec  {:log-msg "wrap-session: harvest failed — continuing in degraded mode:"
               :delta (fn [t] {:harvested {:degraded true
                                           :error (ex-message t)
                                           :progress-notes []
                                           :completed-tasks []
                                           :git-commits []
                                           :summary {}}})}})))

(m/=> handle-gather [:=> [:cat wfs/Resources wfs/Data] [:map [:harvested :any]]])

(defn handle-crystallize
  "Crystallize harvested session data into long-term memory.
   EDN handler key: :crystallize

   Degraded mode: if crystallize-fn throws, logs a warning and produces a
   :crystal-result marked :skipped/:degraded so the wrap still succeeds."
  [resources data]
  (let [crystallize-fn (:crystallize-fn resources)
        source-ids-fn (or (:source-ids-fn resources) (constantly []))
        harvested (:harvested data)]
    (support/boundary-step data
      {:run   (fn [d]
                (let [result (crystallize-fn harvested)
                      source-ids (source-ids-fn harvested)]
                  (assoc d
                         :crystal-result result
                         :source-ids source-ids)))
       :policy support/continue
       :spec  {:log-msg "wrap-session: crystallize failed — continuing in degraded mode:"
               :delta (fn [t] {:crystal-result {:skipped true
                                                :degraded true
                                                :error (ex-message t)
                                                :stats {}}
                               :source-ids []})}})))

(m/=> handle-crystallize [:=> [:cat wfs/Resources wfs/Data] [:map [:crystal-result :any] [:source-ids :any]]])

(defn adopted-entry-ids
  "Memory entry ids carried by the wraps this coordinator absorbed.

   A wrap-queue row records what its ling created as :wrap-queue/created-ids;
   those entries are what the coordinator's summary CONTAINS. Pure, so the
   nesting rule is testable without a store. Kanban 20260915164015-7e057e5b."
  [adopted]
  (->> adopted
       (mapcat (fn [w] (or (:wrap-queue/created-ids w) (:created-ids w))))
       (remove nil?)
       distinct
       vec))

(m/=> adopted-entry-ids [:=> [:cat [:maybe [:sequential [:maybe :map]]]] [:vector :any]])

(defn handle-kg-edges
  "Create :derived-from KG edges linking summary to source entries, and
   :contains edges linking this summary to the wraps it ADOPTED.
   EDN handler key: :kg-edges

   The two are separate obligations. :derived-from says the summary was built
   from these entries; :contains says this coordinator's session nests those
   ling sessions, which is what makes a coordinator summary readable as the
   root of its subtree instead of a sibling of it. A ling adopts nothing, so
   :contains-result is simply skipped there.

   Degraded mode: each leg degrades on its own -- a :contains failure must not
   cost the :derived-from edges, which are the ones the summary needs to be
   reachable at all."
  [resources data]
  (let [{:keys [project-id agent-id adopted]} data
        summary-id (get-in data [:crystal-result :summary-id])
        source-ids (:source-ids data)
        kg-edge-fn (:kg-edge-fn resources)
        contains-fn (:contains-edge-fn resources)
        child-ids (adopted-entry-ids adopted)
        with-derived
        (support/boundary-step data
          {:present? (boolean (and kg-edge-fn summary-id (seq source-ids)))
           :run    (fn [d] (assoc d :kg-result (kg-edge-fn summary-id source-ids project-id agent-id)))
           :absent (fn [d] (assoc d :kg-result {:created-count 0 :skipped true}))
           :policy support/continue
           :spec   {:log-msg "wrap-session: kg-edges failed — continuing in degraded mode:"
                    :delta (fn [t] {:kg-result {:created-count 0
                                                :skipped true
                                                :degraded true
                                                :error (ex-message t)}})}})]
    (support/boundary-step with-derived
      {:present? (boolean (and contains-fn summary-id (seq child-ids)))
       :run    (fn [d] (assoc d :contains-result
                              (contains-fn summary-id child-ids project-id agent-id)))
       :absent (fn [d] (assoc d :contains-result {:created-count 0 :skipped true}))
       :policy support/continue
       :spec   {:log-msg "wrap-session: contains-edges failed — continuing in degraded mode:"
                :delta (fn [t] {:contains-result {:created-count 0
                                                  :skipped true
                                                  :degraded true
                                                  :error (ex-message t)}})}})))

(m/=> handle-kg-edges [:=> [:cat wfs/Resources wfs/Data] [:map [:kg-result :map] [:contains-result :map]]])

(defn handle-notify
  "Emit wrap_notify event for hivemind permeation.
   EDN handler key: :notify

   Degraded mode: if notify-fn throws, :notify-sent? is false and
   :notify-error captures the reason; wrap still continues."
  [resources data]
  (let [notify-fn (:notify-fn resources)
        {:keys [agent-id project-id crystal-result]} data
        session-id (:session crystal-result)
        stats (if (map? (:stats crystal-result)) (:stats crystal-result) {})]
    (support/boundary-step data
      {:present? (some? notify-fn)
       :run    (fn [d] (notify-fn agent-id session-id project-id stats)
                 (assoc d :notify-sent? true))
       :absent (fn [d] (assoc d :notify-sent? true))
       :policy support/continue
       :spec   {:log-msg "wrap-session: notify failed — continuing in degraded mode:"
                :delta (fn [t] {:notify-sent? false
                                :notify-degraded true
                                :notify-error (ex-message t)})}})))

(m/=> handle-notify [:=> [:cat wfs/Resources wfs/Data] [:map [:notify-sent? :boolean]]])

(defn handle-evict
  "Evict context-store entries for the completing agent.
   EDN handler key: :evict

   Degraded mode (continue policy): if evict-fn throws, marks :eviction as
   {:skipped true :degraded true}; wrap continues to :end."
  [resources data]
  (support/handle-evict resources data support/continue))

(m/=> handle-evict [:=> [:cat wfs/Resources wfs/Data] [:map [:eviction wfs/Eviction]]])

(defn handle-end
  "Terminal state handler. Returns final wrap summary.
   EDN handler key: :end

   Includes :notify-degraded/:notify-error when the notify step ran in
   degraded mode (see 'Git Commit Optional' decision 20260213005110), and
   :contains-result for the adoption nesting edges."
  [_resources {:keys [data]}]
  (select-keys data [:agent-id :project-id :session-ref :crystal-result
                     :kg-result :contains-result
                     :notify-sent? :notify-degraded :notify-error
                     :adopted :adopt-degraded :adopt-error
                     :eviction]))

(m/=> handle-end [:=> [:cat wfs/Resources wfs/Fsm] :map])

(def handle-error
  "Error state handler. Captures error context and throws.
   EDN handler key: :error"
  (support/default-handle-error "Wrap session workflow error"
                                [:crystal-result :error]))

;; =============================================================================
;; Handler Map (for EDN spec registration in workflow registry)
;; =============================================================================

(def handler-map
  "Maps EDN keyword handlers to implementation functions.
   Used by registry/register-handlers! for EDN spec compilation.

   Stored as VARS so a reload of this namespace reaches the table
   (20260817195749-0d407e9c). Cleared by the same trace that cleared
   complete-session/handler-map: `hive.events.fsm/compile` only does
   `(get handlers-map handler)` and rejects nil, `validate-state-spec` only
   asks `(nil? handler)`, and `normalize-handler` calls
   `(handler resources data)`. Nothing on the HANDLER path tests `fn?`. The
   predicate path is a different story, see 20260916133344-05d7e65b."
  {:start       #'handle-start
   :gather      #'handle-gather
   :adopt       #'handle-adopt
   :crystallize #'handle-crystallize
   :kg-edges    #'handle-kg-edges
   :notify      #'handle-notify
   :evict       #'handle-evict
   :end         #'handle-end
   :error       #'handle-error})

;; =============================================================================
;; In-Code FSM Spec (inline functions, no EDN needed)
;; =============================================================================

(def wrap-session-spec
  "hive-events FSM spec for the wrap session workflow.
   Uses inline functions -- no handler-map needed at compile time.

   State graph:
   ```
   ::fsm/start --> ::gather --> ::adopt --> ::crystallize -+--> ::kg-edges --> ::notify --> ::evict --> ::end
                                                           |
                                                           +--> ::error (crystal error)
   ```"
  {:fsm
   {::fsm/start
    {:handler    handle-start
     :dispatches [[::gather (fn [data] (and (:agent-id data)
                                            (not (:error data))))]
                  [::fsm/error (fn [data] (some? (:error data)))]]}

    ::gather
    {:handler    handle-gather
     :dispatches [[::adopt harvested?]
                  [::fsm/error always]]}

    ::adopt
    {:handler    handle-adopt
     :dispatches [[::crystallize always]]}

    ::crystallize
    {:handler    handle-crystallize
     :dispatches [[::fsm/error crystal-error?]
                  [::kg-edges always]]}

    ::kg-edges
    {:handler    handle-kg-edges
     :dispatches [[::notify always]]}

    ::notify
    {:handler    handle-notify
     :dispatches [[::evict always]]}

    ::evict
    {:handler    handle-evict
     :dispatches [[::fsm/end always]]}

    ::fsm/end
    {:handler handle-end}

    ::fsm/error
    {:handler handle-error}}

   :opts
   {:max-trace 50

    :pre support/trace-log-enter}})

;; =============================================================================
;; Compilation & Execution API
;; =============================================================================

(defn compile-wrap
  "Compile the wrap session FSM spec. Call once, reuse the compiled FSM."
  []
  (fsm/compile wrap-session-spec))

(m/=> compile-wrap [:=> [:cat] wfs/CompiledFsm])

(defn run-wrap
  "Execute a compiled wrap session FSM.

   Args:
     compiled-fsm -- Result of compile-wrap
     resources    -- Map of side-effect functions and config
     opts         -- Optional initial data overrides

   Returns:
     Final data map with wrap results."
  ([compiled-fsm resources]
   (run-wrap compiled-fsm resources {}))
  ([compiled-fsm resources opts]
   (fsm/run compiled-fsm
            resources
            {:data (merge {:agent-id nil
                           :directory nil
                           :project-id nil}
                          opts)})))

(m/=> run-wrap
  [:function
   [:=> [:cat wfs/CompiledFsm wfs/Resources] wfs/RunResult]
   [:=> [:cat wfs/CompiledFsm wfs/Resources [:maybe :map]] wfs/RunResult]])

(defn run-wrap-session
  "Convenience: compile and run a single wrap session.

   Example:
   ```clojure
   (run-wrap-session
     {:harvest-fn     collect/harvest-all
      :crystallize-fn (fn [h] (synthesis/synthesize h))
      :kg-edge-fn     create-derived-from-edges!
      :notify-fn      emit-wrap-notify!
      :evict-fn       evict-agent-context!
      :source-ids-fn  extract-source-ids
      :scope-fn       scope/get-current-project-id
      :directory      \"/home/user/project\"
      :agent-id       \"swarm-worker-123\"})
   ```"
  ([resources]
   (run-wrap-session resources {}))
  ([resources opts]
   (run-wrap (compile-wrap) resources opts)))

(m/=> run-wrap-session
  [:function
   [:=> [:cat wfs/Resources] wfs/RunResult]
   [:=> [:cat wfs/Resources [:maybe :map]] wfs/RunResult]])
