(ns hive-mcp.workflows.strategy-registry
  "method-keyword -> IDispatchStrategy registry-of-records.

   The :method dispatch seam. Addon `(hooks)` map entries whose key namespace is
   \"wf\" route here via register-by-key! / deregister-by-owner! (addons.core).
   Each entry is a WorkflowStrategyEntry ADT carrying {:method :strategy :owner}.

   Owner = addon-id keyword (or :wf/core for the boot-seeded :wf/default Noop).
   Resolvers ALWAYS return an IDispatchStrategy (LSP): the boot-seeded
   :wf/default backs every lookup, so a caller cannot tell a default from an
   addon contribution and never gets nil.

   Conflict policy (mirrors saa.registry.planners):
     same method + same owner      -> idempotent silent replace
     same method + different owner -> :wf/registry-conflict warn-log, first-write-wins"
  (:require [hive-mcp.workflows.strategy :as strategy :refer [WorkflowStrategyEntry]]
            [hive-dsl.adt :refer [adt-case]]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private default-id :wf/default)
(def ^:private core-owner :wf/core)

;; =============================================================================
;; State
;; =============================================================================

(defonce ^:private state
  (atom {:by-id    {}    ;; :method -> {:strategy rec :owner kw :registered-at inst}
         :by-owner {}})) ;; owner-kw -> #{:method}

(def Strategy
  "An IDispatchStrategy. Generates the core Noop."
  [:fn {:gen/fmap (fn [_] (strategy/->NoopDispatchStrategy)) :gen/schema :nil
        :error/message "must satisfy IDispatchStrategy"}
   #(strategy/dispatch-strategy? %)])

(def Outcome
  "A registration outcome."
  [:enum :ok :replaced :conflict])

(def Entry
  "A stored registry entry."
  [:map [:strategy :any] [:owner :any]
   [:registered-at [:fn {:gen/fmap (fn [_] (java.time.Instant/now)) :gen/schema :nil}
                    #(instance? java.time.Instant %)]]])

;; =============================================================================
;; Registration
;; =============================================================================

(defn register!
  "Register an IDispatchStrategy under owner, keyed by method.
   Returns :ok | :replaced | :conflict. entry shape: {:strategy <IDispatchStrategy>}."
  [owner method entry]
  (let [now     (java.time.Instant/now)
        v       (assoc entry :owner owner :registered-at now)
        outcome (atom :ok)]
    (swap! state
           (fn [{:keys [by-id by-owner]}]
             (let [existing (get by-id method)]
               (cond
                 (nil? existing)
                 (do (reset! outcome :ok)
                     {:by-id    (assoc by-id method v)
                      :by-owner (update by-owner owner (fnil conj #{}) method)})

                 (= owner (:owner existing))
                 (do (reset! outcome :replaced)
                     {:by-id    (assoc by-id method v)
                      :by-owner by-owner})

                 :else
                 (do (reset! outcome :conflict)
                     {:by-id by-id :by-owner by-owner})))))
    (when (= :conflict @outcome)
      (log/warn "[workflows.strategy-registry] :wf/registry-conflict"
                {:method         method
                 :existing-owner (:owner (get-in @state [:by-id method]))
                 :rejected-owner owner}))
    @outcome))

(m/=> register! [:=> [:cat :any :any [:map [:strategy :any]]] Outcome])

(defn deregister-by-owner!
  "Remove every strategy registered by `owner`. Returns set of removed methods."
  [owner]
  (let [removed (atom #{})]
    (swap! state
           (fn [{:keys [by-id by-owner]}]
             (let [ids (get by-owner owner #{})]
               (reset! removed ids)
               {:by-id    (apply dissoc by-id ids)
                :by-owner (dissoc by-owner owner)})))
    @removed))

(m/=> deregister-by-owner! [:=> [:cat :any] [:set :any]])

;; =============================================================================
;; Hook-key facade — routed by addons.core "wf" branch
;; =============================================================================

(defn register-by-key!
  "Route \"wf\" addon `(hooks)` entries into the registry.

   `entries` is a WorkflowStrategyEntry ADT value or a vector of them. Each is
   validated via adt-case exhaustiveness; owner is the addon-id. `k` is accepted
   for hook-walk symmetry; routing is by the entry's :method.

   Returns a vector of per-entry outcomes (:ok | :replaced | :conflict | :ignored)."
  [owner k entries]
  (let [entries (cond (sequential? entries) entries
                      (map? entries)        [entries]
                      :else                 nil)]
    (when (nil? entries)
      (log/warn "[workflows.strategy-registry] non-entry value for hook key — skipping"
                {:owner owner :key k}))
    (mapv (fn [entry]
            (if (strategy/workflow-strategy-entry? entry)
              (adt-case WorkflowStrategyEntry entry
                :wf/strategy (register! owner (:method entry) {:strategy (:strategy entry)}))
              (do (log/warn "[workflows.strategy-registry] non-WorkflowStrategyEntry value — ignored"
                            {:owner owner :key k :entry entry})
                  :ignored)))
          (or entries []))))

(m/=> register-by-key! [:=> [:cat :any :any :any] [:vector [:enum :ok :replaced :conflict :ignored]]])

;; =============================================================================
;; Resolvers — ALWAYS return an IDispatchStrategy (LSP)
;; =============================================================================

(defn lookup
  "Return the registered entry for a method, or nil."
  [method]
  (get-in @state [:by-id method]))

(m/=> lookup [:=> [:cat :any] [:maybe Entry]])

(defn lookup-strategy-or-default
  "Return the IDispatchStrategy for `method`, else the :wf/default entry, else a
   freshly-constructed NoopDispatchStrategy. Never nil (LSP) — seed-independent."
  ([] (lookup-strategy-or-default default-id))
  ([method]
   (or (some-> (lookup method) :strategy)
       (some-> (lookup default-id) :strategy)
       (strategy/->NoopDispatchStrategy))))

(m/=> lookup-strategy-or-default
  [:function
   [:=> [:cat] Strategy]
   [:=> [:cat :any] Strategy]])

(defn all-methods
  "Sorted vector of all registered method keywords."
  []
  (vec (sort (keys (:by-id @state)))))

(m/=> all-methods [:=> [:cat] [:vector :any]])

(defn snapshot
  "Immutable snapshot of the registry. :version is a hash callers can stamp."
  []
  (let [s @state]
    {:version (hash s) :data s}))

(m/=> snapshot
  [:=> [:cat]
   [:map [:version :int] [:data [:map [:by-id [:map-of :any Entry]] [:by-owner [:map-of :any [:set :any]]]]]]])

(defn reset-for-test!
  "Clear the registry. Test-only."
  []
  (reset! state {:by-id {} :by-owner {}}))

(m/=> reset-for-test! [:=> [:cat] [:map [:by-id [:map-of {:max 0} :any :any]] [:by-owner [:map-of {:max 0} :any :any]]]])

;; =============================================================================
;; Bootstrap: seed :wf/default Noop before the first addon registration arrives
;; =============================================================================

(defonce ^:private __wf-default-seeded__
  (register! core-owner default-id {:strategy (strategy/->NoopDispatchStrategy)}))
