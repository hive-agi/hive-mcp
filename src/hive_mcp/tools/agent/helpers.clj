(ns hive-mcp.tools.agent.helpers
  "Shared helper functions for agent tool handlers."
  (:require [hive-mcp.tools.swarm.core :as swarm-core]
            [hive-mcp.agent.type-registry :as agent-type-registry]
            [hive-spi.editor.services :as svc]
            [taoensso.timbre :as log]
            [clojure.data.json :as json]
            [hive-mcp.tools.agent.reconcile :as reconcile]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn generate-agent-id
  "Generate unique agent ID with type prefix."
  [agent-type]
  (str (name agent-type) "-" (java.util.UUID/randomUUID)))

(defn format-agent
  "Format agent data for response, exposing unverified restore liveness and,
   for a ling on a registered headless backend, how long ago its loop last
   made progress (`:liveness-age-ms`).

   OBSERVABILITY (feedback 2026-12-15, item 7): a row also carries WHAT the
   ling runs on and HOW MUCH it has spent, when the registry/telemetry knows
   it. `:backend`, `:provider` and `:model` are stamped at spawn
   (`hive-mcp.agent.ling.spawn/stamp-spawn-metadata!`), `:effort` likewise,
   and `:turns`/`:cost-usd` come from the run's telemetry where the backend
   reports them (`annotate-liveness`). An unknown value is ABSENT, never a
   fabricated zero: a terminal-mode ling reports no turns and no cost, and
   `0` spent is not the same fact as `not reported`.

   A silent row that no headless backend knows carries `:unconfirmed true`
   and `:age-ms`, the milliseconds since its last sign of life (G2); a row
   that is not marked has neither key."
  [agent-data]
  (when agent-data
    (let [base {:id (:slave/id agent-data)
                :status (:slave/status agent-data)
                :type (agent-type-registry/depth->agent-type (:slave/depth agent-data))
                :cwd (:slave/cwd agent-data)
                :project-id (:slave/project-id agent-data)}]
      (cond-> base
        (:slave/parent agent-data) (assoc :parent (:slave/parent agent-data))
        (:slave/grant agent-data) (assoc :grant (:slave/grant agent-data))
        (:slave/presets agent-data) (assoc :presets (:slave/presets agent-data))
        (:slave/created-at agent-data) (assoc :created-at (:slave/created-at agent-data))
        (:slave/liveness agent-data) (assoc :liveness (:slave/liveness agent-data))
        (:slave/orphan-reason agent-data) (assoc :reason (:slave/orphan-reason agent-data))
        (:slave/last-event-at agent-data) (assoc :last-event-at (:slave/last-event-at agent-data))
        (:ling/effort agent-data) (assoc :effort (:ling/effort agent-data))
        (:ling/backend agent-data) (assoc :backend (:ling/backend agent-data))
        (and (:ling/spawn-mode agent-data) (not (:ling/backend agent-data)))
        (assoc :backend (:ling/spawn-mode agent-data))
        (:ling/provider agent-data) (assoc :provider (:ling/provider agent-data))
        (:ling/model agent-data) (assoc :model (:ling/model agent-data))
        (some? (:slave/turns agent-data)) (assoc :turns (:slave/turns agent-data))
        (some? (:slave/cost-usd agent-data)) (assoc :cost-usd (:slave/cost-usd agent-data))
        (some? (:slave/liveness-age-ms agent-data)) (assoc :liveness-age-ms (:slave/liveness-age-ms agent-data))
        (true? (:slave/unconfirmed? agent-data)) (assoc :unconfirmed true)
        (some? (:slave/silence-age-ms agent-data)) (assoc :age-ms (:slave/silence-age-ms agent-data))))))

(defn format-agents
  "Format a list of agents for response."
  [agents]
  (let [formatted (->> agents
                       (map format-agent)
                       (remove nil?)
                       vec)]
    {:agents formatted
     :count (count formatted)
     :by-type (frequencies (map :type formatted))
     :by-status (frequencies (map :status formatted))}))

(defn query-elisp-lings
  "Query elisp for lings that may not be in DataScript. nil means unavailable,
   while an empty sequence means a successful, empty membership query.
   The vessel is asked only when one is registered (`swarm-core/vessel-registered?`),
   so a headless host with no editor answers nil at once instead of waiting
   out a vessel timeout. A row carries `:ling/spawn-mode` only when the editor
   names a real one: it says \"headless\" for any id it merely heard shout."
  []
  (when (swarm-core/swarm-addon-available?)
    (let [{:keys [success result timed-out]}
          (svc/invoke :vessel :dispatch {:op :swarm/list-lings} 3000)]
      (when (and success (not timed-out))
        (try
          (let [parsed (json/read-str result :key-fn keyword)]
            (when (sequential? parsed)
              (->> parsed
                   (map (fn [ling]
                          (let [mode (some-> (:spawn-mode ling) not-empty keyword)]
                            (cond-> {:slave/id (or (:slave-id ling) (:slave_id ling))
                                     :slave/name (:name ling)
                                     :slave/status (keyword (or (:status ling) "idle"))
                                     ;; Emacs reports no parent: an elisp-only ling is depth 1.
                                     :slave/depth 1
                                     :slave/cwd (:cwd ling)
                                     :slave/project-id (:project-id ling)
                                     :slave/presets (:presets ling)}
                              (and mode (not= :headless mode)) (assoc :ling/spawn-mode mode)))))
                   (filter :slave/id))))
          (catch Exception e
            (log/debug "Failed to parse elisp lings:" (ex-message e))
            nil))))))

(defn split-elisp-lings
  "Merge DataScript agents with elisp lings, DataScript taking precedence, as
   {:agents rows :hidden rows}. Elisp rows are reconciled against `:probe` (an
   ILivenessEvidence, default: live registries). `:hidden` holds what
   `reconcile/reconcile-split` leaves out: dead orphans, rows whose run ended
   (`reconcile/ended-row?`), and orphaned rows continued under a later name. With
   `:include-stale?` they are in `:agents` instead."
  [ds-agents {:keys [probe include-stale? elisp-lings]}]
  (try
    (let [elisp-lings (or elisp-lings (query-elisp-lings) [])
          ds-ids      (set (map :slave/id ds-agents))
          elisp-only  (remove #(ds-ids (:slave/id %)) elisp-lings)
          {:keys [kept hidden]} (reconcile/reconcile-split
                                 (or probe (reconcile/live-evidence))
                                 elisp-only
                                 {:include-stale? include-stale?})]
      (log/debug "Merging agents: DataScript=" (count ds-agents)
                 "elisp-only=" (count kept) "hidden=" (count hidden))
      {:agents (concat ds-agents kept) :hidden hidden})
    (catch Exception e
      (log/warn "Failed to merge elisp lings (returning DataScript only):" (ex-message e))
      {:agents ds-agents :hidden []})))

(defn merge-with-elisp-lings
  "The rows `split-elisp-lings` lists, without the hidden ones."
  ([ds-agents] (merge-with-elisp-lings ds-agents {}))
  ([ds-agents opts] (:agents (split-elisp-lings ds-agents opts))))

;; =============================================================================
;; Contracts (kept in this namespace: tools.agent is a frozen extraction prefix)
;; =============================================================================

(def Port
  "A function-valued port argument (status fn, task lookup, normalizer...).
   ifn?, never fn?: sets, keywords and maps are callable too."
  [:fn {:gen/elements [(constantly nil) identity :slave/id]} ifn?])

(def FormattedAgent
  "One agent as `format-agent` reports it. The five base keys are always
   present (nil when the row lacks them); the rest only when set.
   `:unconfirmed` and `:age-ms` are the mark and the age since the last sign
   of life of a silent row no headless backend knows (G2)."
  [:map
   [:id [:maybe :string]]
   [:status [:maybe :keyword]]
   [:type [:maybe :keyword]]
   [:cwd [:maybe :string]]
   [:project-id [:maybe :string]]
   [:parent {:optional true} :string]
   [:grant {:optional true} :map]
   [:presets {:optional true} [:sequential :string]]
   [:created-at {:optional true} :any]
   [:liveness {:optional true} [:or :keyword :string]]
   [:reason {:optional true} :string]
   [:last-event-at {:optional true} :string]
   [:effort {:optional true} [:maybe [:or :keyword :string]]]
   [:backend {:optional true} [:maybe [:or :keyword :string]]]
   [:provider {:optional true} [:maybe :string]]
   [:model {:optional true} [:maybe :string]]
   [:turns {:optional true} [:maybe number?]]
   [:cost-usd {:optional true} [:maybe number?]]
   [:liveness-age-ms {:optional true} number?]
   [:unconfirmed {:optional true} [:= true]]
   [:age-ms {:optional true} [:maybe :int]]])

(def AgentRows
  "Agent rows as callers hand them: a seq of row maps, or nil."
  [:maybe [:sequential [:maybe reconcile/AgentRow]]])

(def FormattedAgents
  "What `format-agents` answers."
  [:map
   [:agents [:vector FormattedAgent]]
   [:count nat-int?]
   [:by-type [:map-of [:maybe :keyword] pos-int?]]
   [:by-status [:map-of [:maybe :keyword] pos-int?]]])

(def MergeOpts
  "merge-with-elisp-lings options; :elisp-lings bypasses the editor query."
  [:maybe [:map
           [:probe {:optional true} [:maybe reconcile/LivenessProbe]]
           [:include-stale? {:optional true} :any]
           [:elisp-lings {:optional true} [:maybe [:sequential reconcile/AgentRow]]]]])

(m/=> split-elisp-lings
      [:=> [:cat AgentRows MergeOpts]
       [:map
        [:agents [:maybe [:sequential [:maybe reconcile/AgentRow]]]]
        [:hidden [:vector reconcile/AgentRow]]]])

(m/=> generate-agent-id [:=> [:cat [:or :keyword :string]] [:string {:min 1}]])

(m/=> format-agent [:=> [:cat [:maybe reconcile/AgentRow]] [:maybe FormattedAgent]])

(m/=> format-agents [:=> [:cat AgentRows] FormattedAgents])

(m/=> query-elisp-lings [:=> [:cat] [:maybe [:sequential reconcile/AgentRow]]])

(m/=> merge-with-elisp-lings
      [:function
       [:=> [:cat AgentRows] [:maybe [:sequential [:maybe reconcile/AgentRow]]]]
       [:=> [:cat AgentRows MergeOpts] [:maybe [:sequential [:maybe reconcile/AgentRow]]]]])
