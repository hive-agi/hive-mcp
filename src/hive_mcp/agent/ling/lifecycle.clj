(ns hive-mcp.agent.ling.lifecycle
  "Lifecycle helpers for Ling agents: mode/strategy resolution, API key
   bridging, ctx building, and critical-operation guards.

   Split from `hive-mcp.agent.ling` (hotspot #20) — pure helpers with no
   dependency on the Ling record or spawn path, safe to require from both
   the spawn and status submodules."
  (:require [hive-mcp.agent.ling.terminal-registry :as terminal-reg]
            [hive-mcp.agent.ling.headless-registry :as headless-reg]
            [hive-mcp.swarm.datascript.lings :as ds-lings]
            [hive-mcp.swarm.datascript.schema :as schema]
            [hive-mcp.config.core :as global-config]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [hive-mcp.config.ling-defaults :as ling-defaults]
            [malli.core :as m]
            [hive-mcp.agent.ling.strategy :as strategy]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private provider->secret-key
  "Maps provider keyword to config secret key for API key resolution."
  {:openrouter :openrouter-api-key
   :openai     :openai-api-key
   :venice     :venice-api-key
   :groq       :groq-api-key
   :together   :together-api-key
   :fireworks  :fireworks-api-key})

(defn resolve-api-key-for-provider
  "Resolve API key from hive-mcp config secrets for a given provider.
   Returns the key string or nil. Bridges config.edn secrets -> headless spawn."
  [provider]
  (when-let [secret-key (get provider->secret-key (keyword provider))]
    (r/rescue nil (global-config/get-secret secret-key))))

(m/=> resolve-api-key-for-provider [:=> [:cat [:maybe [:or :keyword :string]]] [:maybe :string]])

(defn default-spawn-mode
  "Spawn mode applied when a caller supplies none.
   Single source of truth for the default — `resolve-effective-mode`,
   `hive-mcp.agent.ling.spawn/->ling` and the MCP spawn handlers all call
   it, and tests assert against it rather than restating a literal.

   Operator-settable: config.edn [:ling :default-spawn-mode] >
   HIVE_LING_DEFAULT_SPAWN_MODE > :headless (see
   `hive-mcp.config.ling-defaults`). Read per call, never captured."
  []
  (ling-defaults/default-spawn-mode))

(m/=> default-spawn-mode [:=> [:cat] :keyword])

(defn resolve-effective-mode
  "Raw spawn inputs -> effective spawn mode keyword.

   Provider/model are NOT inputs — they're orthogonal infrastructure
   concerns consumed by the backend's LLM router, not the spawn-mode
   resolver (DDD: spawn-mode is a domain decision, provider routing is
   infrastructure).

   When `:spawn-mode` is :headless, the concrete backend keyword is
   resolved via headless-registry/resolve-default-backend (priority-ranked
   addon backends, honoring operator override in
   ~/.config/hive-mcp/config.edn `[:headless :default-backend]`).
   hive-mcp never names a concrete backend — addons contribute keywords
   via META-INF discovery + register-headless! / register-mode!.

   When :spawn-mode is any other valid keyword, returned unchanged.
   When omitted, defaults to `(default-spawn-mode)` — operator config."
  [{:keys [spawn-mode]}]
  (let [raw-mode (or spawn-mode (default-spawn-mode))]
    (if (= raw-mode :headless)
      (or (headless-reg/resolve-default-backend nil)
          (do (log/warn "No headless backend resolvable, leaving :headless abstract"
                        {:registered (headless-reg/registered-headless)})
              :headless))
      raw-mode)))

(m/=> resolve-effective-mode
      [:=> [:cat [:maybe [:map [:spawn-mode {:optional true} [:maybe :keyword]]]]] :keyword])

(defn resolve-strategy
  "Get the ILingStrategy implementation for a spawn mode.
   Checks terminal registry first, then headless registry.
   Pure OCP — no hardcoded strategy constructors."
  [mode]
  (or (terminal-reg/resolve-terminal-strategy mode)
      (headless-reg/resolve-headless-strategy mode)
      (throw (ex-info (str "No strategy registered for mode: " mode)
                      {:mode mode
                       :registered-terminals (terminal-reg/registered-terminals)
                       :registered-headless (headless-reg/registered-headless)}))))

;; An unregistered mode throws ex-info naming the registered ones.
(m/=> resolve-strategy [:=> [:cat :any] strategy/LingStrategy])

(def LingCtx
  "The context map a strategy call receives. The six identity keys are always
   present (nil when the ling has none); the rest appear only when set."
  [:map
   [:id :any]
   [:cwd [:maybe :string]]
   [:presets :any]
   [:project-id [:maybe :string]]
   [:spawn-mode [:maybe :keyword]]
   [:model [:maybe :string]]
   [:provider {:optional true} :any]
   [:kg-compress? {:optional true} :boolean]
   [:verbose? {:optional true} :boolean]
   [:sandbox {:optional true} :any]
   [:effort {:optional true} [:maybe :keyword]]])

(defn ling-ctx
  "Build a context map from a Ling record for strategy calls.
   :turn-budget is the lease spec hive-agent's build-spawn-config reads;
   :time-budget-ms is the run's wall-clock budget, read the same way."
  [ling]
  (cond-> {:id (:id ling)
           :cwd (:cwd ling)
           :presets (:presets ling)
           :project-id (:project-id ling)
           :spawn-mode (:spawn-mode ling)
           :model (:model ling)}
    (:provider ling) (assoc :provider (:provider ling))
    (:substrate ling) (assoc :substrate (:substrate ling))
    (:requested-model ling) (assoc :requested-model (:requested-model ling))
    (seq (:available-models ling)) (assoc :available-models (vec (:available-models ling)))
    (some? (:kg-compress? ling)) (assoc :kg-compress? (:kg-compress? ling))
    (some? (:verbose? ling)) (assoc :verbose? (:verbose? ling))
    (:llm-retries ling) (assoc :llm-retries (:llm-retries ling))
    (:resume ling) (assoc :resume (:resume ling))
    (:chat-run-id ling) (assoc :chat-run-id (:chat-run-id ling))
    (:token-budget ling) (assoc :token-budget (:token-budget ling))
    (:turn-budget ling) (assoc :turn-budget (:turn-budget ling))
    (:time-budget-ms ling) (assoc :time-budget-ms (:time-budget-ms ling))
    (:effort ling) (assoc :effort (:effort ling))
    (:sliding-window-size ling) (assoc :sliding-window-size (:sliding-window-size ling))
    (:agents ling) (assoc :agents (:agents ling))
    (some? (:sandbox ling)) (assoc :sandbox (:sandbox ling))))

(m/=> ling-ctx [:=> [:cat [:maybe :map]] LingCtx])

(defn with-critical-op
  "Execute body while holding a critical operation guard."
  [ling-id op-type body-fn]
  (ds-lings/with-critical-op ling-id op-type
    (body-fn)))

;; The answer is whatever body-fn answers: a pass-through, so :any.
(m/=> with-critical-op [:=> [:cat :string :keyword ifn?] :any])
