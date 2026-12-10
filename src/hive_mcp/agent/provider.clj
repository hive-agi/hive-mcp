(ns hive-mcp.agent.provider
  "Provider PIPELINE stratum: collect, then promote, and nothing else.

   This is the single seam every caller asks \"which providers exist, which can
   I call, and which one answers this request\". It performs no I/O of its own:
   it calls collectors (`hive-mcp.agent.provider.collect`) and hands what they
   return to pure decisions (`hive-mcp.agent.provider.policy`).

   Adding, removing or reordering a provider is therefore a CONFIG edit:
     hive config set llm-providers.acme.api-url https://acme.test/v1/chat/completions
     hive config set llm-providers.venice false        ;; take one out
     hive config set llm-provider-priority [:acme :ollama-compat]

   The boundary that speaks HTTP lives in `hive-mcp.agent.openrouter`, which
   consumes this namespace and re-exports its surface for back-compat."
  (:require [hive-mcp.agent.provider.collect :as collect]
            [hive-mcp.agent.provider.model :as model]
            [hive-mcp.agent.provider.policy :as policy]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn effective-registry
  "The seed registry overlaid with the host config's :llm-providers.
   Config extends it, overrides entry fields, and removes an entry whose value
   is `false` or `nil`."
  []
  (policy/overlay model/seed-registry (collect/config-providers)))

(defn effective-priority
  "The order auto-discovery actually walks: see `policy/discovery-order`."
  []
  (policy/discovery-order (effective-registry)
                          model/seed-priority
                          (collect/config-priority)))

(defn available-providers
  "Providers that can be called right now: in the effective order, with either
   no secret required or a configured one."
  []
  (let [registry (effective-registry)
        order    (effective-priority)]
    (policy/available registry order
                      (collect/present-secret-keys
                       (policy/secret-keys-of registry order)))))

(defn best-available-provider
  "The highest-priority callable provider, or nil."
  []
  (first (available-providers)))

(defn validate-provider
  "nil when the provider exists in the effective registry, else an error map."
  [provider]
  (policy/validate-provider (effective-registry) provider))

(defn validate-model
  "nil when the model is allowed for the provider, else an error map."
  [provider model]
  (policy/validate-model (effective-registry) provider model))

(defn model-refusal
  "nil when the provider may carry the model, else the error map of
   `policy/model-refusal`: over the effective registry, or over ENTRY when
   the caller built the endpoint itself (explicit :api-url, custom provider)."
  ([provider model]
   (policy/model-refusal (effective-registry) provider model))
  ([provider model entry]
   (policy/model-refusal {provider entry} provider model)))

(defn resolve-provider-model
  "Resolve {:provider :model} for an agent spawn or wave.

   Explicit :provider, then a '<provider>:<model>' prefix, then Claude
   model-name auto-detection, then this agent-type's config default, then the
   best available provider. The fallback is only collected when the earlier
   steps left the provider open, so a routed spawn costs no secret lookups.
   The model comes from the request, `:agent-defaults <agent-type>`, or the
   provider's configured `:default-model`; hive-mcp supplies none itself.

   Throws when no provider or no model resolves (ex-data names the config keys
   to set), on an unknown provider, on a model the provider cannot serve
   (`policy/routing-refusal`), and on a model the provider's :deny-models
   refuses, on a bare model name that resolves to no provider and no alias
   (`policy/unknown-model-refusal`: the error names the provider tried and its
   valid names). A model outside :available-models only warns, since a
   provider that declares no :available-models accepts anything, unless the
   entry declares the list exhaustive (`:available-models-exhaustive? true`)."
  [{:keys [provider model agent-type]}]
  (let [registry (effective-registry)
        request  {:provider      provider
                  :model         model
                  :type-defaults (collect/agent-type-defaults agent-type)}
        resolved (let [r (policy/resolve-routing registry request)]
                   (if (:provider r)
                     r
                     (policy/resolve-routing
                      registry
                      (assoc request :fallback-provider (best-available-provider)))))
        {:keys [provider model]} resolved]
    (when-let [err (and provider (policy/validate-provider registry provider))]
      (throw (ex-info (str "Unknown provider: " (name provider)) err)))
    (when-let [err (policy/unresolved-routing agent-type resolved)]
      (throw (ex-info (str "No " (if provider "model" "provider") " configured for agent type "
                           (if agent-type (name agent-type) "<none>") ": " (:fix err))
                      err)))
    (when-let [err (policy/routing-refusal registry provider model)]
      (throw (ex-info (str "Model " model " cannot run on provider " (name provider)
                           ": " (:fix err))
                      err)))
    (when-let [err (policy/model-refusal registry provider model)]
      (throw (ex-info (str "Model " model " is denied on provider " (name provider)
                           ": " (:fix err))
                      err)))
    (when-let [err (policy/unknown-model-refusal registry request resolved)]
      (throw (ex-info (str "Unknown model " (:model err) ": no provider and no alias resolves it; "
                           (name (:provider err)) " serves "
                           (str/join ", " (:available err))
                           (when-let [more (:available-more err)] (str " (+" more " more)"))
                           ". " (:fix err))
                      err)))
    (when-let [err (policy/validate-model registry provider model)]
      (if (policy/exhaustive-models? registry provider)
        (throw (ex-info (str "Model " model " is not served by provider " (name provider)
                             ", whose available-models list is exhaustive: " (:fix err))
                        err))
        (log/warn "Model not in available-models list" err)))
    resolved))

(defn served-models
  "The :available-models `provider` declares in the effective registry, as a
   vector, or nil when it declares none."
  [provider]
  (some-> (seq (:available-models (get (effective-registry) provider))) vec))

(defn missing-secret
  "nil when `provider` needs no secret or has its secret configured, else the
   error map of `policy/missing-secret`."
  [provider]
  (let [registry   (effective-registry)
        secret-key (:secret-key (get registry provider))]
    (policy/missing-secret registry provider
                           (collect/present-secret-keys (remove nil? [secret-key])))))

(defn credential-probe
  "What a credential probe of `provider` needs: {:probe <entry :auth-probe>
   :secret <configured secret>}, or nil when the entry declares no probe map.

   A keyed entry answers nil while its secret is absent (nothing to probe
   with). An entry with no :secret-key — a subscription whose credential lives
   outside the secret store, e.g. :gemini's login file — answers with
   :secret nil, which its probe kind reads as \"look the credential up
   yourself\"."
  [provider]
  (let [{:keys [auth-probe secret-key]} (get (effective-registry) provider)]
    (when (map? auth-probe)
      (if secret-key
        (when-let [secret (collect/secret-value secret-key)]
          {:probe auth-probe :secret secret})
        {:probe auth-probe :secret nil}))))

(defn credential-refusal
  "nil when a probe answer shows a usable credential, else the error map of
   `policy/credential-refusal`."
  [provider probe-answer]
  (policy/credential-refusal provider probe-answer))

(defn provider-diagnostic
  "What auto-discovery checked, for a \"no provider configured\" error."
  []
  (let [registry (effective-registry)]
    (mapv (fn [p] {:provider p :secret-key (:secret-key (get registry p))})
          (effective-priority))))

(m/=> effective-registry [:=> [:cat] [:map-of :keyword [:map-of :any :any]]])

(m/=> effective-priority [:=> [:cat] [:sequential :keyword]])

(m/=> available-providers [:=> [:cat] [:sequential :keyword]])

(m/=> best-available-provider [:=> [:cat] [:maybe :keyword]])

(m/=> validate-provider [:=> [:cat :any] [:maybe [:map [:error :keyword]]]])

(m/=> validate-model [:=> [:cat :any :any] [:maybe [:map-of :any :any]]])

(m/=> model-refusal
      [:function
       [:=> [:cat :any :any] [:maybe [:map-of :any :any]]]
       [:=> [:cat :any :any [:maybe [:map-of :any :any]]] [:maybe [:map-of :any :any]]]])

(m/=> resolve-provider-model
      [:=> [:cat [:maybe [:map-of :any :any]]]
       [:map [:provider {:optional true} :any] [:model {:optional true} :any]]])

(m/=> served-models [:=> [:cat :any] [:maybe [:vector :string]]])

(m/=> missing-secret [:=> [:cat :any] [:maybe [:map-of :any :any]]])

(m/=> credential-probe
      [:=> [:cat :any] [:maybe [:map [:probe [:map-of :any :any]] [:secret [:maybe :any]]]]])

(m/=> credential-refusal [:=> [:cat :any :any] [:maybe [:map-of :any :any]]])

(m/=> provider-diagnostic
      [:=> [:cat] [:vector [:map [:provider :keyword] [:secret-key :any]]]])
