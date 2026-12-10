(ns hive-mcp.agent.provider.policy
  "Provider PROMOTE stratum: pure data to data.

   Everything that decides WHICH provider, in WHAT order, and WITH WHAT model
   lives here, taking the world it needs as arguments (registry, configured
   overlay, present secret keys). No config read, no HTTP, no clock.

   May require `hive-mcp.agent.provider.model` and clojure.string, nothing
   else. `hive-mcp.agent.provider.strata-test` gates that."
  (:require [clojure.string :as str]
            [hive-mcp.agent.provider.model :as model]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; ---------------------------------------------------------------------------
;;; Registry overlay
;;; ---------------------------------------------------------------------------

;; Contracts are written `malli.core/=>`, fully qualified, because this stratum
;; may require only the domain layer and clojure.string
;; (`hive-mcp.agent.provider.strata-test`). malli is loaded by the domain layer
;; it requires, and the value schemas live there too.

(defn overlay
  "Overlay a config `:llm-providers` map onto `seed`, returning the effective
   registry.

   Per config value:
     map            merges into the seeded entry, field by field (config wins)
     false or nil   REMOVES the provider, the disable lever
     anything else  is ignored, leaving the seeded entry untouched

   A non-map `config-providers` (absent config) leaves the seed alone."
  [seed config-providers]
  (if (map? config-providers)
    (reduce-kv (fn [acc k v]
                 (cond
                   (not (keyword? k))       acc
                   (map? v)                 (update acc k merge v)
                   (or (nil? v) (false? v)) (dissoc acc k)
                   :else                    acc))
               seed
               config-providers)
    seed))

(malli.core/=> overlay [:=> [:cat model/Registry :any] model/Registry])

;;; ---------------------------------------------------------------------------
;;; Discovery order
;;; ---------------------------------------------------------------------------

(defn discovery-order
  "The order auto-discovery walks, over `registry`.

   `configured` (config :llm-provider-priority) REPLACES the order outright when
   it is a sequence: nothing is appended to an explicit list. Otherwise the
   order is `seed-order` first, then every provider known only to config,
   sorted by name so the answer is deterministic.

   Dispatch-routed entries are excluded either way: auto-discovery may only
   hand out OpenAI-compat providers, and `openai-compat-backend` refuses a
   dispatch-routed one. Unknown keys are dropped."
  [registry seed-order configured]
  (let [compat?   (fn [k] (model/openai-compat? (get registry k)))
        explicit? (sequential? configured)
        order     (if explicit? (mapv keyword configured) (vec seed-order))
        seeded    (filterv compat? order)]
    (if explicit?
      seeded
      (into seeded
            (->> (keys registry)
                 (remove (set order))
                 (filter compat?)
                 (sort-by name))))))

;; `configured` replaces the order only when it is sequential, so any value is
;; accepted there.
(malli.core/=> discovery-order
               [:=> [:cat model/Registry [:maybe [:sequential :keyword]] :any] [:vector :keyword]])

(defn available
  "Providers in `order` that can actually be called: an entry whose :secret-key
   is nil needs no auth, otherwise its key must be in `present-secret-keys`."
  [registry order present-secret-keys]
  (let [present? (set present-secret-keys)]
    (filterv (fn [p]
               (let [{:keys [secret-key]} (get registry p)]
                 (or (nil? secret-key) (contains? present? secret-key))))
             order)))

(malli.core/=> available
               [:=> [:cat model/Registry [:maybe [:sequential :keyword]] model/SecretKeys]
                [:vector :keyword]])

(defn secret-keys-of
  "The secret keys `order` would consult, in order, ready for a collector to
   resolve. nil entries (no auth needed) are dropped."
  [registry order]
  (into [] (comp (map #(:secret-key (get registry %))) (remove nil?)) order))

(malli.core/=> secret-keys-of
               [:=> [:cat model/Registry [:maybe [:sequential :keyword]]] [:vector :keyword]])

;;; ---------------------------------------------------------------------------
;;; Validation
;;; ---------------------------------------------------------------------------

(defn validate-provider
  "Validate a provider keyword against `registry`. nil on success, error map on
   failure."
  [registry provider]
  (when-not (contains? registry provider)
    {:error     :unknown-provider
     :requested provider
     :available (vec (keys registry))
     :fix       "Use one of the available providers, or add via: hive config set llm-providers.<name>.api-url <url>"}))

(malli.core/=> validate-provider
               [:=> [:cat model/Registry :any] [:maybe model/UnknownProvider]])

(defn validate-model
  "Validate a model against a provider's :available-models, when it declares
   any. nil on success, error map on failure."
  [registry provider model]
  (let [available (:available-models (get registry provider))]
    (when (and (seq available) (not (some #{model} available)))
      {:error     :unknown-model-for-provider
       :provider  provider
       :model     model
       :available (vec available)
       :fix       (str "Use one of the available models for " (name provider)
                       ", or add via: hive config set llm-providers." (name provider)
                       ".available-models [...]")})))

(malli.core/=> validate-model
               [:=> [:cat model/Registry [:maybe :keyword] :any] [:maybe model/UnknownModel]])

(defn exhaustive-models?
  "True when `provider`'s entry declares its :available-models EXHAUSTIVE
   (`:available-models-exhaustive? true`): a model outside that list is then
   refused instead of warned about."
  [registry provider]
  (true? (:available-models-exhaustive? (get registry provider))))

(malli.core/=> exhaustive-models? [:=> [:cat model/Registry [:maybe :keyword]] :boolean])

(def max-listed-models
  "How many valid names a refusal lists before it counts the rest: the same
   cap the agent runtime uses when it names a model a provider rejected."
  12)

(declare parse-model-prefix subscription-route)

(defn- known-model-name?
  "True when some entry of `registry` names `model`: in its :available-models,
   as its :default-model, or as a :model-aliases key or value."
  [registry model]
  (boolean
   (some (fn [{:keys [available-models default-model model-aliases]}]
           (or (some #{model} available-models)
               (= model default-model)
               (contains? model-aliases model)
               (some #{model} (vals model-aliases))))
         (vals registry))))

(defn unknown-model-refusal
  "nil unless REQUEST names a model that resolves to no provider and no
   alias, else an error map naming the provider tried and its valid names.

   The model resolves to a provider when the request names the provider
   (:provider, or a '<provider>:<model>' prefix) or a `subscription-routes`
   entry claims it. It is an alias, or a known name, when some entry of
   `registry` lists it (:available-models, :default-model, :model-aliases) or
   it is this agent-type's configured default model. Otherwise RESOLVED's
   provider was picked by a default, the name is unknown to it, and the ling
   would fail on its first model call. Only a provider that declares
   :available-models can refuse: one that declares none accepts any name.

   :available holds at most `max-listed-models` names; :available-more counts
   the rest."
  [registry {:keys [provider model type-defaults]} resolved]
  (let [[prefix-prov _] (parse-model-prefix registry model)
        tried           (:provider resolved)
        names           (vec (distinct (map str (:available-models (get registry tried)))))]
    (when (and (string? model)
               (not (str/blank? model))
               (nil? provider)
               (nil? prefix-prov)
               (nil? (subscription-route registry model))
               (not= model (:model type-defaults))
               (seq names)
               (not (known-model-name? registry model)))
      (let [more (- (count names) max-listed-models)]
        (cond-> {:error     :unknown-model
                 :model     model
                 :provider  tried
                 :available (vec (take max-listed-models names))
                 :fix       (str "Name one of the models " (name tried) " serves, or name the "
                                 "provider that serves " model ": the provider param, or a "
                                 "'<provider>:<model>' prefix")}
          (pos? more) (assoc :available-more more))))))

(malli.core/=> unknown-model-refusal
               [:=> [:cat model/Registry model/RoutingRequest model/Routing]
                [:maybe model/UnknownModelName]])

(defn model-refusal
  "nil when `provider`'s entry in `registry` permits `model`, else an error map
   naming the first refusing pattern the model matched. Patterns are regex
   source strings, matched case-insensitively anywhere in the model id: the
   entry's own :deny-models when it names that field,
   `model/subscription-only-models` otherwise. Only a keyed OpenAI-compat
   entry refuses; a dispatch-routed or keyless one refuses nothing. Unlike
   `validate-model` this is a REFUSAL, never a warning."
  [registry provider model]
  (let [entry (get registry provider)]
    (when (and (string? model)
               (model/openai-compat? entry)
               (some? (:secret-key entry)))
      (when-let [pattern (some #(when (re-find (re-pattern (str "(?i)" %)) model) %)
                               (get entry :deny-models model/subscription-only-models))]
        {:error    :model-denied-for-provider
         :provider provider
         :model    model
         :pattern  pattern
         :fix      (str "Route " model " through its own subscription (a bare "
                        "claude-* model goes to :anthropic OAuth; ChatGPT, Kimi and "
                        "Gemini run on their subscription runtimes), or name "
                        "llm-providers." (name provider) ".deny-models [...]")}))))

(malli.core/=> model-refusal
               [:=> [:cat model/Registry [:maybe :keyword] :any] [:maybe model/ModelDenied]])

(defn unresolved-routing
  "nil when `resolved` names both a provider and a model, else an error map
   naming the config keys that would supply the missing value.

   hive-mcp ships no model or provider choice, so an absent value is an
   error to fix in config, never a fallback."
  [agent-type {:keys [provider model]}]
  (when-not (and provider model)
    (let [type-key (if agent-type (name agent-type) "<agent-type>")
          cfg-keys (cond-> [(str "agent-defaults." type-key)]
                     provider (conj (str "llm-providers." (name provider) ".default-model")))]
      {:error       (if provider :model-not-configured :provider-not-configured)
       :agent-type  agent-type
       :provider    provider
       :config-keys cfg-keys
       :fix         (str "Pass provider and model explicitly, or set one of "
                         (str/join ", " cfg-keys)
                         ", e.g. hive config set agent-defaults." type-key
                         " '{:provider :venice :model \"<model-id>\"}'")})))

(malli.core/=> unresolved-routing
               [:=> [:cat [:maybe [:or :keyword :string]]
                     [:maybe [:map [:provider {:optional true} [:maybe :keyword]]
                              [:model {:optional true} [:maybe :string]]]]]
                [:maybe model/UnresolvedRouting]])

;;; ---------------------------------------------------------------------------
;;; Model-name policy
;;; ---------------------------------------------------------------------------

(defn parse-model-prefix
  "Parse an optional '<provider>:<model>' prefix, against `registry`.
   Returns [provider-kw-or-nil clean-model]. Only a prefix naming a provider
   the registry knows is recognized."
  [registry model]
  (if-let [idx (and (string? model) (str/index-of model ":"))]
    (let [prefix  (subs model 0 idx)
          tail    (subs model (inc idx))
          prov-kw (keyword prefix)]
      (if (contains? registry prov-kw)
        [prov-kw tail]
        [nil model]))
    [nil model]))

(malli.core/=> parse-model-prefix
               [:=> [:cat model/Registry [:maybe :string]]
                [:tuple [:maybe :keyword] [:maybe :string]]])

(defn claude-model-name?
  "True if the model string identifies a native Anthropic Claude model.
   Routes directly through Anthropic OAuth/API (bypassing OpenRouter relay).
   Strips `anthropic/` prefix so `anthropic/claude-sonnet-4-6` and
   `claude-sonnet-4-6` both match."
  [model]
  (when (string? model)
    (let [clean (if (str/starts-with? model "anthropic/")
                  (subs model (count "anthropic/"))
                  model)]
      (boolean (re-find #"^claude-" clean)))))

;; nil, not false, for a non-string model.
(malli.core/=> claude-model-name? [:=> [:cat :any] [:maybe :boolean]])

(def subscription-routes
  "Where each subscription-only model family runs, first match wins.

   `:pattern` (case-insensitive regex) claims the family's model ids, which
   keep their name minus any `:strip` prefix. `:aliases` are bare names
   (case-insensitive) that mean the provider's :default-model. `:families`
   are bare size names resolved through the provider's :model-aliases."
  [{:provider :anthropic
    :pattern  "^(anthropic/)?claude-"
    :strip    "^anthropic/"
    :aliases  #{"claude" "anthropic"}
    :families #{"opus" "sonnet" "haiku" "fable"}}
   {:provider :chatgpt
    :pattern  "^(openai/)?(chatgpt|codex-|gpt-(?!oss)|o[1-9](-|$))"
    :strip    "^openai/"
    :aliases  #{"chatgpt" "gpt" "codex" "openai"}}
   {:provider :kimi
    :pattern  "^(moonshotai/)?kimi-"
    :aliases  #{"kimi" "moonshot"}}
   ;; Gemini, whichever hive-agent substrate serves it (the direct Code Assist
   ;; client or the Antigravity CLI): the subscription runtime picks the
   ;; substrate, so `google:` and `agy:` spellings land here too.
   {:provider :gemini
    :pattern  "^(google/|gemini/|google:|agy:)?gemini-"
    :strip    "^(google|gemini)/|^(google|agy):"
    :aliases  #{"gemini" "google"}}])

(defn- route-match
  "The {:provider :model} `route` assigns `model`, or nil when the route does
   not claim it. A bare `:aliases` name takes `registry`'s :default-model for
   that provider; a `:families` name takes that provider's :model-aliases entry
   for it, or stays as given; a model id keeps its name, minus the `:strip`
   prefix."
  [registry {:keys [provider pattern strip aliases families]} model]
  (let [m     (str/trim model)
        lower (str/lower-case m)]
    (cond
      (contains? aliases lower)
      {:provider provider
       :model    (:default-model (get registry provider))}

      (contains? families lower)
      {:provider provider
       :model    (get-in registry [provider :model-aliases lower] m)}

      (and pattern (re-find (re-pattern (str "(?i)" pattern)) m))
      {:provider provider
       :model    (cond-> m
                   strip (str/replace (re-pattern (str "(?i)" strip)) ""))})))

(defn subscription-route
  "The {:provider :model} a subscription-only `model` routes to, or nil.
   The first `subscription-routes` entry that claims `model` wins."
  [registry model]
  (when (string? model)
    (some #(route-match registry % model) subscription-routes)))

;; A bare alias takes the provider's :default-model, which may be unset.
(malli.core/=> subscription-route
               [:=> [:cat model/Registry :any]
                [:maybe [:map [:provider :keyword] [:model [:maybe :string]]]]])

;;; ---------------------------------------------------------------------------
;;; Spawn refusals: a pair no client can serve, a credential that cannot work
;;; ---------------------------------------------------------------------------

(defn routing-refusal
  "nil when `provider` can carry `model`, else an error map.

   Only a dispatch-routed provider that owns families in `subscription-routes`
   refuses: it serves its own families, their aliases and its :default-model,
   and nothing else. An OpenAI-compat provider refuses nothing here."
  [registry provider model]
  (let [entry  (get registry provider)
        routes (filterv #(= provider (:provider %)) subscription-routes)]
    (when (and (string? model)
               (model/dispatch-routed? entry)
               (seq routes)
               (not= model (:default-model entry))
               (not-any? #(route-match registry % model) routes))
      {:error    :model-unroutable-on-provider
       :provider provider
       :model    model
       :fix      (str (name provider) " serves only its own model family, so "
                      model " would fail at its first turn. Name the provider "
                      "that serves " model ": the provider param, or a "
                      "'<provider>:<model>' prefix")})))

(malli.core/=> routing-refusal
               [:=> [:cat model/Registry [:maybe :keyword] :any] [:maybe model/ModelUnroutable]])

(defn missing-secret
  "nil when `provider` needs no secret or `present-secret-keys` holds its
   :secret-key, else an error map. A dispatch-routed provider authenticates in
   its own client, so it is never refused here."
  [registry provider present-secret-keys]
  (let [{:keys [secret-key] :as entry} (get registry provider)]
    (when (and (model/openai-compat? entry)
               (some? secret-key)
               (not (contains? (set present-secret-keys) secret-key)))
      {:error      :provider-secret-missing
       :provider   provider
       :secret-key secret-key
       :fix        (str "Configure the secret " (name secret-key)
                        ", or name another provider for this spawn")})))

(malli.core/=> missing-secret
               [:=> [:cat model/Registry [:maybe :keyword] model/SecretKeys]
                [:maybe model/SecretMissing]])

(defn credential-refusal
  "nil when a credential probe of `provider` shows a usable credential, else an
   error map. `probe` is {:status int :remaining number-or-nil}: a 401 or 403
   refuses, a 2xx with a numeric `:remaining` at or below zero refuses, and any
   other answer is inconclusive and passes."
  [provider {:keys [status remaining]}]
  (cond
    (contains? #{401 403} status)
    {:error    :provider-credential-rejected
     :provider provider
     :status   status
     :fix      (str (name provider) " rejected its configured key (HTTP " status
                    "). Replace the key, or name another provider for this spawn")}

    (and (int? status) (<= 200 status 299) (number? remaining) (<= remaining 0))
    {:error     :provider-quota-exhausted
     :provider  provider
     :remaining remaining
     :fix       (str (name provider) " key has no credit left (limit_remaining "
                     remaining "). Raise its limit, or name another provider "
                     "for this spawn")}))

(malli.core/=> credential-refusal
               [:=> [:cat :keyword model/CredentialProbe] [:maybe model/CredentialRefused]])

(defn strip-anthropic-prefix
  "Strip the `anthropic/` prefix from a model name so native Anthropic API
   receives `claude-sonnet-4-6` rather than `anthropic/claude-sonnet-4-6`
   (the latter is OpenRouter's naming scheme, not Anthropic's)."
  [model]
  (if (and (string? model) (str/starts-with? model "anthropic/"))
    (subs model (count "anthropic/"))
    model))

(malli.core/=> strip-anthropic-prefix [:=> [:cat [:maybe :string]] [:maybe :string]])

;;; ---------------------------------------------------------------------------
;;; Routing
;;; ---------------------------------------------------------------------------

(defn resolve-routing
  "Decide {:provider :model} for a spawn, purely.

   Inputs are the world already collected: `registry`, the caller's request,
   this agent-type's `type-defaults` from config, and `fallback-provider` (the
   best available one, or nil).

   Resolution order (first match wins):
     0. explicit :provider                    caller forced routing
     1. '<provider>:<model>' prefix in :model  e.g. 'venice:qwen3-...'
     2. `subscription-route`                   Claude, ChatGPT, Kimi, Gemini to OAuth
     3. type-defaults :provider from config
     4. fallback-provider

   A subscription route also shapes the model (vendor prefix stripped, a bare
   alias resolved to its entry's :default-model) when routing was explicit to
   that same provider.

   Explicit routing (steps 0 and 1) to another provider wins over step 2, but
   routing is not permission: a keyed OpenAI-compat provider refuses the
   subscription-only families at `model-refusal`, so `venice:claude-...` or
   `:provider :openrouter` with a Claude model resolves here and is refused
   by the caller.

   Returns {:provider kw :model str}; validation belongs to the caller."
  [registry {:keys [provider model type-defaults fallback-provider]}]
  (let [explicit-prov             (some-> provider keyword)
        [prefix-prov clean-model] (parse-model-prefix registry model)
        candidate-model           (or clean-model (:model type-defaults))
        explicit                  (or explicit-prov prefix-prov)
        routed                    (subscription-route registry candidate-model)
        sub-route                 (when (or (nil? explicit)
                                            (= explicit (:provider routed)))
                                    routed)
        eff-provider              (or explicit
                                      (:provider sub-route)
                                      (some-> type-defaults :provider keyword)
                                      fallback-provider)]
    {:provider eff-provider
     :model    (if sub-route
                 (:model sub-route)
                 (or candidate-model
                     (:default-model (get registry eff-provider))))}))

(malli.core/=> resolve-routing [:=> [:cat model/Registry model/RoutingRequest] model/Routing])
