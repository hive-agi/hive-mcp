(ns hive-mcp.agent.ling.headless-registry
  "Registry mapping headless-mode keywords to IHeadlessBackend instances.

   Addons register during initialize! lifecycle. Two arities:

     ;; Backward-compat: bare registration, no preference metadata.
     (register-headless! :claude-sdk my-sdk-backend)

     ;; Preferred: declarative metadata so `best-headless-for-provider` can
     ;; rank candidates without hive-mcp ever case-matching on backend names.
     (register-headless! :claude-sdk my-sdk-backend
                         {:provides #{:claude} :priority 30})

   Core resolves at spawn time:
     (resolve-headless-strategy :claude-sdk)
     ;; => HeadlessAddonStrategy wrapping the backend (implements ILingStrategy)

   Thread-safety: atom + swap! (all operations atomic).
   Idempotent: Re-registering the same key replaces silently. Backend selection
   is explicit; classpath discovery of an addon must not make that addon
   override the normal agentic backend by priority alone — operators
   configure preference via `~/.config/hive-mcp/config.edn`
   `[:headless :default-backend]` (see hive-mcp.config.headless-defaults).

   See also:
   - hive-mcp.agent.ling.terminal-registry        -- Analogous pattern for terminals
   - hive-mcp.addons.headless                      -- IHeadlessBackend protocol
   - hive-mcp.agent.ling.headless-addon-strategy   -- Bridge adapter"
  (:require [hive-spi.addon.headless :as headless]
            [hive-mcp.agent.ling.headless-addon-strategy :as headless-strat]
            [taoensso.timbre :as log]
            [hive-mcp.config.headless-defaults :as headless-defaults]
            [malli.core :as m]
            [hive-mcp.agent.ling.strategy :as strategy]
            [hive-mcp.protocols.registry :as reg-core]
            [hive-mcp.resilience.swallow :as swallow]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Registry State
;; =============================================================================

;; Maps keyword headless-id -> IHeadlessBackend instance.
(defonce ^:private registry (atom {}))

;; Maps keyword headless-id -> metadata map {:provides #{providers} :priority N}.
;; Populated by addons via register-headless! 3-arg form. Drives provider-based
;; preference in best-headless-for-provider without hive-mcp ever case-matching
;; on concrete backend keywords.
(defonce ^:private metadata (atom {}))

(def ^:const default-priority
  "Priority assigned to backends registered without explicit :priority.
   Lower than any deliberate priority, so unannotated backends rank last."
  0)

;; =============================================================================
;; Public API
;; =============================================================================

(def RegistrationOpts
  "`register-headless!` metadata: providers served, priority, extra capabilities."
  [:maybe
   [:map
    [:provides {:optional true} [:maybe [:or [:set :keyword] [:sequential :keyword]]]]
    [:priority {:optional true} [:maybe :int]]
    [:capabilities {:optional true} [:maybe [:or [:set :keyword] [:sequential :keyword]]]]]])

(def BackendMetadata
  "What the registry records per backend."
  [:map
   [:priority :int]
   [:capabilities [:set :keyword]]
   [:provides {:optional true} [:set :keyword]]])

(def Registration
  "The answer of `register-headless!`."
  [:map
   [:registered? :boolean]
   [:headless-id :keyword]
   [:errors {:optional true} [:vector :string]]])

(defn register-headless!
  "Register a headless backend under a keyword identifier.
   Validates that backend satisfies IHeadlessBackend protocol.
   Idempotent: re-registration replaces the previous backend (last-write-wins).

   Optional 3-arg form accepts metadata:
     :provides     — set of provider keywords this backend serves (e.g. #{:claude})
     :priority     — integer; higher wins in best-headless-for-provider tie-breaks
     :capabilities — extra capability keywords (e.g. #{:chat-points}), unioned
                     with the backend's own `headless/capabilities`

   Returns {:registered? true  :headless-id id} on success,
           {:registered? false :headless-id id :errors [...]} on failure."
  ([headless-id backend] (register-headless! headless-id backend nil))
  ([headless-id backend opts]
   {:pre [(keyword? headless-id)]}
   (if-not (satisfies? headless/IHeadlessBackend backend)
     (do (log/warn "Cannot register headless: does not satisfy IHeadlessBackend" {:headless-id headless-id})
         {:registered? false :headless-id headless-id :errors ["Object does not satisfy IHeadlessBackend protocol"]})
     (let [{:keys [provides priority capabilities]} opts
           declared (set (headless/capabilities backend))
           meta-entry (cond-> {:priority (or priority default-priority)
                               :capabilities (into declared capabilities)}
                        (seq provides) (assoc :provides (set provides)))]
       (swap! registry assoc headless-id backend)
       (swap! metadata assoc headless-id meta-entry)
       (log/info "Headless backend registered" {:headless-id headless-id
                                                 :capabilities (:capabilities meta-entry)
                                                 :provides (:provides meta-entry)
                                                 :priority (:priority meta-entry)})
       {:registered? true :headless-id headless-id}))))

;; The backend is checked inside and refused with :errors, so any value is accepted.
(m/=> register-headless!
      [:function
       [:=> [:cat :keyword :any] Registration]
       [:=> [:cat :keyword :any RegistrationOpts] Registration]])

(defn resolve-headless-strategy
  "Look up headless-id in registry and wrap as ILingStrategy.
   Returns a HeadlessAddonStrategy instance, or nil if not found."
  [headless-id]
  (when-let [backend (get @registry headless-id)]
    (headless-strat/->headless-addon-strategy backend)))

(m/=> resolve-headless-strategy [:=> [:cat :any] [:maybe strategy/LingStrategy]])

(defn registered-headless
  "Return the set of registered headless-id keywords."
  []
  (set (keys @registry)))

(m/=> registered-headless [:=> [:cat] [:set :keyword]])

(defn get-headless-backend
  "Get the raw IHeadlessBackend instance for a headless-id, or nil."
  [headless-id]
  (get @registry headless-id))

(m/=> get-headless-backend [:=> [:cat :any] [:maybe headless-strat/HeadlessBackend]])

(defn headless-capabilities
  "Get declared capabilities for a registered headless backend: the
   protocol set unioned with registration :capabilities.
   Returns the capability set, or nil if headless-id not registered."
  [headless-id]
  (when (get @registry headless-id)
    (get-in @metadata [headless-id :capabilities])))

(m/=> headless-capabilities [:=> [:cat :any] [:maybe [:set :keyword]]])

(defn headless-metadata
  "Get the registered metadata map for a headless-id, or nil.
   Shape: {:provides #{providers} :priority N}."
  [headless-id]
  (reg-core/atom-get metadata headless-id))

(m/=> headless-metadata [:=> [:cat :any] [:maybe BackendMetadata]])

(defn deregister-headless!
  "Remove a headless backend from the registry (for addon shutdown).
   Safe to call with unregistered headless-id (no-op).
   Returns {:deregistered? bool :headless-id id}."
  [headless-id]
  (let [had-entry? (contains? @registry headless-id)]
    (swap! registry dissoc headless-id)
    (swap! metadata dissoc headless-id)
    (when had-entry?
      (log/info "Headless backend deregistered" {:headless-id headless-id}))
    {:deregistered? had-entry?
     :headless-id headless-id}))

(m/=> deregister-headless! [:=> [:cat :any] [:map [:deregistered? :boolean] [:headless-id :any]]])

(defn best-headless-for-provider
  "Return the best headless-id for a provider keyword (:claude, :openai, etc.),
   or for any provider when called with nil.

   Pure metadata-driven selection — hive-mcp source contains no literal
   reference to any concrete backend keyword. Selection rules:

   - With non-nil provider-kw: candidates are filtered by `:provides` set
     declared at registration, then ranked by `:priority` (higher first).
   - With nil provider-kw: ALL registered backends are candidates, ranked
     by `:priority` only. Use this when the caller is provider-agnostic
     (e.g. an LLM-router-fronted backend that handles any provider).

   Ties broken by registration insertion order.

   Returns nil if no candidate exists. With non-nil provider-kw, falls
   back to namespace-match (provider-kw == (namespace headless-id))
   when no metadata-driven candidate exists, preserving the prior
   behavior for ad-hoc provider-namespaced ids."
  [provider-kw]
  (let [meta-snap @metadata
        candidates (->> meta-snap
                        (filter (fn [[_id m]]
                                  (or (nil? provider-kw)
                                      (and (:provides m)
                                           (contains? (:provides m) provider-kw)))))
                        (sort-by (fn [[_id m]] (- (or (:priority m) 0)))))]
    (if-let [picked (ffirst candidates)]
      picked
      ;; No metadata candidate — namespace-match fallback only when a
      ;; provider was actually requested.
      (when provider-kw
        (first (filter #(= (some-> provider-kw name)
                           (namespace %))
                       (registered-headless)))))))

(m/=> best-headless-for-provider [:=> [:cat [:maybe :keyword]] [:maybe :keyword]])

(defn resolve-default-backend
  "Resolve the configured default headless-backend keyword.

   Order of precedence:
     1. HeadlessDefaultsConfig :default-backend if a concrete keyword is
        configured AND that backend is currently registered in this
        process. The keyword is opaque to hive-mcp — it is operator data
        from `~/.config/hive-mcp/config.edn` (or the
        HIVE_HEADLESS_DEFAULT_BACKEND env var).
     2. Fallback to `best-headless-for-provider` when the configured
        value is the :auto sentinel, an unregistered keyword, or
        unresolvable.

   `provider-kw` may be nil when the caller is provider-agnostic (the
   resolved backend's LLM router handles all providers). With nil,
   best-headless-for-provider selects by priority alone.

   This keeps hive-mcp DIP-clean: no concrete backend identifier is
   referenced in source. Addons contribute their backends via classpath
   META-INF discovery and `register-headless!`; the operator picks
   among them in config.edn."
  [provider-kw]
  (let [configured (swallow/attempt (headless-defaults/default-backend))]
    (cond
      ;; :auto sentinel — registry-driven preference.
      (or (nil? configured) (headless-defaults/auto? configured))
      (best-headless-for-provider provider-kw)

      ;; Concrete keyword AND registered — operator's explicit choice.
      (contains? (registered-headless) configured)
      configured

      ;; Configured but not registered (addon not loaded?) — fall back.
      :else
      (do (log/warn "Configured headless backend not registered — falling back"
                    {:configured configured
                     :registered (registered-headless)
                     :provider   provider-kw})
          (best-headless-for-provider provider-kw)))))

(m/=> resolve-default-backend [:=> [:cat [:maybe :keyword]] [:maybe :keyword]])

(defn serves-provider?
  "True when headless backend ID declares PROVIDER-KW in its :provides, or
   declares no :provides at all (an unannotated backend is not judged), or
   PROVIDER-KW is nil."
  [id provider-kw]
  (let [provides (:provides (headless-metadata id))]
    (or (nil? provider-kw) (empty? provides) (contains? provides provider-kw))))

(m/=> serves-provider? [:=> [:cat :any [:maybe :keyword]] :boolean])

(defn provider-refusal
  "Pure over the registry: a refusal map when headless backend ID declares
   providers and PROVIDER-KW is not one of them, else nil. The cause names the
   backend, the provider and what the backend does serve."
  [id provider-kw]
  (when-not (serves-provider? id provider-kw)
    (let [provides (vec (sort (:provides (headless-metadata id))))
          alt      (best-headless-for-provider provider-kw)]
      {:error    :spawn/provider-not-served
       :backend  id
       :provider provider-kw
       :serves   provides
       :message  (str "backend " (name id) " does not serve provider " (name provider-kw)
                      " (it declares " (pr-str provides) ")"
                      (if (and alt (not= alt id))
                        (str "; backend " (name alt) " declares it: retry with spawn_mode=\""
                             (name alt) "\" or spawn_mode=\"headless\"")
                        "; no registered backend declares it: pick another model"))})))

(m/=> provider-refusal [:=> [:cat :any [:maybe :keyword]] [:maybe :map]])

(defn backend-for-provider
  "The concrete backend an ABSTRACT :headless spawn runs on when its route
   names PROVIDER-KW, and the rule that chose it:
   {:backend kw-or-nil :rule string}. The configured/priority default wins
   when it serves the provider; otherwise the highest-priority backend that
   declares it; with none, :backend nil and the rule says why. Never answers a
   backend that declares other providers only."
  [provider-kw]
  (let [configured (swallow/attempt (headless-defaults/default-backend))
        default    (resolve-default-backend nil)
        why-default (if (and (keyword? configured) (not (headless-defaults/auto? configured))
                             (= configured default))
                      "config.edn [:headless :default-backend]"
                      "highest :priority registered headless backend ([:headless :default-backend] :auto)")]
    (cond
      (nil? default)
      {:backend :headless
       :rule "no headless backend is registered; the abstract mode is left to the strategy layer"}

      (serves-provider? default provider-kw)
      {:backend default :rule why-default}

      :else
      (if-let [alt (best-headless-for-provider provider-kw)]
        {:backend alt
         :rule (str "default " (name default) " (" why-default ") does not declare provider "
                    (name provider-kw) "; " (name alt) " is the highest :priority backend that does")}
        {:backend nil
         :rule (str "no registered headless backend declares provider " (name provider-kw))}))))

(m/=> backend-for-provider
      [:=> [:cat [:maybe :keyword]] [:map [:backend [:maybe :keyword]] [:rule :string]]])

(defn backend-gap
  "Pure. {:configured k :registered #{...}} when CONFIGURED is a concrete
   backend keyword absent from REGISTERED; nil for nil, the :auto sentinel,
   a non-keyword, or a registered backend."
  [configured registered]
  (let [registered (set registered)]
    (when (and (keyword? configured)
               (not (headless-defaults/auto? configured))
               (not (contains? registered configured)))
      {:configured configured :registered registered})))

(m/=> backend-gap
      [:=> [:cat :any [:maybe [:or [:set :keyword] [:sequential :keyword]]]]
       [:maybe [:map [:configured :keyword] [:registered [:set :keyword]]]]])

(defn missing-configured-backend
  "`backend-gap` of the configured default backend against this process's
   registry. An unreadable config reads as :auto."
  []
  (backend-gap (swallow/attempt (headless-defaults/default-backend))
               (registered-headless)))

(m/=> missing-configured-backend
      [:=> [:cat] [:maybe [:map [:configured :keyword] [:registered [:set :keyword]]]]])

(defn ensure-configured-backend!
  "Nil when a :headless spawn may resolve its backend. Throws ex-info
   {:reason :spawn/backend-unavailable :configured :registered} when the
   configured default backend is a concrete keyword that is not registered."
  []
  (when-let [{:keys [configured registered]} (missing-configured-backend)]
    (throw (ex-info (str "Configured headless backend " configured
                         " is not registered (registered: " (pr-str (vec (sort registered)))
                         "). The addon that contributes it is not mounted. Remount it"
                         " (hot reload / hot activate), or set [:headless :default-backend]"
                         " to :auto in config.edn to accept any registered backend.")
                    {:reason :spawn/backend-unavailable
                     :configured configured
                     :registered registered}))))

(m/=> ensure-configured-backend! [:=> [:cat] :nil])

(defn clear-registry!
  "Reset the headless registry. Intended for testing only."
  []
  (reset! registry {})
  (reset! metadata {})
  nil)

(m/=> clear-registry! [:=> [:cat] :nil])
