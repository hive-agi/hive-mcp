(ns hive-mcp.agent.openrouter
  "OpenAI-compatible LLM backend with multi-provider support.

   Supports any provider using the OpenAI /v1/chat/completions shape:
   OpenRouter, Venice AI, Groq, Together, Fireworks, OpenAI, local Ollama.
   Auto-discovers available providers by checking configured API keys."
  (:require [hive-mcp.agent.protocol :as proto]
            [hive-mcp.config.core :as global-config]
            [clj-http.client :as http]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-mcp.agent.provider :as provider]
            [hive-mcp.agent.provider.model :as model]
            [hive-mcp.agent.cache :as cache]
            [malli.core :as m]
            [hive-dsl.result :as r]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;;; ---------------------------------------------------------------------------
;;; Provider surface (facade over hive-mcp.agent.provider.*)
;;;
;;; The provider CONCEPT is stratified next door: `provider.model` (values and
;;; seeds), `provider.policy` (pure decisions), `provider.collect` (config
;;; reads), `provider` (the pipeline). This namespace is the BOUNDARY: it
;;; speaks HTTP. What follows is a thin facade so existing callers keep one
;;; import, and so the vars they resolve still live here.
;;; ---------------------------------------------------------------------------

(def provider-registry
  "SEED registry of known providers. The DEFINITION is
   `effective-provider-registry`: config :llm-providers extends, overrides and
   removes entries. See `hive-mcp.agent.provider.model/seed-registry`."
  model/seed-registry)

(def provider-priority
  "SEED discovery order, not the order that runs. See
   `effective-provider-priority` and `hive-mcp.agent.provider.model/seed-priority`."
  model/seed-priority)

(def ChatCompletionsUrl
  "Malli schema for an OpenAI-compatible chat-completions endpoint URL."
  model/ChatCompletionsUrl)

(def ProviderEntry
  "Malli schema for one provider registry entry."
  model/ProviderEntry)

(def ProviderRegistry
  "Malli schema for the provider registry: provider keyword to entry."
  model/ProviderRegistry)

(defn valid-provider-entry?
  "True when `entry` conforms to `ProviderEntry`."
  [entry]
  (model/valid-provider-entry? entry))

(defn effective-provider-registry
  "The seed registry overlaid with config :llm-providers (add, override, remove)."
  []
  (provider/effective-registry))

(defn effective-provider-priority
  "The discovery order that actually runs, over the effective registry."
  []
  (provider/effective-priority))

(defn validate-provider
  "nil when the provider exists in the effective registry, else an error map."
  [prov]
  (provider/validate-provider prov))

(defn validate-model
  "nil when the model is allowed for the provider, else an error map."
  [prov model]
  (provider/validate-model prov model))

(defn resolve-provider-model
  "Resolve {:provider :model} for an agent spawn or wave.
   Throws on an unknown provider and on a bare model name no provider and no
   alias resolves; a model outside a provider's :available-models only warns
   (see `hive-mcp.agent.provider/resolve-provider-model`)."
  [params]
  (provider/resolve-provider-model params))

(defn served-models
  "PROVIDER's :available-models in the effective registry, or nil."
  [provider]
  (provider/served-models provider))

;;; ---------------------------------------------------------------------------
;;; Metrics
;;; ---------------------------------------------------------------------------

(def ^:private timeout-ms
  "HTTP timeout in milliseconds (5 minutes)."
  300000)

(defonce metrics
  (atom {:request-count 0
         :success-count 0
         :error-count 0
         :timeout-count 0
         :total-latency-ms 0}))

(defn reset-metrics!
  "Reset all metrics to zero."
  []
  (reset! metrics {:request-count 0
                   :success-count 0
                   :error-count 0
                   :timeout-count 0
                   :total-latency-ms 0}))

(defn get-metrics
  "Get current metrics snapshot with computed averages."
  []
  (let [m @metrics
        req-count (:request-count m)]
    (assoc m
           :avg-latency-ms (if (pos? req-count)
                             (/ (:total-latency-ms m) req-count)
                             0)
           :error-rate (if (pos? req-count)
                         (double (/ (:error-count m) req-count))
                         0.0))))

(defn- record-request! []
  (swap! metrics update :request-count inc))

(defn- record-success! [latency-ms]
  (swap! metrics #(-> %
                      (update :success-count inc)
                      (update :total-latency-ms + latency-ms))))

(defn- record-error! [latency-ms]
  (swap! metrics #(-> %
                      (update :error-count inc)
                      (update :total-latency-ms + latency-ms))))

(defn- record-timeout! [latency-ms]
  (swap! metrics #(-> %
                      (update :timeout-count inc)
                      (update :error-count inc)
                      (update :total-latency-ms + latency-ms))))

;;; ---------------------------------------------------------------------------
;;; Request/Response (OpenAI-compatible shape)
;;; ---------------------------------------------------------------------------

(defn format-tools
  "Convert a tool schema vector to OpenAI function-calling format.

   Accepts two input shapes (shape-tolerant):
     1. hive-mcp internal:  {:name _ :description _ :inputSchema _}
     2. hive-agent OpenAI:  {:type \"function\" :function {:name _ :description _ :parameters _}}

   Already-OpenAI entries pass through unchanged. This prevents nil-field 400s
   from strict providers (venice) when hive-agent definitions bypass the
   internal registry shape.

   Public so the dispatch-routed backend (`hive-mcp.agent.cider/dispatch-backend`)
   sends the router the same tool shape."
  [tools]
  (when (seq tools)
    (mapv (fn [t]
            (cond
              ;; Already OpenAI function-calling shape — return as-is.
              (and (= "function" (:type t)) (map? (:function t)))
              t

              ;; hive-mcp internal shape.
              (and (:name t) (:inputSchema t))
              {:type "function"
               :function {:name        (:name t)
                          :description (:description t)
                          :parameters  (:inputSchema t)}}

              :else
              (throw (ex-info "format-tools: unrecognized tool schema shape"
                              {:tool t}))))
          tools)))

(defn- parse-tool-calls
  "Parse OpenAI-format tool calls to internal format."
  [tool-calls]
  (mapv (fn [tc]
          {:id (:id tc)
           :name (get-in tc [:function :name])
           :arguments (json/read-str (get-in tc [:function :arguments]) :key-fn keyword)})
        tool-calls))

(defn parse-response
  "Parse OpenAI-compatible response message into internal format."
  [choice]
  (if (nil? choice)
    {:type :error :error "Provider returned nil message"}
    (let [tool-calls (:tool_calls choice)
          content (:content choice)]
      (cond
        (seq tool-calls)
        {:type :tool_calls
         :calls (parse-tool-calls tool-calls)}

        (str/blank? content)
        {:type :error
         :error (str "Provider returned empty response"
                     (when content " (whitespace-only)"))}

        :else
        {:type :text
         :content content}))))

(defn- chat-request
  "Make chat completion request to an OpenAI-compatible endpoint.

   Prompt-cache breakpoints are placed on the way out when this provider
   forwards them to a model that honours them (see `hive-mcp.agent.cache`).
   Without them a ling re-sends its system prompt at full price on every turn;
   with them the stable prefix is read back at a tenth of it. A provider that
   declares no cache dialect is sent the array untouched."
  [endpoint-url api-key model messages tools provider-name]
  (let [start-ms (System/currentTimeMillis)
        entry (get (effective-provider-registry) (keyword provider-name))
        messages (cache/maybe-mark entry model messages)
        msg-count (count messages)
        tool-count (count tools)]

    (log/debug (str provider-name " request starting")
               {:model model :messages msg-count :tools tool-count
                :cache-blocks (cache/marker-count messages)})
    (record-request!)

    (try
      (let [body (cond-> {:model model
                          :messages messages}
                   (seq tools) (assoc :tools (format-tools tools)))
            response (http/post endpoint-url
                                {:headers (cond-> {"Authorization" (str "Bearer " api-key)
                                                   "Content-Type" "application/json"}
                                            (= provider-name "openrouter")
                                            (assoc "HTTP-Referer" "https://github.com/BuddhiLW/hive-mcp"))
                                 :body (json/write-str body)
                                 :as :json
                                 :socket-timeout timeout-ms
                                 :connection-timeout timeout-ms
                                 :throw-exceptions false})
            elapsed-ms (- (System/currentTimeMillis) start-ms)
            status (:status response)]

        (cond
          (nil? status)
          (do
            (record-timeout! elapsed-ms)
            (log/error (str provider-name " request failed: no response")
                       {:model model :elapsed-ms elapsed-ms})
            (throw (ex-info (str provider-name " request failed: no response")
                            {:model model :elapsed-ms elapsed-ms :provider provider-name})))

          (not (<= 200 status 299))
          (let [error-body (try (json/read-str (or (:body response) "{}") :key-fn keyword)
                                (catch Exception _ {}))]
            (record-error! elapsed-ms)
            (log/error (str provider-name " API error")
                       {:status status :error error-body :model model :elapsed-ms elapsed-ms})
            (throw (ex-info (str provider-name " API error: " status " - "
                                 (or (:message (:error error-body)) "unknown error"))
                            {:status status :error error-body :model model
                             :elapsed-ms elapsed-ms :provider provider-name})))

          :else
          (do
            (record-success! elapsed-ms)
            (log/info (str provider-name " request completed")
                      {:model model :status status :elapsed-ms elapsed-ms})
            (:body response))))

      (catch java.net.SocketTimeoutException e
        (let [elapsed-ms (- (System/currentTimeMillis) start-ms)]
          (record-timeout! elapsed-ms)
          (log/error (str provider-name " request timed out")
                     {:model model :elapsed-ms elapsed-ms :timeout-ms timeout-ms})
          (throw (ex-info (str provider-name " request timed out")
                          {:model model :elapsed-ms elapsed-ms :timeout-ms timeout-ms
                           :provider provider-name}
                          e))))

      (catch Exception e
        (when-not (ex-data e) ;; don't re-wrap our own ex-infos
          (let [elapsed-ms (- (System/currentTimeMillis) start-ms)]
            (record-error! elapsed-ms)
            (log/error e (str provider-name " request exception")
                       {:model model :elapsed-ms elapsed-ms})))
        (throw e)))))

;;; ---------------------------------------------------------------------------
;;; OpenAICompatBackend Record
;;; ---------------------------------------------------------------------------

(defrecord OpenAICompatBackend [api-url api-key model provider-name]
  proto/LLMBackend

  (chat [_ messages tools]
    (let [response (chat-request api-url api-key model messages tools provider-name)
          choice (get-in response [:choices 0 :message])
          usage (:usage response)
          result (parse-response choice)]
      (log/debug (str provider-name " response parsed") {:model model :type (:type result)})
      (when (= :error (:type result))
        (log/warn (str provider-name " empty response detected") {:model model :error (:error result)}))
      (cond-> result
        usage (assoc :usage {:input (:prompt_tokens usage)
                             :output (:completion_tokens usage)
                             :total (:total_tokens usage)}))))

  (model-name [_] model))

;;; ---------------------------------------------------------------------------
;;; Provider Discovery
;;; ---------------------------------------------------------------------------

(defn available-providers
  "Providers that can be called right now: in the effective discovery order,
   with either no secret required or a configured one."
  []
  (provider/available-providers))

(defn best-available-provider
  "The highest-priority callable provider, or nil."
  []
  (provider/best-available-provider))

;;; ---------------------------------------------------------------------------
;;; Factory Functions
;;; ---------------------------------------------------------------------------

(def ^:private BackendSpec
  "What openai-compat-backend resolved from its options and the registry."
  [:map
   [:provider :any]
   [:dispatch :any]
   [:url [:maybe :string]]
   [:secret-key :any]
   [:api-key [:maybe :string]]
   [:model [:maybe :string]]
   [:prov-name :string]
   [:explicit-url? :boolean]
   [:registered? :boolean]])

(def ^:private Refusal
  "An err on the Result railway: :message plus the ex-data to throw."
  [:map [:error :keyword] [:message :string] [:data :map]])

(defn- resolve-backend-spec
  "Promote: merge explicit options over the provider's registry entry. An
   explicit option always wins; `secret` is the API key the boundary read for
   the effective secret key (nil when there is none)."
  [{:keys [provider api-url api-key model secret-key]} reg-entry secret]
  {:provider      provider
   :dispatch      (:dispatch reg-entry)
   :url           (or api-url (:api-url reg-entry))
   :secret-key    (or secret-key (:secret-key reg-entry))
   :api-key       (or api-key secret)
   :model         (or model (:default-model reg-entry))
   :prov-name     (or (some-> provider name) "custom")
   :explicit-url? (boolean api-url)
   :registered?   (boolean (and provider reg-entry))})

(defn- refuse
  [message data]
  (r/err :openai-compat/refused {:message message :data data}))

(defn- spec-refusal
  "Pipeline: the first reason SPEC cannot become a backend, as an err, or
   (ok spec). Checked in order: dispatch-routed provider, missing URL,
   missing key (ollama-compat needs none), missing model."
  [{:keys [provider dispatch url secret-key api-key model prov-name explicit-url?] :as spec}]
  (cond
    (and dispatch (not explicit-url?))
    (refuse (str prov-name " is not an OpenAI-compat provider (dispatch: "
                 (name dispatch) ")")
            {:provider provider :dispatch dispatch
             :fix "Route through the dispatch-specific client, or pass an explicit :api-url"})

    (not url)
    (refuse "API URL required for custom provider" {:provider provider})

    (and (not api-key) (not= provider :ollama-compat))
    (refuse (str prov-name " API key required")
            {:provider provider :secret-key secret-key
             :env (when secret-key
                    (-> (name secret-key) (str/replace "-" "_") str/upper-case))})

    (not model)
    (refuse (str "No model for " prov-name ": pass :model or set llm-providers."
                 prov-name ".default-model")
            {:error      :model-not-configured
             :provider   provider
             :config-key (str "llm-providers." prov-name ".default-model")
             :fix        (str "hive config set llm-providers." prov-name
                              ".default-model <model-id>")})

    :else (r/ok spec)))

(defn- model-policy
  "Boundary: ask the provider policy whether SPEC's model may run there. A
   registered provider reached through its registry URL is judged by the
   effective registry; a hand-built endpoint by the entry it describes."
  [{:keys [provider model url api-key prov-name explicit-url? registered?] :as spec}]
  (if-let [err (if (and registered? (not explicit-url?))
                 (provider/model-refusal provider model)
                 (provider/model-refusal (or provider :custom) model
                                         {:api-url    url
                                          :secret-key (when (seq api-key) :explicit-api-key)}))]
    (refuse (str "Model " model " is denied on provider " prov-name ": " (:fix err)) err)
    (r/ok spec)))

(defn openai-compat-backend
  "Create an OpenAI-compatible LLM backend.
   Options:
     :provider   - keyword from the EFFECTIVE provider registry: the static
                   entries merged with config :llm-providers, so a provider
                   that exists only in config (or a config override of a
                   static entry's :default-model) is honoured here too
     :api-url    - explicit URL (overrides provider registry)
     :api-key    - explicit API key (overrides secret resolution)
     :model      - model string; absent, the provider's configured
                   :default-model is used
     :secret-key - config secret key for API key resolution

   Stages: the registry and secret reads (Collect), resolve-backend-spec
   (Promote), spec-refusal (Pipeline), model-policy and the throw (Boundary).

   Throws when neither :model nor the provider's configured :default-model is
   set (ex-data names the config key). Throws when the named provider is dispatch-routed (`:dispatch` in its
   registry entry, e.g. :anthropic) and no :api-url override is supplied —
   such a provider has no chat-completions endpoint."
  [{:keys [provider api-key secret-key] :as opts}]
  (let [reg-entry (get (effective-provider-registry) provider)
        sk        (or secret-key (:secret-key reg-entry))
        secret    (when (and (not api-key) sk) (global-config/get-secret sk))
        outcome   (r/let-ok [spec (spec-refusal (resolve-backend-spec opts reg-entry secret))]
                    (model-policy spec))]
    (if (r/ok? outcome)
      (let [{:keys [url api-key model prov-name]} (:ok outcome)]
        (->OpenAICompatBackend url (or api-key "") model prov-name))
      (throw (ex-info (:message outcome) (:data outcome))))))

(defn auto-backend
  "Create a backend using the best available provider.
   Falls back through `effective-provider-priority` until one has a valid key."
  [opts]
  (if-let [prov (provider/best-available-provider)]
    (do
      (log/info "Auto-selected provider" {:provider prov})
      (openai-compat-backend (assoc opts :provider prov)))
    (throw (ex-info "No OpenAI-compatible provider configured. Set at least one API key."
                    {:checked (provider/provider-diagnostic)}))))

(defn openrouter-backend
  "Create an OpenRouter backend. Backward-compatible factory.
   Without :model, config llm-providers.openrouter.default-model is used."
  [{:keys [api-key model]}]
  (openai-compat-backend {:provider :openrouter :api-key api-key :model model}))

;;; ---------------------------------------------------------------------------
;;; Contracts
;;; ---------------------------------------------------------------------------

;; The facade vars delegate to hive-mcp.agent.provider*, whose result shapes
;; are owned (and contracted) there; here the shapes are only what this
;; namespace promises its callers.
(m/=> valid-provider-entry? [:=> [:cat :any] :boolean])

(m/=> effective-provider-registry [:=> [:cat] [:map-of :keyword :map]])

(m/=> effective-provider-priority [:=> [:cat] [:sequential :keyword]])

;; nil when valid, else an error map.
(m/=> validate-provider [:=> [:cat :any] [:maybe :map]])

(m/=> validate-model [:=> [:cat :any :any] [:maybe :map]])

(m/=> served-models [:=> [:cat :any] [:maybe [:vector :string]]])

(m/=> resolve-provider-model [:=> [:cat [:maybe :map]] :map])

;; ---------------------------------------------------------------------------
;; Contract schemas. They live in this namespace because hive-mcp.agent.* is a
;; frozen extraction prefix (hive-mcp.kernel.census): no new namespace may be
;; added under it. Every schema generates.
;; ---------------------------------------------------------------------------

(def Backend
  "Anything implementing the LLMBackend protocol."
  [:fn {:gen/elements [(reify proto/LLMBackend
                         (chat [_ _ _] {:type :text :content ""})
                         (model-name [_] "schema/backend"))]}
   (fn [x] (satisfies? proto/LLMBackend x))])

(def ParsedResponse
  "What `parse-response` answers: an error, a tool-call batch, or text."
  [:multi {:dispatch :type}
   [:error [:map [:type [:= :error]] [:error :string]]]
   [:tool_calls [:map [:type [:= :tool_calls]] [:calls [:vector :map]]]]
   [:text [:map [:type [:= :text]] [:content :string]]]])

(def Metrics
  "What `get-metrics` reports: the counters plus the computed averages."
  [:map
   [:request-count :int]
   [:success-count :int]
   [:error-count :int]
   [:timeout-count :int]
   [:total-latency-ms :int]
   [:avg-latency-ms number?]
   [:error-rate number?]])

(def MetricCounters
  "The raw counters `reset-metrics!` answers (no computed averages)."
  [:map
   [:request-count :int]
   [:success-count :int]
   [:error-count :int]
   [:timeout-count :int]
   [:total-latency-ms :int]])

(m/=> reset-metrics! [:=> [:cat] MetricCounters])

(m/=> get-metrics [:=> [:cat] Metrics])

;; nil is a legal message (a provider that returns no choice).
(m/=> parse-response [:=> [:cat [:maybe :map]] ParsedResponse])

(m/=> available-providers [:=> [:cat] [:sequential :keyword]])

(m/=> best-available-provider [:=> [:cat] [:maybe :keyword]])

(m/=> openai-compat-backend [:=> [:cat [:maybe :map]] Backend])

(m/=> auto-backend [:=> [:cat [:maybe :map]] Backend])

(m/=> openrouter-backend [:=> [:cat [:maybe :map]] Backend])

(m/=> resolve-backend-spec [:=> [:cat [:maybe :map] [:maybe :map] [:maybe :string]] BackendSpec])
(m/=> spec-refusal [:=> [:cat BackendSpec] [:or [:map [:ok BackendSpec]] Refusal]])

;; nil for an empty or nil tool list; throws on an unrecognised tool shape.
(m/=> format-tools [:=> [:cat [:maybe [:sequential :map]]] [:maybe [:vector :map]]])
