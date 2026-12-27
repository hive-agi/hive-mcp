(ns hive-mcp.embeddings.config
  "EmbeddingConfig value object for per-collection embedding configuration.


   An EmbeddingConfig describes how a specific collection should embed its content:
   - provider-type: :ollama, :openai, :openrouter
   - model: Model name for the provider
   - dimension: Embedding dimension (for Chroma collection creation)
   - options: Provider-specific options (host, api-key, etc.)

   Factory functions provide easy config creation. :model is required: hive-mcp
   chooses no embedding model, so a call without one throws naming the config key.
     (ollama-config {:model <model-id>})
     (openrouter-config {:model <model-id>})   ; OpenRouter with env API key
     (openai-config {:model <model-id>})

   Usage with EmbeddingService:
     (service/configure-collection! \"my-collection\" (config/ollama-config))"
  (:require [hive-mcp.config.core :as global-config]
            [malli.core :as m]))

(def collection-provider-specs
  "Boot routing policy in application order. A nil fallback leaves ingest unconfigured."
  [{:collection "hive-mcp-memory" :primary :ollama}
   {:collection "hive-mcp-presets" :primary :openrouter :fallback :ollama
    :success-message "Presets collection configured with OpenRouter"}
   {:collection "hive-mcp-plans" :primary :openrouter :fallback :ollama
    :success-message "Plans collection configured with OpenRouter"
    :fallback-warning "Plans collection using Ollama - entries >1500 chars may be truncated"}
   {:collection "hive-ingest" :primary :openrouter
    :success-message "Ingest collection configured with OpenRouter"}])

(def ProviderType
  "Embedding provider kinds an EmbeddingConfig may name."
  [:enum :ollama :openai :openrouter :venice])

(def CollectionSpec
  "One row of `collection-provider-specs`."
  [:map
   [:collection :string]
   [:primary ProviderType]
   [:fallback {:optional true} [:maybe ProviderType]]
   [:success-message {:optional true} [:maybe :string]]
   [:fallback-warning {:optional true} [:maybe :string]]])

(def CollectionRoute
  "The route `collection-route` chooses. :provider is nil when an OpenRouter
   attempt failed and the spec names no fallback."
  [:map
   [:provider [:maybe ProviderType]]
   [:message {:optional true} [:maybe :string]]
   [:level {:optional true} [:maybe [:enum :info :warn]]]])

(defn collection-route
  "Choose the effective route and boot message from a spec and OpenRouter attempt result.
   This is pure: the caller owns provider setup, logging and any failed attempt."
  [{:keys [primary fallback success-message fallback-warning]} openrouter-success?]
  (if (= primary :ollama)
    {:provider :ollama}
    (if openrouter-success?
      {:provider :openrouter :message success-message :level :info}
      {:provider fallback :message fallback-warning :level (when fallback-warning :warn)})))

(m/=> collection-route [:=> [:cat CollectionSpec :any] CollectionRoute])
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1


(defrecord EmbeddingConfig
           [provider-type  ; :ollama, :openai, :openrouter, :venice
            model          ; e.g., "nomic-embed-text", "qwen/qwen3-embedding-8b"
            dimension      ; 768, 1536, 4096
            options])      ; {:host "..." :api-key "..."}

(defn valid-config?
  "Check if an EmbeddingConfig is valid."
  [config]
  (and (instance? EmbeddingConfig config)
       (#{:ollama :openai :openrouter :venice} (:provider-type config))
       (string? (:model config))
       (pos-int? (:dimension config))))

(defn config->map
  "Convert EmbeddingConfig to plain map (for serialization/logging)."
  [^EmbeddingConfig config]
  {:provider-type (:provider-type config)
   :model (:model config)
   :dimension (:dimension config)
   :options (select-keys (:options config) [:host])}) ; Don't log api-key


(def ^:private ollama-models
  "Ollama embedding models with dimensions."
  {"qwen3-embedding:4b" 2560
   "qwen3-embedding:0.6b" 1024
   "nomic-embed-text" 768
   "mxbai-embed-large" 1024
   "all-minilm" 384
   "snowflake-arctic-embed" 1024})

(def ^:private openai-models
  "OpenAI embedding models with dimensions."
  {"text-embedding-3-small" 1536
   "text-embedding-3-large" 3072
   "text-embedding-ada-002" 1536})

(def ^:private openrouter-models
  "OpenRouter embedding models with dimensions."
  {"qwen/qwen3-embedding-8b" 4096
   "openai/text-embedding-3-small" 1536
   "openai/text-embedding-3-large" 3072
   "cohere/embed-english-v3.0" 1024
   "cohere/embed-multilingual-v3.0" 1024})

(def ^:private venice-models
  "Venice embedding models with dimensions.
   Venice exposes its embedding catalogue via /models — Qwen3-Embedding-8B
   emits up to 4096 dims (matrioshka). Add new models here as Venice's
   catalogue grows."
  {"text-embedding-qwen3-8b" 4096})

(defn get-dimension
  "Get embedding dimension for a provider/model pair.
   Returns nil if model is unknown."
  [provider-type model]
  (case provider-type
    :ollama (get ollama-models model)
    :openai (get openai-models model)
    :openrouter (get openrouter-models model 4096) ; Default for unknown OpenRouter models
    :venice     (get venice-models model 4096)     ; Default for unknown Venice models
    nil))

(defn- require-model!
  "Return `model`, or throw naming the config key that supplies it."
  [model provider-type]
  (or model
      (let [config-key (str "embeddings." (name provider-type) ".model")]
        (throw (ex-info (str "No " (name provider-type) " embedding model: pass :model or set " config-key)
                        {:error      :model-not-configured
                         :provider   provider-type
                         :config-key config-key
                         :fix        (str "hive config set " config-key " <model-id>")})))))

(defn ollama-config
  "Create Ollama embedding configuration.

   Options:
     :model - Embedding model (required; throws when absent)
     :host - Ollama server URL (default: from OLLAMA_HOST or localhost)

   Returns EmbeddingConfig record."
  ([] (ollama-config {}))
  ([{:keys [model host]}]
   (let [model (require-model! model :ollama)
         host (or host
                  (global-config/get-service-value :ollama :host
                                                   :env "OLLAMA_HOST"
                                                   :default "http://localhost:11434"))
         dimension (or (get ollama-models model)
                       (throw (ex-info (str "Unknown Ollama model: " model
                                            ". Supported: " (keys ollama-models))
                                       {:model model :supported (keys ollama-models)})))]
     (->EmbeddingConfig :ollama model dimension {:host host}))))

(defn openai-config
  "Create OpenAI embedding configuration.

   Options:
     :model - Embedding model (required; throws when absent)
     :api-key - API key (default: from OPENAI_API_KEY env)

   Returns EmbeddingConfig record."
  ([] (openai-config {}))
  ([{:keys [model api-key]}]
   (let [model (require-model! model :openai)
         api-key (or api-key (global-config/get-secret :openai-api-key))
         dimension (or (get openai-models model)
                       (throw (ex-info (str "Unknown OpenAI model: " model
                                            ". Supported: " (keys openai-models))
                                       {:model model :supported (keys openai-models)})))]
     (when-not api-key
       (throw (ex-info "OpenAI API key required. Set OPENAI_API_KEY env var or pass :api-key option."
                       {:type :missing-api-key})))
     (->EmbeddingConfig :openai model dimension {:api-key api-key}))))

(defn openrouter-config
  "Create OpenRouter embedding configuration.

   Options:
     :model - Embedding model (required; throws when absent)
     :api-key - API key (default: from OPENROUTER_API_KEY env)

   Returns EmbeddingConfig record."
  ([] (openrouter-config {}))
  ([{:keys [model api-key]}]
   (let [model (require-model! model :openrouter)
         api-key (or api-key (global-config/get-secret :openrouter-api-key))
         dimension (get openrouter-models model 4096)] ; Default dimension for unknown models
     (when-not api-key
       (throw (ex-info "OpenRouter API key required. Set OPENROUTER_API_KEY env var or pass :api-key option."
                       {:type :missing-api-key})))
     (->EmbeddingConfig :openrouter model dimension {:api-key api-key}))))

(defn venice-config
  "Create Venice embedding configuration.

   Options:
     :model - Embedding model (required; throws when absent)
     :api-key - API key (default: from VENICE_API_KEY env)

   Returns EmbeddingConfig record."
  ([] (venice-config {}))
  ([{:keys [model api-key]}]
   (let [model (require-model! model :venice)
         api-key (or api-key (global-config/get-secret :venice-api-key))
         dimension (get venice-models model 4096)] ; Default dimension for unknown models
     (when-not api-key
       (throw (ex-info "Venice API key required. Set VENICE_API_KEY env var or pass :api-key option."
                       {:type :missing-api-key})))
     (->EmbeddingConfig :venice model dimension {:api-key api-key}))))


(defn same-dimension?
  "Check if two configs have the same embedding dimension."
  [config1 config2]
  (= (:dimension config1) (:dimension config2)))

(defn describe
  "Human-readable description of an EmbeddingConfig.
   Total: a malformed or nil config still describes (missing parts read
   as \"?\"), so it is safe on a log or error path."
  [config]
  (let [kind (:provider-type config)
        dim  (:dimension config)]
    (format "%s/%s (%s dims)"
            (if (or (keyword? kind) (symbol? kind) (string? kind)) (name kind) "?")
            (or (:model config) "?")
            (if (some? dim) dim "?"))))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def ConfigShape
  "The fields of an EmbeddingConfig, as a plain map."
  [:map
   [:provider-type ProviderType]
   [:model [:string {:min 1}]]
   [:dimension pos-int?]
   [:options [:maybe [:map-of :keyword :any]]]])

(def EmbeddingConfigRecord
  "An EmbeddingConfig record. Generated from ConfigShape."
  [:and
   [:fn {:gen/schema ConfigShape :gen/fmap map->EmbeddingConfig}
    #(instance? EmbeddingConfig %)]
   ConfigShape])

(def FactoryOpts
  "Options a config factory reads; :model is required at runtime (the
   factory throws naming the config key when it is absent)."
  [:maybe [:map
           [:model {:optional true} [:maybe :string]]
           [:host {:optional true} [:maybe :string]]
           [:api-key {:optional true} [:maybe :string]]]])

(m/=> valid-config? [:=> [:cat :any] [:maybe :boolean]])

(m/=> config->map [:=> [:cat [:maybe map?]]
                   [:map
                    [:provider-type :any]
                    [:model :any]
                    [:dimension :any]
                    [:options [:map-of :keyword :any]]]])

(m/=> get-dimension [:=> [:cat :any :any] [:maybe pos-int?]])

(m/=> ollama-config [:function
                     [:=> [:cat] EmbeddingConfigRecord]
                     [:=> [:cat FactoryOpts] EmbeddingConfigRecord]])

(m/=> openai-config [:function
                     [:=> [:cat] EmbeddingConfigRecord]
                     [:=> [:cat FactoryOpts] EmbeddingConfigRecord]])

(m/=> openrouter-config [:function
                         [:=> [:cat] EmbeddingConfigRecord]
                         [:=> [:cat FactoryOpts] EmbeddingConfigRecord]])

(m/=> venice-config [:function
                     [:=> [:cat] EmbeddingConfigRecord]
                     [:=> [:cat FactoryOpts] EmbeddingConfigRecord]])

(m/=> same-dimension? [:=> [:cat :any :any] :boolean])

(m/=> describe [:=> [:cat [:map [:provider-type [:or :keyword :string :symbol]] [:model :any] [:dimension [:maybe :int]]]] :string])
