(ns hive-mcp.config.schema
  "Malli schemas for config.edn validation.

   Validates config shape at load time with actionable error messages.
   Primary use case: memory routing config for per-type backend routing.

   Usage:
     (validate-config cfg)       ;; => {:valid? true :config cfg} or {:valid? false :errors [...]}
     (validate-section :memory cfg) ;; validate just the :memory section"
  (:require [malli.core :as m]
            [malli.error :as me]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Memory Routing Schemas
;; =============================================================================

(def StoreRef
  "Reference to a named store — keyword like :milvus, :chroma, :proximum."
  :keyword)

(def RouteTarget
  "A route target: either a simple store keyword or a map with primary + projection."
  [:or
   :keyword
   [:map
    [:primary :keyword]
    [:projection {:optional true} :keyword]]])

(def StoreDefinition
  "A store definition: must have :addon keyword, rest is store-specific opts."
  [:map
   [:addon :keyword]
   [:host {:optional true} :string]
   [:port {:optional true} :int]
   [:collection {:optional true} :string]
   [:api-key {:optional true} :string]
   [:timeout-ms {:optional true} :int]
   [:embedding {:optional true} [:map
                                  [:provider {:optional true} :keyword]
                                  [:model {:optional true} :string]]]])

(def KanbanStoreMode
  "Kanban-store routing mode enum. Drives the kanban-facade backend choice.
   :default   — kanban routes through the :default slot (legacy / milvus).
   :dual-read — read :kanban first, fall back to :default; writes to both.
   :kanban    — kanban routes only through the :kanban slot."
  [:enum :default :dual-read :kanban])

(def MemoryConfig
  "Schema for the :memory section of config.edn.
   Defines default store, per-type routes, and store connection definitions."
  [:map
   [:default-store :keyword]
   [:kanban-store {:optional true} KanbanStoreMode]
   [:routes {:optional true} [:map-of :keyword RouteTarget]]
   [:stores {:optional true} [:map-of :keyword StoreDefinition]]])

(def memory-search-templates
  "The query templates memory-search.query-template accepts, by name. Their
   text and the models they fit are hive-mcp.embeddings.role/query-templates."
  [:qwen3-retrieval-v1 :raw])

(def MemorySearchConfig
  "Schema for the :memory-search section of config.edn.
   :query-template is the template the query of the `memory search` command is
   shaped with before it is embedded; absent or nil is :raw.
   :hide-superseded true makes that command leave out entries a newer entry
   supersedes; absent, nil or false shows them. Closed, so a misspelled key is
   refused instead of ignored."
  [:map {:closed true}
   [:query-template {:optional true}
    [:maybe (into [:enum {:error/message "unknown query template"}] memory-search-templates)]]
   [:hide-superseded {:optional true} [:maybe :boolean]]])

;; =============================================================================
;; Top-level Config Schema (extensible — validates known sections)
;; =============================================================================

(def ConfigSchema
  "Top-level config.edn schema. Open map — unknown keys pass through.
   Only validates structure of known sections."
  [:map
   [:memory {:optional true} MemoryConfig]
   [:memory-search {:optional true} [:maybe MemorySearchConfig]]
   [:project-roots {:optional true} [:vector :string]]
   [:defaults {:optional true} [:map
                                 [:kg-backend {:optional true} :keyword]
                                 [:hot-reload {:optional true} :boolean]
                                 [:presets-path {:optional true} [:maybe :string]]]]
   [:ling {:optional true} [:map
                             [:default-spawn-mode {:optional true}
                              [:or :keyword :string]]]]
   [:project-overrides {:optional true} :map]
   [:parent-rules {:optional true} [:vector :map]]
   [:embeddings {:optional true} :map]
   [:services {:optional true} :map]
   [:secrets {:optional true} :map]
   [:models {:optional true} :map]])

;; =============================================================================
;; Validation API
;; =============================================================================

(defn validate-config
  "Validate a full config map against ConfigSchema.
   Returns {:valid? true :config cfg} on success,
   {:valid? false :errors [...] :humanized {...}} on failure."
  [cfg]
  (if (m/validate ConfigSchema cfg)
    {:valid? true :config cfg}
    (let [explanation (m/explain ConfigSchema cfg)]
      {:valid? false
       :errors (:errors explanation)
       :humanized (me/humanize explanation)})))

(def ValidationFailure
  "Failed validation result: malli explanation errors plus their humanized form
   (a map keyed by path for map values, a vector of messages otherwise)."
  [:map
   [:valid? [:= false]]
   [:errors [:sequential :map]]
   [:humanized [:or :map [:sequential :string]]]])

(def ConfigValidation
  "Result of validate-config."
  [:or [:map [:valid? [:= true]] [:config ConfigSchema]] ValidationFailure])

(def SectionValidation
  "Result of validate-section for the :memory section."
  [:or [:map [:valid? [:= true]] [:value MemoryConfig]] ValidationFailure])

(m/=> validate-config [:=> [:cat :any] ConfigValidation])

(defn validate-section
  "Validate a specific config section by key.
   Supported sections: :memory
   Returns {:valid? true :value v} or {:valid? false :errors [...] :humanized {...}}"
  [section-key value]
  (let [schema (case section-key
                 :memory MemoryConfig
                 (throw (ex-info (str "Unknown config section: " section-key)
                                 {:section section-key})))]
    (if (m/validate schema value)
      {:valid? true :value value}
      (let [explanation (m/explain schema value)]
        {:valid? false
         :errors (:errors explanation)
         :humanized (me/humanize explanation)}))))

;; Any other section key throws ex-info, so the domain is the supported key.
(m/=> validate-section [:=> [:cat [:= :memory] :any] SectionValidation])

(defn validate-memory-config
  "Convenience: validate just the :memory section from a full config.
   Returns nil if :memory section is absent (valid — it's optional)."
  [cfg]
  (when-let [mem (:memory cfg)]
    (validate-section :memory mem)))

(m/=> validate-memory-config [:=> [:cat [:maybe :map]] [:maybe SectionValidation]])

(defn memory-search-refusal
  "Why the :memory-search section of CFG is refused, as one line naming the
   value and what is accepted, or nil when the section is valid or absent."
  [cfg]
  (let [section (:memory-search cfg)]
    (when-not (m/validate [:maybe MemorySearchConfig] section)
      (str "config memory-search " (pr-str section) " refused: "
           (pr-str (me/humanize (m/explain MemorySearchConfig section)))
           ". Accepted: {:query-template <one of "
           (pr-str memory-search-templates) "> :hide-superseded <true or false>}"))))

(m/=> memory-search-refusal [:=> [:cat [:maybe :map]] [:maybe :string]])

(comment
  ;; Valid memory config
  (validate-section :memory
                    {:default-store :milvus
                     :routes {:decision :milvus
                              :snippet {:primary :milvus :projection :chroma}
                              :preference :milvus}
                     :stores {:milvus {:addon :hive-milvus
                                       :host "localhost"
                                       :port 19530}
                              :chroma {:addon :hive-chroma
                                       :host "localhost"
                                       :port 8000}}})
  ;; => {:valid? true :value {...}}

  ;; Invalid — missing :default-store
  (validate-section :memory {:routes {:decision :milvus}})
  ;; => {:valid? false :errors [...] :humanized {...}}

  ;; Full config validation
  (validate-config {:memory {:default-store :milvus}
                    :project-roots ["/home/user/PP"]})
  ;; => {:valid? true :config {...}}
  )
