(ns hive-mcp.schema.memory
  "Malli schemas for memory entries and related types."

  (:require [malli.core :as m]
            [hive-mcp.schema.type-token :as token]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Enums
;; =============================================================================

(def MemoryType
  "Memory entry type — an OPEN, safe token (the registry is advisory).

   Permissive by design: any sanitized, safe type string validates (see
   hive-mcp.memory.type-registry/safe-type?), not just pre-registered types.
   Extended / user-defined types are accepted with sane defaults. Safety
   (charset + bounded length) is enforced here so an unsafe token never
   reaches storage, vector-DB filter expressions, or keyword interning."
  [:fn {:error/message "must be a safe type token: starts with a letter, then [a-z0-9_-], max 64 chars"
        ;; Generates registered and user-defined tokens alike, so schemas that
        ;; embed MemoryType (MemoryEntry, MemoryAddParams, ...) generate too.
        :gen/elements ["decision" "note" "snippet" "convention" "axiom" "plan"
                       "principle" "my-type_2" "x"]}
   token/safe-type?])

(def MemoryDuration
  "Valid duration values for memory entries.
   Aligned with graph/schema.clj duration-types (SST)."
  [:enum "ephemeral" "short" "medium" "long" "permanent"])

;; =============================================================================
;; Tags
;; =============================================================================

(def MemoryTag
  "A single tag - non-empty string."
  [:string {:min 1}])

(def MemoryTags
  "Vector of tags - may be empty."
  [:vector MemoryTag])

;; =============================================================================
;; Scope
;; =============================================================================

(def ProjectScope
  "Project scope identifier - non-empty string like 'scope:hive-mcp'."
  [:and :string [:fn #(or (= % "scope:global")
                          (re-matches #"scope:[a-zA-Z0-9_-]+" %))]])

;; =============================================================================
;; Abstraction Level
;; =============================================================================

(def AbstractionLevel
  "Knowledge abstraction level (1-4)."
  [:int {:min 1 :max 4}])

;; =============================================================================
;; Memory Entry
;; =============================================================================

(def MemoryEntryId
  "Memory entry ID - timestamp-based identifier."
  [:string {:min 1}])

(def MemoryEntry
  "Complete memory entry schema."
  [:map
   [:id MemoryEntryId]
   [:type MemoryType]
   [:content :string]
   [:tags {:optional true} MemoryTags]
   [:duration {:optional true} MemoryDuration]
   [:project-id {:optional true} [:maybe :string]]
   [:created-at {:optional true} [:maybe inst?]]
   [:expires {:optional true} [:maybe :string]]
   [:content-hash {:optional true} [:maybe :string]]
   [:abstraction-level {:optional true} [:maybe AbstractionLevel]]
   [:kg-outgoing {:optional true} [:maybe [:vector :string]]]
   [:kg-incoming {:optional true} [:maybe [:vector :string]]]])

(def MemoryEntryMinimal
  "Minimal memory entry for creation - only required fields."
  [:map
   [:type MemoryType]
   [:content [:string {:min 1}]]])

(def MemoryMetadata
  "Memory entry metadata for lightweight queries."
  [:map
   [:id MemoryEntryId]
   [:type MemoryType]
   [:preview {:optional true} [:maybe :string]]
   [:tags {:optional true} MemoryTags]
   [:created {:optional true} [:maybe :string]]])

;; =============================================================================
;; Query Results
;; =============================================================================

(def MemoryQueryResult
  "Result from memory query - vector of entries."
  [:vector MemoryEntry])

(def MemoryMetadataResult
  "Result from metadata query - vector of metadata records."
  [:vector MemoryMetadata])

(def QueryEntriesOpts
  "Closed Malli schema for IMemoryStore.query-entries opts.

   Closed (`{:closed true}`) — every key the protocol contract honors is
   listed below; unknown keys fail validation. Backends adding new opts
   MUST update this schema, otherwise generators will not exercise them
   and the LSP property test will not pin them to the contract.

   Mirror of the docstring on hive-mcp.protocols.memory/query-entries."
  [:map {:closed true}
   [:type             {:optional true} [:maybe :string]]
   [:project-id       {:optional true} [:maybe :string]]
   [:project-ids      {:optional true} [:maybe [:vector :string]]]
   [:tags             {:optional true} [:vector :string]]
   [:exclude-tags     {:optional true} [:vector :string]]
   [:limit            {:optional true} [:int {:min 0}]]
   [:include-expired? {:optional true} :boolean]
   [:include-content? {:optional true} :boolean]
   [:output-fields    {:optional true} [:vector :string]]
   [:order-by         {:optional true}
    [:tuple :keyword [:enum :asc :desc]]]])

;; =============================================================================
;; Validators
;; =============================================================================

;; Compiled once: m/validate on a schema form rebuilds the validator per call.
(def ^:private memory-type? (m/validator MemoryType))
(def ^:private memory-duration? (m/validator MemoryDuration))
(def ^:private memory-entry? (m/validator MemoryEntry))
(def ^:private explain-memory-entry (m/explainer MemoryEntry))
(def ^:private explain-minimal-entry (m/explainer MemoryEntryMinimal))

(defn valid-type?
  "Check if type string is a valid MemoryType."
  [type-str]
  (memory-type? type-str))

(m/=> valid-type? [:=> [:cat :any] :boolean])

(defn valid-duration?
  "Check if duration string is a valid MemoryDuration."
  [duration-str]
  (memory-duration? duration-str))

(m/=> valid-duration? [:=> [:cat :any] :boolean])

(defn valid-entry?
  "Check if entry map is a valid MemoryEntry."
  [entry]
  (memory-entry? entry))

(m/=> valid-entry? [:=> [:cat :any] :boolean])

(defn explain-entry
  "Explain validation errors for a MemoryEntry."
  [entry]
  (explain-memory-entry entry))

(def Explanation
  "A malli explanation: the value, and one error per failing path."
  [:map [:value :any] [:errors [:sequential [:map [:path :any] [:in :any]]]]])

(m/=> explain-entry [:=> [:cat :any] [:maybe Explanation]])

;; =============================================================================
;; Schema Registry Entry
;; =============================================================================

(def registry
  "Schema registry entries for memory types."
  {:memory/type MemoryType
   :memory/duration MemoryDuration
   :memory/tag MemoryTag
   :memory/tags MemoryTags
   :memory/entry MemoryEntry
   :memory/entry-minimal MemoryEntryMinimal
   :memory/metadata MemoryMetadata
   :memory/abstraction-level AbstractionLevel
   :memory/project-scope ProjectScope
   :memory/query-entries-opts QueryEntriesOpts})

;; =============================================================================
;; Boundary Validation
;; =============================================================================

(defn validate-add-request
  "Validate an add-entry request at the IO boundary. Returns nil on success,
   or a map {:errors [...]} with humanized Malli errors on failure.
   Designed as opt-in guard for callers of vectordb.facade/index-memory-entry!."
  [entry]
  (let [explanation (explain-minimal-entry entry)]
    (when explanation
      {:errors (mapv (fn [{:keys [path value]}]
                       {:path path :value value})
                     (:errors explanation))})))

(def AddRequestErrors
  "validate-add-request's failure: one {:path :value} per failing path."
  [:map [:errors [:vector {:min 1} [:map [:path [:vector :any]] [:value :any]]]]])

(m/=> validate-add-request [:=> [:cat :any] [:maybe AddRequestErrors]])

(comment
  ;; Example usage

  (m/validate MemoryType "decision")
  ;; => true

  (m/validate MemoryDuration "long")
  ;; => true

  (m/validate MemoryEntry
              {:id "20260131-abc123"
               :type "decision"
               :content "Use Malli for all schema validation"
               :tags ["architecture" "tooling"]
               :duration "long"})
  ;; => true

  (m/validate MemoryEntryMinimal
              {:type "snippet"
               :content "(defn hello [] \"world\")"})
  ;; => true

  (m/explain MemoryEntry {:type "invalid" :content "test"})
  ;; => {:errors [...]}
  )