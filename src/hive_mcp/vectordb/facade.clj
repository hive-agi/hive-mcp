(ns hive-mcp.vectordb.facade
  "Backend-agnostic facade for memory operations.

   Provides the same function signatures as hive-mcp.chroma.core but delegates
   to the active IMemoryStore backend via protocols.memory/get-store.

   External projects (lsp-mcp, hive-agent) should requiring-resolve symbols
   from this namespace instead of hive-mcp.chroma.* to stay backend-independent.

   Function signatures match the chroma API callers expect (keyword args where
   chroma used keyword args) so resolve-site swaps are zero-change for callers."
  (:require [hive-mcp.protocols.memory :as proto]
            [taoensso.timbre :as log] [hive-dsl.result :refer [rescue]]
            [hive-mcp.vectordb.resilience :refer [with-resilience]]
            [hive-mcp.memory.write-events :as write-events]
            [clojure.string :as str]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;;; ============================================================================
;;; CRUD Operations
;;; ============================================================================

(defn- require-entry-id
  "Accept only a persisted entry ID. A backend failure envelope must not
   masquerade as a successful write to callers that attach claims or KG edges."
  [result]
  (if (and (string? result) (not (str/blank? result)))
    result
    (throw (ex-info "Memory store did not return an entry ID"
                    {:error :vectordb/invalid-write-result :result result}))))

;;; ============================================================================
;;; Schemas (backend-free: the shapes the IMemoryStore port speaks)
;;; ============================================================================

(def EntryId
  "A persisted entry id."
  [:string {:min 1}])

(def EntryIn
  "An entry to index. The facade reads :type, :tags and :project-id to
   announce the write; the rest goes to the store as given."
  [:map
   [:type {:optional true} [:maybe [:or :string :keyword]]]
   [:tags {:optional true} [:maybe [:sequential :string]]]
   [:project-id {:optional true} [:maybe :string]]])

(def Entry
  "An entry a store answers. Open: each backend adds its own keys."
  [:map-of :keyword :any])

(def Entries
  "Entries a store answers to a query or search."
  [:sequential Entry])

(def StoreAnswer
  "What a store answers to a write: an id, true, a queue ack, an entry, a
   failure map, or nil (unknown id). The facade passes it through unchanged."
  [:maybe [:or :string :boolean [:map-of :any :any]]])

(def KwTail
  "A `& {:keys [...]}` tail: alternating keyword/value pairs or one map."
  [:alt [:cat] [:+ [:cat :keyword :any]] [:cat [:map-of :keyword :any]]])

(def Store
  "An IMemoryStore port value."
  (m/form (m/schema (-> (m/function-schemas)
                        (get-in ['hive-mcp.protocols.memory 'get-store :schema])
                        m/schema m/children first m/children last))))

(defn index-memory-entry!
  "Index a memory entry via the active backend. Returns entry ID.
   Announces the write through write-events when the backend returned an id.
   Throws when the backend returns a failure envelope, nil, or a non-ID value;
   callers must never treat an unpersisted entry as successfully indexed."
  [entry]
  (let [id (require-entry-id
             (with-resilience
               (proto/add-entry! (proto/get-store) entry)))]
    (write-events/notify! :added {:id id :memory-type (:type entry)
                                  :tags (:tags entry) :project-id (:project-id entry)})
    id))

;; Throws on a non-id store answer (see require-entry-id).
(m/=> index-memory-entry! [:=> [:cat EntryIn] EntryId])

(defn index-memory-entries!
  "Batch-index multiple memory entries via the active backend.
   Each entry is indexed through the store's add-entry! protocol method,
   which handles embedding and metadata persistence internally, and is
   announced through write-events when the backend returned an id.

   Arguments:
     entries - sequential collection of entry maps (same shape as index-memory-entry!)

   Returns:
     Vector of entry IDs (one per input entry, positionally matched).
     Entries that fail individually are logged and returned as nil in that position.
     Non-ID backend results (including failure envelopes) count as failures.

   Callers (e.g. cartography/scan.clj) should chunk large batches themselves
   to avoid holding the store lock for extended periods."
  [entries]
  (let [store (proto/get-store)]
    (mapv (fn [entry]
            (try
              (let [id (require-entry-id (with-resilience (proto/add-entry! store entry)))]
                (write-events/notify! :added {:id id :memory-type (:type entry)
                                              :tags (:tags entry) :project-id (:project-id entry)})
                id)
              (catch Exception e
                (log/warn "index-memory-entries!: entry failed:"
                          (:id entry) (ex-message e))
                nil)))
          entries)))

(m/=> index-memory-entries! [:=> [:cat [:sequential EntryIn]] [:vector [:maybe EntryId]]])

(defn get-entry-by-id
  "Get a memory entry by ID from the active backend."
  [id]
  (with-resilience
    (proto/get-entry (proto/get-store) id)))

(m/=> get-entry-by-id [:=> [:cat [:maybe :string]] [:maybe Entry]])

(defn- registered-stores-in-read-order
  []
  (let [stores    (proto/registered-stores)
        preferred [:default :kanban]
        preferred? (set preferred)]
    (concat
      (keep (fn [slot]
              (when-let [store (get stores slot)]
                [slot store]))
            preferred)
      (->> stores
           (remove (comp preferred? key))
           (sort-by (comp str key))))))

(defn get-entry-any-store
  "Get a memory entry by ID, probing every registered store."
  [id]
  (some (fn [[slot store]]
          (try
            (with-resilience
              (proto/get-entry store id))
            (catch Exception e
              (log/warn "get-entry-any-store: store read failed:"
                        slot (ex-message e))
              nil)))
        (registered-stores-in-read-order)))

(m/=> get-entry-any-store [:=> [:cat [:maybe :string]] [:maybe Entry]])

(defn get-entries-by-ids
  "Batch-fetch memory entries by IDs from the active backend.

   Uses IMemoryStoreBatch/get-entries (single RPC) when the store supports
   it — the catchup enrichment hot path. Stores without batch support fall
   back to N per-item get-entry calls.

   Returns a vector of entry maps (missing IDs omitted). Order is not
   guaranteed; callers index by :id."
  [ids]
  (let [ids (vec (distinct (remove nil? ids)))]
    (when (seq ids)
      (let [store (proto/get-store)]
        (if (proto/batch-store? store)
          (with-resilience (vec (proto/get-entries store ids)))
          (vec (keep #(rescue nil (with-resilience (proto/get-entry store %))) ids)))))))

;; nil when no non-nil id was asked for.
(m/=> get-entries-by-ids
      [:=> [:cat [:maybe [:or [:sequential [:maybe :string]] [:set [:maybe :string]]]]]
       [:maybe [:vector Entry]]])

(defn query-entries
  "Query memory entries with filtering.
   Accepts keyword args for backward compat with chroma API.
   :output-fields — optional seq of field-name strings for projection
   (e.g. [\"id\" \"type\" \"tags\"]), passed through to the store backend."
  [& {:keys [type project-id project-ids tags exclude-tags limit
             include-expired? output-fields]
      :or {limit 100 include-expired? false}}]
  (with-resilience
    (proto/query-entries (proto/get-store)
                         (cond-> {:type             type
                                  :project-id       project-id
                                  :project-ids      project-ids
                                  :tags             tags
                                  :exclude-tags     exclude-tags
                                  :limit            limit
                                  :include-expired? include-expired?}
                           output-fields (assoc :output-fields output-fields)))))

(m/=> query-entries [:=> [:cat KwTail] [:maybe Entries]])

(defn find-duplicate
  "Find entry with matching content-hash in the given type.
   Accepts keyword args for backward compat with chroma API."
  [type content-hash & {:keys [project-id]}]
  (with-resilience
    (proto/find-duplicate (proto/get-store) type content-hash
                          {:project-id project-id})))

(m/=> find-duplicate
      [:=> [:cat [:maybe [:or :string :keyword]] [:maybe :string] KwTail] [:maybe Entry]])

;;; ============================================================================
;;; Semantic Search
;;; ============================================================================

(defn search-similar
  "Semantic similarity search via the active backend.
   Accepts keyword args for backward compat with chroma API."
  [query-text & {:keys [limit type project-ids exclude-tags]
                 :or {limit 10}}]
  (with-resilience
    (proto/search-similar (proto/get-store) query-text
                          {:limit        limit
                           :type         type
                           :project-ids  project-ids
                           :exclude-tags exclude-tags})))

(m/=> search-similar [:=> [:cat [:maybe :string] KwTail] [:maybe Entries]])

;;; ============================================================================
;;; Mutation Operations
;;; ============================================================================

(defn update-entry!
  "Update an existing entry's attributes via the active backend and announce
   the write through write-events."
  [id updates]
  (let [result (with-resilience
                 (proto/update-entry! (proto/get-store) id updates))]
    (write-events/notify! :updated {:id id :fields (vec (keys updates))})
    result))

(m/=> update-entry! [:=> [:cat :string [:map-of :keyword :any]] StoreAnswer])

(defn delete-entry!
  "Delete an entry from the active backend and announce the write through
   write-events."
  [id]
  (let [result (with-resilience
                 (proto/delete-entry! (proto/get-store) id))]
    (write-events/notify! :deleted {:id id})
    result))

(m/=> delete-entry! [:=> [:cat :string] StoreAnswer])

;;; ============================================================================
;;; Utilities
;;; ============================================================================

(defn content-hash
  "Compute SHA-256 hash of content for deduplication.
   Pure function — delegates to protocols.memory/content-hash."
  [content]
  (proto/content-hash content))

;; SHA-256 hex. nil hashes like any other value (it is normalized to a string).
(m/=> content-hash
      [:=> [:cat :any]
       [:re {:gen/fmap (fn [n] (format "%064x" (biginteger n))) :gen/schema [:int {:min 0}]}
        #"^[0-9a-f]{64}$"]])

(defn generate-id
  "Generate a unique timestamped ID for memory entries.
   Delegates to protocols.memory/generate-id."
  []
  (proto/generate-id))

(m/=> generate-id
      [:=> [:cat]
       [:re {:gen/fmap (fn [n] (format "20260101%06d-%08x" (mod n 1000000) n))
             :gen/schema [:int {:min 0 :max 2147483647}]}
        #"^\d{14}-[0-9a-f]{8}$"]])

(defn get-embedding-provider
  "Get the current embedding provider.
   Delegates to chroma.embeddings/get-embedding-provider (embedding
   config is backend-independent — lives outside IMemoryStore)."
  []
  (when-let [f (rescue nil (requiring-resolve 'hive-mcp.embeddings.active/get-embedding-provider))]
    (f)))

;; The embedding provider port, or nil when none is configured or the
;; embeddings namespace is absent.
(m/=> get-embedding-provider
      [:=> [:cat]
       [:maybe [:fn {:gen/schema :nil :gen/fmap (fn [_] nil)} some?]]])

(defn embedding-configured?
  "Check if an embedding provider is configured and available.
   Delegates to chroma.embeddings/embedding-configured? (embedding
   config is backend-independent — lives outside IMemoryStore)."
  []
  (when-let [f (rescue nil (requiring-resolve 'hive-mcp.embeddings.active/embedding-configured?))]
    (f)))

;; nil only when the embeddings namespace cannot be resolved.
(m/=> embedding-configured? [:=> [:cat] [:maybe :boolean]])

(defn cleanup-expired!
  "Delete expired entries via the active backend."
  []
  (with-resilience
    (proto/cleanup-expired! (proto/get-store))))

;; Whatever the backend reports (a count, or a map of counts).
(m/=> cleanup-expired! [:=> [:cat] [:maybe [:or :int [:map-of :any :any]]]])

(defn get-store
  "Return the active memory store from the registry.
   Thin facade over hive-mcp.protocols.memory/get-store.

   0-arity: returns the :default store, throws if none registered.
   1-arity: returns the store registered under `key`, throws if absent.

   Callers (hive-knowledge init.clj, provenance/core.clj) prefer this
   facade over the protocols ns so the boundary seam stays single-source."
  ([] (proto/get-store))
  ([key] (proto/get-store key)))

;; Throws when the slot holds no store.
(m/=> get-store
      [:function
       [:=> [:cat] Store]
       [:=> [:cat :keyword] Store]])

(defn available?
  "Check if a memory store backend is configured and ready."
  []
  (proto/store-set?))

(m/=> available? [:=> [:cat] :boolean])
