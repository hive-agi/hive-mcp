(ns hive-mcp.protocols.memory
  "IMemoryStore protocol family, re-exported from hive-spi.memory.ports.

   The protocols live in the hive-spi SPI leaf so storage backends implement
   them without compile-depending on hive-mcp. Every historical
   hive-mcp.protocols.memory/* name still resolves here: each protocol is a
   `def` alias of the ports protocol, each METHOD is a defn delegating to the
   ports var at call time. Predicates call `satisfies?` on the canonical ports
   vars, never on the local aliases.

   Registry (register-store!/get-store/set-store!) + id utils stay here."
  (:require [clojure.string]
            [hive-spi.memory.contract :as contract]
            [hive-spi.memory.ids :as ids]
            [hive-spi.memory.ports :as ports]
            [malli.core :as m]
            [hive-spi.memory.registry :as sreg]
            [hive-mcp.protocols.memory-read :as mread]
            [hive-mcp.resilience.swallow :as swallow]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;;; ============================================================================
;;; Protocol re-exports: each protocol a def alias, each METHOD a defn
;;; ============================================================================
;;;
;;; A `def` alias of a protocol method freezes the fn built at alias time; its
;;; dispatch cache never sees an impl `extend`ed after this ns loaded. A defn
;;; resolves the ports var per call. Memory 20260728135559-5c7368e6.

(def IMemoryStore ports/IMemoryStore)

(defn connect!
  "See `hive-spi.memory.ports/connect!`."
  [store config]
  (ports/connect! store config))

(defn disconnect!
  "See `hive-spi.memory.ports/disconnect!`."
  [store]
  (ports/disconnect! store))

(defn connected?
  "See `hive-spi.memory.ports/connected?`."
  [store]
  (ports/connected? store))

(defn health-check
  "See `hive-spi.memory.ports/health-check`."
  [store]
  (ports/health-check store))

(defn add-entry!
  "See `hive-spi.memory.ports/add-entry!`."
  [store entry]
  (ports/add-entry! store entry))

(defn get-entry
  "See `hive-spi.memory.ports/get-entry`."
  [store id]
  (ports/get-entry store id))

(defn update-entry!
  "See `hive-spi.memory.ports/update-entry!`."
  [store id updates]
  (ports/update-entry! store id updates))

(defn delete-entry!
  "See `hive-spi.memory.ports/delete-entry!`."
  [store id]
  (ports/delete-entry! store id))

(defn query-entries
  "See `hive-spi.memory.ports/query-entries`.
   A store error Result (e.g. :milvus/read-incomplete) answers as an empty
   vector marked incomplete (`hive-mcp.protocols.memory-read/read-answer`)."
  [store opts]
  (mread/read-answer :query-entries (ports/query-entries store opts)))

(defn search-similar
  "See `hive-spi.memory.ports/search-similar`.
   A store error Result (e.g. :milvus/read-incomplete) answers as an empty
   vector marked incomplete (`hive-mcp.protocols.memory-read/read-answer`)."
  [store query-text opts]
  (mread/read-answer :search-similar (ports/search-similar store query-text opts)))

(defn supports-semantic-search?
  "See `hive-spi.memory.ports/supports-semantic-search?`."
  [store]
  (ports/supports-semantic-search? store))

(defn cleanup-expired!
  "See `hive-spi.memory.ports/cleanup-expired!`."
  [store]
  (ports/cleanup-expired! store))

(defn entries-expiring-soon
  "See `hive-spi.memory.ports/entries-expiring-soon`."
  [store days opts]
  (ports/entries-expiring-soon store days opts))

(defn find-duplicate
  "See `hive-spi.memory.ports/find-duplicate`."
  [store entry-type content-hash opts]
  (ports/find-duplicate store entry-type content-hash opts))

(defn store-status
  "See `hive-spi.memory.ports/store-status`."
  [store]
  (ports/store-status store))

(defn reset-store!
  "See `hive-spi.memory.ports/reset-store!`."
  [store]
  (ports/reset-store! store))

;;; ============================================================================
;;; Store Registry (Multi-Store)
;;; ============================================================================
;;;
;;; The registry maps named keys to IMemoryStore instances. The :default slot
;;; backs all legacy callers of `(get-store)`. Additional slots can host
;;; independent stores (e.g. cartography-scoped backends) without disturbing
;;; existing code.

(def register-store!
  "Register `store` under `key` in the multi-store registry.
   Returns the registered store."
  sreg/register-store!)

(def unregister-store!
  "Remove the store at `key`. No-op if absent. Does NOT disconnect
   the underlying store; callers are responsible for lifecycle."
  sreg/unregister-store!)

(def registered-stores
  "Return the current registry map {key -> store}. Read-only snapshot."
  sreg/registered-stores)

(def reset-registry!
  "Clear all entries from the registry. Intended for tests.
   Does NOT disconnect underlying stores."
  sreg/reset-registry!)

(def get-store
  "Get a memory store from the registry.
   0-arity: return the :default store, throw if none registered.
   1-arity: return the store registered under `key`, throw if absent."
  sreg/get-store)

(def set-store!
  "Legacy single-store setter. Routes to the :default slot of the
   multi-store registry."
  sreg/set-store!)

(def store-set?
  "Check if a default memory store has been configured."
  sreg/store-set?)

(def StoreIds
  "The ids a batch read takes: any sequential or set of ids."
  [:maybe [:or [:sequential :any] [:set :any]]])

(def StoreEntries
  "What a batch read answers: a seq of entry maps, missing ids omitted."
  [:maybe [:sequential :map]])

(def ProjectionOpts
  "Options `get-entries-projected` reads; nil and a nil :output-fields mean no
   projection."
  [:maybe [:map [:output-fields {:optional true}
                 [:maybe [:or [:sequential [:or :string :keyword]]
                          [:set [:or :string :keyword]]]]]]])

(defn reset-active-store!
  "Disconnect the :default store and drop it from the registry. Leaves other
   registry entries untouched. Never deletes store data."
  []
  (when-let [store (:default (registered-stores))]
    (swallow/attempt-ex (disconnect! store)))
  (unregister-store! :default)
  nil)

(m/=> reset-active-store! [:=> [:cat] :nil])

;;; ============================================================================
;;; Lifecycle Convenience Functions
;;; ============================================================================

(def connect-active-store!
  "Connect the active store with the given config."
  sreg/connect-active-store!)

(defn active-store-healthy?
  "Check if the active store is connected and healthy. Returns nil when no
   store is registered, false when the health check throws."
  []
  (when (store-set?)
    ;; a vector box keeps a nil :healthy? distinct from a throw (false)
    (if-let [[healthy?] (swallow/attempt-ex [(:healthy? (health-check (get-store)))])]
      healthy?
      false)))

(m/=> active-store-healthy? [:=> [:cat] [:maybe :boolean]])

(defn active-store-status
  "Get comprehensive status of the active store: `store-status` merged with
   `health-check`. Returns nil when no store is registered."
  []
  (when (store-set?)
    (let [store (get-store)]
      (merge (store-status store)
             (try (health-check store)
                  (catch Exception e
                    {:healthy? false :errors [(.getMessage e)]}))))))

(m/=> active-store-status [:=> [:cat] [:maybe :map]])

;;; --- IMemoryStoreWithAnalytics ---

(def IMemoryStoreWithAnalytics ports/IMemoryStoreWithAnalytics)

(defn log-access!
  "See `hive-spi.memory.ports/log-access!`."
  [store id]
  (ports/log-access! store id))

(defn record-feedback!
  "See `hive-spi.memory.ports/record-feedback!`."
  [store id feedback]
  (ports/record-feedback! store id feedback))

(defn get-helpfulness-ratio
  "See `hive-spi.memory.ports/get-helpfulness-ratio`."
  [store id]
  (ports/get-helpfulness-ratio store id))

(defn analytics-store?
  "Check if the store supports analytics tracking."
  [store]
  (satisfies? ports/IMemoryStoreWithAnalytics store))

(m/=> analytics-store? [:=> [:cat :any] :boolean])

;;; --- IMemoryStoreBatch (batched reads) ---

(def IMemoryStoreBatch ports/IMemoryStoreBatch)

(defn get-entries
  "See `hive-spi.memory.ports/get-entries`.
   A store error Result answers as an empty vector marked incomplete
   (`hive-mcp.protocols.memory-read/read-answer`)."
  [store ids]
  (mread/read-answer :get-entries (ports/get-entries store ids)))

(defn batch-read-store?
  "Check if the store can fetch many entries in one backend round-trip."
  [store]
  (satisfies? ports/IMemoryStoreBatch store))

(m/=> batch-read-store? [:=> [:cat :any] :boolean])

;;; --- IMemoryStoreMetadataWrite (no-embed metadata writes) ---

(def IMemoryStoreMetadataWrite ports/IMemoryStoreMetadataWrite)

(defn update-metadata!
  "See `hive-spi.memory.ports/update-metadata!`."
  [store id updates]
  (ports/update-metadata! store id updates))

(defn metadata-write-store?
  "Check if the store supports the no-embed metadata write surface."
  [store]
  (satisfies? ports/IMemoryStoreMetadataWrite store))

(m/=> metadata-write-store? [:=> [:cat :any] :boolean])

;;; --- IMemoryStoreWithStaleness ---

(def IMemoryStoreWithStaleness ports/IMemoryStoreWithStaleness)

(defn update-staleness!
  "See `hive-spi.memory.ports/update-staleness!`."
  [store id staleness-opts]
  (ports/update-staleness! store id staleness-opts))

(defn get-stale-entries
  "See `hive-spi.memory.ports/get-stale-entries`."
  [store threshold opts]
  (ports/get-stale-entries store threshold opts))

(defn propagate-staleness!
  "See `hive-spi.memory.ports/propagate-staleness!`."
  [store source-id depth]
  (ports/propagate-staleness! store source-id depth))

(defn staleness-store?
  "Check if the store supports staleness tracking."
  [store]
  (satisfies? ports/IMemoryStoreWithStaleness store))

(m/=> staleness-store? [:=> [:cat :any] :boolean])

(defn batch-store?
  "Check if the store supports batched reads."
  [store]
  (satisfies? ports/IMemoryStoreBatch store))

(m/=> batch-store? [:=> [:cat :any] :boolean])

(defn get-entries-projected
  "Batch-fetch entries by IDs, then trim to `output-fields` when provided.
   Projection is applied client-side so all IMemoryStoreBatch impls benefit
   without needing per-backend changes. When `output-fields` is nil,
   returns full entries (backward compat).

   output-fields: seq of field-name strings (e.g. [\"id\" \"type\" \"tags\"])."
  ([store ids]
   (get-entries store ids))
  ([store ids {:keys [output-fields]}]
   (let [entries (get-entries store ids)]
     (if (seq output-fields)
       (let [ks (set (map keyword output-fields))]
         (mapv #(select-keys % ks) entries))
       entries))))

;; The store input is loose: protocol dispatch rejects a value that does not
;; extend IMemoryStoreBatch.
(m/=> get-entries-projected [:function
                             [:=> [:cat :any StoreIds] StoreEntries]
                             [:=> [:cat :any StoreIds ProjectionOpts] StoreEntries]])

;;; --- IMemoryStoreWithRouting (multi-container routing) ---

(def IMemoryStoreWithRouting ports/IMemoryStoreWithRouting)

(defn target-collection-for
  "See `hive-spi.memory.ports/target-collection-for`."
  [store entry]
  (ports/target-collection-for store entry))

(defn relocate-entry!
  "See `hive-spi.memory.ports/relocate-entry!`."
  [store id]
  (ports/relocate-entry! store id))

(defn routing-store?
  "Check if the store supports container-routing introspection + relocation."
  [store]
  (satisfies? ports/IMemoryStoreWithRouting store))

(m/=> routing-store? [:=> [:cat :any] :boolean])

;;; --- IMemoryStoreTemporal (bitemporal queries) ---

(def IMemoryStoreTemporal ports/IMemoryStoreTemporal)

(defn asof-entry
  "See `hive-spi.memory.ports/asof-entry`."
  [store id timestamp]
  (ports/asof-entry store id timestamp))

(defn history-entry
  "See `hive-spi.memory.ports/history-entry`."
  [store id]
  (ports/history-entry store id))

(defn asof-query
  "See `hive-spi.memory.ports/asof-query`."
  [store criteria timestamp]
  (ports/asof-query store criteria timestamp))

(defn between-query
  "See `hive-spi.memory.ports/between-query`."
  [store criteria t1 t2]
  (ports/between-query store criteria t1 t2))

(defn temporal-store?
  "Check if the store supports bitemporal queries."
  [store]
  (satisfies? ports/IMemoryStoreTemporal store))

(m/=> temporal-store? [:=> [:cat :any] :boolean])

;;; IMemoryStoreLiveness lives in its own ns to keep this file from
;;; needing reloads. See `hive-mcp.protocols.memory-liveness`.

;;; ============================================================================
;;; Utility Functions
;;; ============================================================================

(def content-hash
  "Compute SHA-256 hash of normalized content."
  ids/content-hash)

(def generate-id
  "Generate a unique timestamped ID for memory entries."
  ids/generate-id)

(def iso-timestamp
  "Return current ISO 8601 timestamp."
  ids/iso-timestamp)

(def MemoryStore
  "Any value satisfying the canonical hive-spi.memory.ports/IMemoryStore protocol."
  [:fn {:gen/schema :nil
        :gen/fmap (fn [_] ((requiring-resolve 'hive-spi.memory.stub/create-store)))}
   #(satisfies? ports/IMemoryStore %)])

(m/=> get-store [:function
                 [:=> [:cat] MemoryStore]
                 [:=> [:cat :keyword] MemoryStore]])

(m/=> store-set? [:=> [:cat] :boolean])

;;; ============================================================================
;;; Port-method re-export contracts
;;; ============================================================================
;;; Each re-export answers what the hive-spi.memory.ports docstring of the same
;;; method promises (executable as hive-spi.memory.conformance). The store
;;; input names the port it dispatches on; it generates the hive-spi reference
;;; stub, or a null implementation for the ports the stub does not extend.

(defn- store-of
  "A store schema: a value extending `port`, generated by `make`."
  [port make]
  [:fn {:gen/schema :nil :gen/fmap (fn [_] (make))} #(satisfies? port %)])

(defn- stub-store [] ((requiring-resolve 'hive-spi.memory.stub/create-store)))

(def ^:private AnalyticsStore (store-of ports/IMemoryStoreWithAnalytics stub-store))
(def ^:private MetadataStore (store-of ports/IMemoryStoreMetadataWrite stub-store))
(def ^:private StalenessStore (store-of ports/IMemoryStoreWithStaleness stub-store))
(def ^:private BatchStore (store-of ports/IMemoryStoreBatch stub-store))

(def ^:private RoutingStore
  (store-of ports/IMemoryStoreWithRouting
            #(reify ports/IMemoryStoreWithRouting
               (target-collection-for [_ _] nil)
               (relocate-entry! [_ id] {:moved? false :id id}))))

(def ^:private TemporalStore
  (store-of ports/IMemoryStoreTemporal
            #(reify ports/IMemoryStoreTemporal
               (asof-entry [_ _ _] nil)
               (history-entry [_ _] [])
               (asof-query [_ _ _] [])
               (between-query [_ _ _ _] []))))

(def ^:private EntryId :string)
(def ^:private Entries [:sequential :map])
(def ^:private AddResult [:and {:gen/schema contract/Id} contract/AddResult])
(def ^:private UpdateResult [:and {:gen/schema [:maybe [:map [:id contract/Id]]]} contract/UpdateResult])
(def ^:private DeleteResult [:and {:gen/schema [:= true]} contract/DeleteResult])

(m/=> connect! [:=> [:cat MemoryStore [:maybe :map]] [:map [:success? :boolean]]])
(m/=> disconnect! [:=> [:cat MemoryStore] :any])
(m/=> connected? [:=> [:cat MemoryStore] :boolean])
(m/=> health-check [:=> [:cat MemoryStore] [:map [:healthy? :boolean]]])
(m/=> add-entry! [:=> [:cat MemoryStore :map] AddResult])
(m/=> get-entry [:=> [:cat MemoryStore EntryId] [:maybe :map]])
(m/=> update-entry! [:=> [:cat MemoryStore EntryId :map] UpdateResult])
(m/=> delete-entry! [:=> [:cat MemoryStore EntryId] DeleteResult])
(m/=> query-entries [:=> [:cat MemoryStore [:maybe :map]] Entries])
(m/=> search-similar [:=> [:cat MemoryStore :string [:maybe :map]] Entries])
(m/=> supports-semantic-search? [:=> [:cat MemoryStore] :boolean])
(m/=> cleanup-expired! [:=> [:cat MemoryStore] [:map [:count :int] [:deleted-ids [:sequential :any]]]])
(m/=> entries-expiring-soon [:=> [:cat MemoryStore number? [:maybe :map]] Entries])
(m/=> find-duplicate [:=> [:cat MemoryStore [:maybe [:or :keyword :string]] [:maybe :string] [:maybe :map]]
                      [:maybe :map]])
(m/=> store-status [:=> [:cat MemoryStore] [:map [:backend :string]]])
(m/=> reset-store! [:=> [:cat MemoryStore] [:fn {:gen/elements [true]} boolean]])

(m/=> log-access! [:=> [:cat AnalyticsStore EntryId] :any])
(m/=> record-feedback! [:=> [:cat AnalyticsStore EntryId :any] :any])
(m/=> get-helpfulness-ratio [:=> [:cat AnalyticsStore EntryId] [:maybe [:or :map number?]]])
(m/=> get-entries [:=> [:cat BatchStore StoreIds] StoreEntries])
(m/=> update-metadata! [:=> [:cat MetadataStore EntryId :map] UpdateResult])
(m/=> update-staleness! [:=> [:cat StalenessStore EntryId :map] :any])
(m/=> get-stale-entries [:=> [:cat StalenessStore number? [:maybe :map]]
                         [:maybe [:or [:sequential :map] [:set :map]]]])
(m/=> propagate-staleness! [:=> [:cat StalenessStore EntryId :int] [:maybe :int]])
(m/=> target-collection-for [:=> [:cat RoutingStore :map] [:maybe :string]])
(m/=> relocate-entry! [:=> [:cat RoutingStore EntryId] [:map [:moved? :boolean]]])
(m/=> asof-entry [:=> [:cat TemporalStore EntryId :any] [:maybe :map]])
(m/=> history-entry [:=> [:cat TemporalStore EntryId] [:sequential [:tuple :any :any]]])
(m/=> asof-query [:=> [:cat TemporalStore [:maybe :map] :any] Entries])
(m/=> between-query [:=> [:cat TemporalStore [:maybe :map] :any :any] Entries])
