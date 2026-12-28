(ns hive-mcp.vectordb.kanban-facade
  "Backend-agnostic facade for kanban operations.

   Mirrors hive-mcp.vectordb.facade in surface but routes through the
   `:kanban` registry slot when the config toggle requests it. Decouples
   kanban from the milvus :default slot so list/move/get/delete/stats
   queries hit a dedicated qdrant collection (sub-10ms tag-filtered
   reads).

   Routing modes (config :memory :kanban-store):
     :default    — reads + writes go through (proto/get-store) :default;
                   identical to legacy behaviour. Backward-compatible
                   when no kanban-store key is set in config.
     :dual-read  — reads try :kanban first, fall back to :default on miss
                   or when the :kanban slot isn't registered. Writes go
                   to :kanban (primary) and best-effort mirror to
                   :default for soak before final cutover.
     :kanban     — reads + writes go only through :kanban. Asserts the
                   slot is registered.

   Surface kept minimal — only what the kanban codepath needs:
   `mode`, `active-key`, `available?`, `get-entry-by-id`, `query-entries`,
   `update-entry!`, `delete-entry!`, `add-entry!`. Embedding pipeline
   stays in hive-mcp.tools.memory.crud.write/handle-add (creates) — this
   facade only owns the read/update/delete hot path + a thin add-entry!
   for migration tooling."
  (:require [hive-dsl.result :refer [rescue]]
            [hive-mcp.config.core :as cfg-core]
            [hive-mcp.protocols.memory :as proto]
            [taoensso.timbre :as log]
            [hive-mcp.events.write-events :as write-events]
            [hive-spi.memory.contract :as contract]
            [malli.core :as m]
            [hive-mcp.vectordb.facade :as facade]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;;; ============================================================================
;;; Mode resolution (pure)
;;; ============================================================================

(defn mode
  "Current kanban-store routing mode. Pure read of the global config
   accessor; defaults to :default when config is unloaded or the
   :kanban-store key is absent."
  []
  (cfg-core/get-kanban-store-mode))

(def Mode
  "A kanban-store routing mode."
  [:enum :default :dual-read :kanban])

(m/=> mode [:=> [:cat] Mode])

(defn active-key
  "Registry slot the *write* side targets:
     :default → :default      (legacy / milvus)
     :kanban  → :kanban       (qdrant kanban collection)
     :dual-read → :kanban     (primary; mirror happens implicitly to :default)

   Used by the create path to thread `:store-key` into
   hive-mcp.tools.memory.crud.write/handle-add."
  []
  (case (mode)
    :default :default
    (:kanban :dual-read) :kanban))

(m/=> active-key [:=> [:cat] [:enum :default :kanban]])

(defn registered?
  "True iff the registry has an entry under `slot-kw`. Wraps
   protocols.memory/registered-stores so callers don't reach for the
   atom directly."
  [slot-kw]
  (some? (get (proto/registered-stores) slot-kw)))

(m/=> registered? [:=> [:cat :any] :boolean])

(defn available?
  "True iff the :kanban slot is currently registered. The kanban codepath
   uses this to decide whether to gate dual-read fallback or fail loud
   in :kanban mode at boot time."
  []
  (registered? :kanban))

(m/=> available? [:=> [:cat] :boolean])

;;; ============================================================================
;;; Store resolution (mode-aware)
;;; ============================================================================

(defn- mirror-write!
  "Best-effort mirror of a write op to the :default slot during
   :dual-read soak. Wraps the call in `rescue` so a milvus blip never
   breaks the primary :kanban write."
  [op-fn]
  (rescue nil (op-fn (proto/get-store))))

;;; ============================================================================
;;; CRUD — read path
;;; ============================================================================

;; Read-your-writes overlay. The vector backends behind the kanban slot are
;; read-after-write eventual: an entry read straight after `update-entry!` can
;; still carry the PRE-write :content/:tags. Every kanban verb is a
;; read-modify-write of the whole content map or tag vector, so a second verb
;; issued right after the first (update then retag, move then edit) rebuilt its
;; write from the stale entry and silently reverted the first one (status back
;; to old, added tags gone, while both calls reported ok). The facade therefore
;; remembers what it last wrote per id for `overlay-ttl-ms` and lays it over
;; what the store answers. Bounded by the TTL, so a write from another process
;; is only masked for that long.
(def ^:private overlay-ttl-ms 15000)

(defonce ^:private write-overlay (atom {}))

(defn- now-ms [] (System/currentTimeMillis))

(defn- remember-write!
  "Record the :content/:tags a write put in the store, and drop expired rows."
  [id updates]
  (let [t    (now-ms)
        kept (select-keys updates [:content :tags])
        stores (select-keys (proto/registered-stores) [:default :kanban])]
    (swap! write-overlay
           (fn [m]
             (let [live (into {} (filter (fn [[_ v]] (< (- t (:at v)) overlay-ttl-ms))) m)]
               (if (seq kept)
                 (update live id (fn [prev]
                                   (assoc (merge (when (= stores (:stores prev))
                                                   (dissoc prev :at :stores))
                                                 kept)
                                          :stores stores :at t)))
                 live))))))

(defn- forget-write! [id] (swap! write-overlay dissoc id))

(defn- overlay-entry
  "`entry` with the facade's own last write for its id laid over it."
  [id entry]
  (let [{:keys [at stores] :as w} (get @write-overlay id)]
    (if (and (map? entry) at
             (= stores (select-keys (proto/registered-stores) [:default :kanban]))
             (< (- (now-ms) at) overlay-ttl-ms))
      (merge entry (select-keys w [:content :tags]))
      entry)))

(defn get-entry-by-id
  "Read a kanban entry by id. In :kanban and :dual-read modes, falls back
   across the :kanban and :default stores so legacy entries in either slot
   stay retrievable. The facade's own recent writes are laid over the answer
   (see `write-overlay`) so a read straight after a write sees the write."
  [id]
  (overlay-entry
   id
   (case (mode)
     :default   (proto/get-entry (proto/get-store) id)
     :kanban    (or (rescue nil (proto/get-entry (proto/get-store :kanban) id))
                    (rescue nil (proto/get-entry (proto/get-store) id)))
     :dual-read (or (when (registered? :kanban)
                      (rescue nil (proto/get-entry (proto/get-store :kanban) id)))
                    (proto/get-entry (proto/get-store) id)))))

(m/=> get-entry-by-id [:=> [:cat [:maybe :string]] [:maybe facade/Entry]])

(defn query-entries
  "Query kanban entries with filtering. Mirrors hive-mcp.vectordb.facade
   surface (keyword-arg API for backward compat with the kanban codepath
   call sites). The :order-by opt is preserved end-to-end so
   per-backend post-fetch sort kicks in.

   :kanban and :dual-read both merge :kanban + :default result sets,
   de-duped by :id (kanban-first), so entries that exist in only one slot
   are not lost. Caller still applies its own kanban-tag predicate."
  [& {:keys [type project-id project-ids tags exclude-tags limit
             include-expired? include-content? output-fields order-by]
      :or   {limit 100 include-expired? false
             ;; Kanban downstream filters operate on content fields
             ;; (:status, :priority, :task-type predicate). Default
             ;; :include-content? true so qdrant doesn't strip the
             ;; payload — the carto-default of "metadata-only" was
             ;; the wrong cut for kanban hot-path queries.
             include-content? true}
      :as   _opts}]
  (let [opts-map (cond-> {:type             type
                          :project-id       project-id
                          :project-ids      project-ids
                          :tags             tags
                          :exclude-tags     exclude-tags
                          :limit            limit
                          :include-expired? include-expired?
                          :include-content? include-content?}
                   output-fields (assoc :output-fields output-fields)
                   order-by      (assoc :order-by order-by))
        merged-query
        (fn []
          (let [primary   (when (registered? :kanban)
                            (rescue nil
                              (vec (proto/query-entries
                                    (proto/get-store :kanban) opts-map))))
                fallback  (rescue nil
                            (vec (proto/query-entries
                                  (proto/get-store) opts-map)))
                seen      (volatile! #{})
                keep-once (fn [e]
                            (let [id (:id e)]
                              (when-not (contains? @seen id)
                                (vswap! seen conj id)
                                e)))
                merged    (vec (keep keep-once
                                     (concat (or primary [])
                                             (or fallback []))))]
            ;; Trim back to caller's :limit after dedupe — the merged
            ;; result can otherwise be 2x the cap.
            (if (and limit (> (count merged) limit))
              (vec (take limit merged))
              merged)))]
    (case (mode)
      :default   (proto/query-entries (proto/get-store) opts-map)
      :kanban    (merged-query)
      :dual-read (merged-query))))

;; :default mode passes the store's answer through (nil allowed); the merging
;; modes always answer a vector.
(m/=> query-entries [:=> [:cat facade/KwTail] [:maybe facade/Entries]])

;;; ============================================================================
;;; CRUD — write path
;;; ============================================================================

(defn- store-for-id
  "Store slot that actually holds `id` — prefer :kanban, else :default,
   else the active-key slot (new-entry path). Lets writes reach a legacy
   entry that lives only in the :default slot."
  [id]
  (cond
    (some? (rescue nil (proto/get-entry (proto/get-store :kanban) id)))
    (proto/get-store :kanban)
    (some? (rescue nil (proto/get-entry (proto/get-store) id)))
    (proto/get-store)
    :else (proto/get-store (active-key))))

(def ^:private kanban-tag
  "Every entry this facade writes is a kanban entry, whatever tags the
   caller's payload carried (a delete carries none)."
  "kanban")

(defn- announce!
  "Announce a kanban write through the kernel write-events vocabulary, the
   same seam the memory facade and crud paths use, so synchronous listeners
   (catchup block-cache :drop-tags #{\"kanban\"}) see it before the caller
   returns. The kanban tag is always present, and the memory-type is always
   \"kanban\": a board move must drop the kanban block only, never the catchup
   bundle (whose bucket types exclude kanban) nor the axiom cache. Never throws."
  [op payload]
  (rescue nil
    (write-events/notify! op (-> payload
                                 (assoc :memory-type kanban-tag)
                                 (update :tags #(vec (distinct (cons kanban-tag (map str %)))))
                                 (->> (into {} (remove (comp nil? val))))))))

(defn add-entry!
  "Index a kanban entry. Used by migration tooling — the create path
   stays on hive-mcp.tools.memory.crud.write/handle-add (which handles
   embedding + duplicate detection + KG edges, and announces its own
   :added write) and threads `:store-key` through to land in the same
   slot. Announces the write when the backend returned an id."
  [entry]
  (let [id (case (mode)
             :default   (proto/add-entry! (proto/get-store) entry)
             :kanban    (proto/add-entry! (proto/get-store :kanban) entry)
             :dual-read (let [primary (proto/add-entry! (proto/get-store :kanban) entry)]
                          (mirror-write! (fn [s] (proto/add-entry! s entry)))
                          primary))]
    (when (string? id)
      (announce! :added {:id          id
                         :memory-type (:type entry)
                         :tags        (:tags entry)
                         :project-id  (:project-id entry)}))
    id))

(m/=> add-entry! [:=> [:cat facade/EntryIn] facade/StoreAnswer])

(defn write-rejected?
  "True when a store's answer to a write means nothing landed: nil (unknown
   id, the hive-spi :absent answer) or a hive-spi failure map, i.e.
   `{:success? false ...}` (hive-qdrant) or `{:error <category> ...}`
   (hive-milvus). Any other answer, an id string, true, a `{:queued? true}`
   ack or a queued-op map, is an accepted write."
  [result]
  (or (nil? result)
      (contract/failure? result)))

(m/=> write-rejected? [:=> [:cat :any] :boolean])

(defn update-entry!
  "Soft-update a kanban entry (status retag, tag rewrite). In :dual-read,
   primary = :kanban, mirror best-effort to :default. Announces the write
   through write-events once the primary write returned, and remembers the
   written :content/:tags so the next `get-entry-by-id` reads its own write
   (see `write-overlay`). Only a write the store accepted is remembered: an
   unknown id answers nil (hive-spi contract :absent) and must not be served
   from the overlay as if it had landed. A `{:success? false}` failure map
   (see `write-rejected?`) is a refusal too, and is never remembered."
  [id updates]
  (let [result (case (mode)
                 :default   (proto/update-entry! (proto/get-store) id updates)
                 :kanban    (proto/update-entry! (store-for-id id) id updates)
                 :dual-read (let [primary (proto/update-entry! (proto/get-store :kanban) id updates)]
                              (mirror-write! (fn [s] (proto/update-entry! s id updates)))
                              primary))]
    (when-not (write-rejected? result) (remember-write! id updates))
    (announce! :updated {:id         id
                         :tags       (:tags updates)
                         :project-id (:project-id updates)
                         :fields     (vec (keys updates))})
    result))

(m/=> update-entry! [:=> [:cat :string [:map-of :keyword :any]] facade/StoreAnswer])

(defn delete-entry!
  "Hard-delete a kanban entry. In :dual-read, attempts both slots so
   the entry can't resurrect from the legacy slot during soak. Announces
   the write through write-events once the primary delete returned, and drops
   any remembered write so a deleted entry is not served from the overlay.
   A refused delete (a hive-spi failure map, see `write-rejected?`) removed
   nothing: it is neither announced nor forgotten, and the store's answer is
   returned unchanged."
  [id]
  (let [result (case (mode)
                 :default   (proto/delete-entry! (proto/get-store) id)
                 :kanban    (proto/delete-entry! (store-for-id id) id)
                 :dual-read (let [primary (proto/delete-entry! (proto/get-store :kanban) id)]
                              (mirror-write! (fn [s] (proto/delete-entry! s id)))
                              primary))]
    (when-not (write-rejected? result)
      (forget-write! id)
      (announce! :deleted {:id id}))
    result))

(m/=> delete-entry! [:=> [:cat :string] facade/StoreAnswer])

;;; ============================================================================
;;; Boot-time validation
;;; ============================================================================

(defn validate-mode!
  "Boot-time check: in :kanban mode the :kanban slot MUST be registered.
   In :dual-read it SHOULD be — log a loud warning if absent so the
   operator notices before flipping further. :default never warns.

   Returns {:mode <kw> :ok? bool :warning <str or nil>}. Never throws —
   the caller (system layer1) decides whether to abort startup or
   degrade to legacy routing."
  []
  (let [m  (mode)
        ok (case m
             :default   true
             :kanban    (available?)
             :dual-read true)
        warning (case m
                  :kanban    (when-not (available?)
                               (str "kanban-store mode is :kanban but the "
                                    ":kanban slot is unregistered — kanban "
                                    "ops will throw at the boundary. Check "
                                    "hive-qdrant-kanban manifest discovery."))
                  :dual-read (when-not (available?)
                               (str "kanban-store mode is :dual-read but the "
                                    ":kanban slot is unregistered — facade "
                                    "will silently fall back to :default."))
                  nil)]
    (when warning (log/warn warning {:mode m}))
    {:mode m :ok? ok :warning warning}))

(m/=> validate-mode!
      [:=> [:cat] [:map [:mode Mode] [:ok? :boolean] [:warning [:maybe :string]]]])
