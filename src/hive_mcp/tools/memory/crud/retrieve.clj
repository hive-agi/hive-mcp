(ns hive-mcp.tools.memory.crud.retrieve
  "Retrieval operations for memory: get-full, batch-get, check-duplicate, update-tags."
  (:require [clojure.string :as str]
            [hive-mcp.tools.memory.core :refer [announce-update! settled-write with-entry-lock with-store write-refusal]]
            [hive-mcp.tools.memory.scope :as scope]
            [hive-mcp.tools.memory.format :as fmt]
            [hive-mcp.tools.core :as core :refer [mcp-json mcp-error]]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.knowledge-graph.edges :as kg-edges]
            [taoensso.timbre :as log]
            [hive-mcp.vectordb.resilience :refer [with-resilience]]
            [hive-mcp.tools.memory.crud.deferred :as deferred]
            [hive-mcp.tools.memory.crud.refusal :as refusal]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.extensions.delegate :as ext]
            [hive-mcp.extensions.registry :as ext-registry]
            [malli.core :as m]
            [hive-mcp.tools.memory.read-outcome :as read-outcome]
            [hive-mcp.tools.memory.card-boundary :as card]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- edge->json-map
  "Convert KG edge to JSON-safe map format."
  [edge]
  (cond-> {:id (:kg-edge/id edge)
           :from (:kg-edge/from edge)
           :to (:kg-edge/to edge)
           :relation (name (:kg-edge/relation edge))
           :confidence (:kg-edge/confidence edge)
           :scope (:kg-edge/scope edge)
           :created_by (:kg-edge/created-by edge)
           :created_at (str (:kg-edge/created-at edge))}
    (:kg-edge/last-verified edge) (assoc :last_verified (str (:kg-edge/last-verified edge)))
    (:kg-edge/source-type edge) (assoc :source_type (name (:kg-edge/source-type edge)))))

(defn- get-kg-edges-for-entry
  "Get KG edges for a memory entry, returning outgoing and incoming lists."
  [entry-id]
  (let [outgoing (kg-edges/get-edges-from entry-id)
        incoming (kg-edges/get-edges-to entry-id)]
    {:outgoing (mapv edge->json-map outgoing)
     :incoming (mapv edge->json-map incoming)}))

(defn- read-entry
  "The entry `id` as the store reads it, a deferred entry included. Answers nil
   when absent, or the store's failure map when it could not read."
  [store id]
  (or (deferred/lookup id)
      (with-resilience (mem-proto/get-entry store id))))

(defn- read-failed-response
  "The answer when `cause` stopped the read of `id`: an error that says the
   entry may still exist, never `Entry not found`."
  [id cause]
  (mcp-error (read-outcome/read-failure-message id cause)))

(def access-extension-key
  "Extension key a single-entry read is announced under. The host attaches no
   behaviour to it; an addon registers a handler to act on reads."
  :memory.entry/accessed)

(defn access-announcement
  "Pure: what a single-entry read of ENTRY announces. ACCESSING-PROJECT-ID is
   the project the reader resolved from DIRECTORY."
  [entry accessing-project-id directory]
  {:id                   (:id entry)
   :tags                 (vec (or (:tags entry) []))
   :entry-project-id     (:project-id entry)
   :accessing-project-id accessing-project-id
   :directory            directory})

(defn- announce-access!
  "Tell the extension registered as `access-extension-key`, if any, that ENTRY
   was read. Nothing is computed when no extension is registered. The host
   writes nothing here; a failing extension is logged and never fails the
   read."
  [entry directory]
  (when (ext-registry/get-extension access-extension-key)
    (try
      (let [directory (scope/effective-directory
                       {:directory directory :current (ctx/current-directory)})]
        (ext/delegate-or-noop access-extension-key nil
                              [(access-announcement
                                entry
                                (when directory (scope/get-current-project-id directory))
                                directory)]))
      (catch Exception e
        (log/warn e "memory.entry/accessed extension failed" (:id entry))
        nil))))

(defn handle-get-full
  "Get full content of a memory entry by ID with KG edges.
   Wraps the store read in `with-resilience` so a transient transport
   drop triggers the heal loop + retry before surfacing a not-found.

   A store that could not read is reported as a failed read, not as an entry
   or as not-found.

   An entry whose embed failed is answered from the durable reembed outbox
   and flagged :embedding_deferred; it cannot participate in semantic search
   until reembed drains its outbox record."
  [{:keys [id directory]}]
  (log/info "mcp-memory-get-full:" id)
  (with-store
    (let [store (mem-proto/get-store)
          entry (read-entry store id)]
      (if-let [cause (read-outcome/entry-read-failure entry)]
        (read-failed-response id cause)
        (if entry
          (let [_ (announce-access! entry directory)
                base-result (fmt/entry->json-alist entry)
                {:keys [outgoing incoming]}
                (try (get-kg-edges-for-entry id)
                     (catch Exception e
                       (log/warn "KG edge lookup failed for" id ":" (.getMessage e))
                       {:outgoing [] :incoming []}))
                result (cond-> base-result
                         (deferred/lookup id) (assoc :embedding_deferred true)
                         (seq outgoing) (assoc :kg_outgoing outgoing)
                         (seq incoming) (assoc :kg_incoming incoming))]
            (mcp-json result))
          (or (refusal/sealed-response id)
              (mcp-json {:error "Entry not found" :id id})))))))

(defn handle-get-metadata
  "Get a single entry by ID, projected to the metadata shape.

   Exists because `memory metadata` is otherwise an alias onto the QUERY path,
   whose handler cannot consume an :id — the param was silently dropped and the
   call degraded into an unfiltered in-scope scan. An id lookup must resolve the
   id or fail; it must never answer with an unrelated result set.

   A deferred entry (embed failed, still in the reembed outbox) resolves too.
   A store that could not read is reported as a failed read.

   Returns a ONE-ELEMENT array so the response keeps the metadata-listing shape."
  [{:keys [id]}]
  (log/info "mcp-memory-get-metadata:" id)
  (if (or (not (string? id)) (str/blank? id))
    (mcp-error "memory metadata: id must be a non-empty string")
    (with-store
      (let [entry (read-entry (mem-proto/get-store) id)]
        (if-let [cause (read-outcome/entry-read-failure entry)]
          (read-failed-response id cause)
          (if entry
            (mcp-json [(fmt/entry->metadata entry)])
            (or (refusal/sealed-response id)
                (mcp-error (str "Entry not found: " id)))))))))

(defn- in-kanban-store?
  "True when ID resolves in the dedicated :kanban store slot. Best-effort:
   an unregistered slot or a failing read answers false."
  [id]
  (boolean
   (when-let [store (get (mem-proto/registered-stores) :kanban)]
     (try (let [entry (mem-proto/get-entry store id)]
            (and (some? entry) (nil? (read-outcome/entry-read-failure entry))))
          (catch Throwable _ false)))))

(defn missing-payload
  "Pure: the :missing part of a batch-get answer. MISSING ids absent from
   memory; IN-KANBAN the subset the kanban store holds, reported with the
   command that reads them."
  [missing in-kanban]
  (let [in-kanban (filterv (set in-kanban) missing)
        absent    (filterv (complement (set in-kanban)) missing)]
    (cond-> {}
      (seq absent)    (assoc :missing absent)
      (seq in-kanban) (assoc :in_kanban in-kanban
                             :kanban_hint (str "These ids are kanban cards, not memory entries; "
                                               "read them with `project kanban get` (task_id=<id>).")))))

(defn handle-batch-get
  "Get multiple memory entries by IDs in a single call with KG edges.
   Each store read is wrapped in `with-resilience` so a dropped transport
   on one ID triggers heal-and-retry rather than poisoning the whole batch.
   Deferred entries (still in the reembed outbox) resolve too. A missing id
   the kanban store holds is reported under :in_kanban (`missing-payload`).
   An id the store could not read is reported under :unreadable with its
   cause, never as missing."
  [{:keys [ids]}]
  (if (or (nil? ids) (empty? ids))
    (mcp-error "ids is required (array of memory entry ID strings)")
    (with-store
      (let [store (mem-proto/get-store)
            results (mapv (fn [id]
                            (let [entry (read-entry store id)
                                  cause (read-outcome/entry-read-failure entry)]
                              (cond
                                cause {:unreadable cause :id id}
                                entry (let [base (fmt/entry->json-alist entry)
                                            {:keys [outgoing incoming]}
                                            (try (get-kg-edges-for-entry id)
                                                 (catch Exception e
                                                   (log/warn "KG edge lookup failed for" id ":" (.getMessage e))
                                                   {:outgoing [] :incoming []}))]
                                        (cond-> base
                                          (deferred/lookup id) (assoc :embedding_deferred true)
                                          (seq outgoing) (assoc :kg_outgoing outgoing)
                                          (seq incoming) (assoc :kg_incoming incoming)))
                                :else {:error "Entry not found" :id id})))
                          ids)
            unreadable (filterv :unreadable results)
            found   (filterv #(not (or (:error %) (:unreadable %))) results)
            {:keys [missing sealed]} (refusal/partition-missing (mapv :id (filterv :error results)))]
        (mcp-json (cond-> (merge {:entries found :count (count found)}
                                 (when (seq missing)
                                   (missing-payload missing (filterv in-kanban-store? missing))))
                    (seq sealed) (assoc :sealed sealed)
                    (seq unreadable) (assoc :unreadable (mapv (fn [{:keys [id unreadable]}]
                                                                {:id id :cause unreadable})
                                                              unreadable))))))))

(m/=> missing-payload [:=> [:cat [:sequential :string] [:sequential :string]] :map])

(defn handle-check-duplicate
  "Check if content already exists in memory.
   Wraps the store lookup in `with-resilience` so a transient transport
   drop yields a heal-and-retry rather than a false 'no duplicate' result.

   An omitted :directory resolves to the request's working directory, the
   same default `memory add` uses, via `scope/effective-directory`; it used
   to fall through as nil and search \"global\" (kanban
   20260728110541-3fa9f5f1)."
  [{:keys [type content directory]}]
  (let [directory (scope/effective-directory
                   {:directory directory :current (ctx/current-directory)})]
    (log/info "mcp-memory-check-duplicate:" type "directory:" directory)
    (with-store
      (let [store (mem-proto/get-store)
            project-id (scope/get-current-project-id directory)
            hash (mem-proto/content-hash content)
            existing (with-resilience
                       (mem-proto/find-duplicate store type hash {:project-id project-id}))]
        (mcp-json {:exists (some? existing)
                   :entry (when existing (fmt/entry->json-alist existing))
                   :content_hash hash})))))

(defn tag-update-plan
  "Pure: the tag vector a tags call writes, or an error string. `tags`
   REPLACES the set; `add_tags` and `remove_tags` edit the existing set (adds
   first, removes after, order kept, no duplicates). `tags` together with
   either edit is ambiguous and refused, and a call naming none of the three
   is refused: it used to write [] and read as a wipe."
  [existing-tags {:keys [tags add_tags remove_tags]}]
  (let [edit? (or (seq add_tags) (seq remove_tags))]
    (cond
      (and (some? tags) edit?)
      {:error "pass either tags (replace the whole set) or add_tags/remove_tags (edit it), not both"}

      (some? tags)
      {:tags (vec tags)}

      edit?
      (let [drop? (set remove_tags)]
        {:tags (->> (concat existing-tags add_tags)
                    (remove drop?)
                    distinct
                    vec)})

      :else
      {:error "memory tags needs tags (replace the set), add_tags or remove_tags; none given, nothing written. Read tags with memory metadata."})))

(m/=> tag-update-plan [:=> [:cat [:maybe [:sequential :any]] :map]
                       [:map [:tags {:optional true} [:vector :any]]
                        [:error {:optional true} :string]]])

(defn handle-update-tags
  "Change the tags of an existing memory entry and answer {id, tags} only.

   `tags` replaces the whole set; `add_tags` / `remove_tags` edit it. See
   `tag-update-plan`. Both the existence check and the tag-update write are
   wrapped in `with-resilience` so a dropped transport between them kicks the
   heal loop and retries once. A store that could not read writes nothing.
   The write is announced like an edit; one the store refused is an error and
   is not announced."
  [{:keys [id] :as params}]
  (log/info "mcp-memory-update-tags:" id "tags:" (:tags params))
  (with-store
    (with-entry-lock id
      (let [store    (mem-proto/get-store)
            existing (with-resilience (mem-proto/get-entry store id))]
        (if-let [cause (read-outcome/entry-read-failure existing)]
          (read-failed-response id cause)
          (if existing
            (let [{:keys [tags error]} (tag-update-plan (:tags existing) params)
                  error (or error (card/refusal existing {:tags tags}))]
              (if error
                (mcp-error error)
                (let [updated (settled-write
                               store id {:tags tags}
                               (with-resilience
                                 (mem-proto/update-entry! store id {:tags tags})))]
                  (if-let [refused (write-refusal "Tags" id updated)]
                    (mcp-error refused)
                    (do
                      (log/info "Updated tags for entry:" id)
                      (announce-update! id existing (assoc existing :tags tags) [:tags])
                      (mcp-json {:id id
                                 :tags (vec (or (:tags updated) tags))}))))))
            (or (refusal/sealed-response id)
                (mcp-json {:error "Entry not found" :id id}))))))))

;;; =============================================================================
;;; Contracts
;;; =============================================================================
;;
;; Every retrieval handler is a with-store boundary: params in, one MCP text
;; response out (mcp-json payload, or mcp-error on a refused param or a store
;; failure).

(m/=> handle-get-full [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> access-announcement
      [:=> [:cat :map [:maybe :string] [:maybe :string]]
       [:map [:id :any] [:tags [:vector :any]] [:entry-project-id :any]
        [:accessing-project-id [:maybe :string]] [:directory [:maybe :string]]]])

(m/=> announce-access! [:=> [:cat :map [:maybe :string]] :any])

(m/=> handle-get-metadata [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-batch-get [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-check-duplicate [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-update-tags [:=> [:cat [:maybe :map]] core/McpResponse])

(malli.core/=> in-kanban-store? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])
