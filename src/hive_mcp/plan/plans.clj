(ns hive-mcp.plan.plans
  "Chroma vector database integration for plan memory entries.

   Plan memory entries benefit from larger embedding models.
   They get their own Chroma collection backed by OpenRouter
   embeddings (4096 dims, ~8K+ context).

   Architecture:
   ```
   hive-mcp-memory  -> Ollama (768 dims, ~1500 char, free)
                        Stores: ALL types except plans (notes, decisions, snippets, etc.)
   hive-mcp-plans   -> OpenRouter (4096 dims, ~8K+ context, cheap)
                        Stores: plans ONLY
   hive-mcp-presets -> OpenRouter (4096 dims, already working)
   ```

   Collection Schema:
     id: memory entry ID (timestamp-based, same as hive-mcp-memory)
     content: full entry text (can be 1000-5000+ chars)
     metadata:
       - type: 'plan'
       - tags: comma-separated tags
       - project-id: project scope
       - duration: TTL category
       - expires: ISO timestamp
       - content-hash: SHA256 of content
       - steps-count: number of plan steps
       - decision-id: linked decision entry ID (optional)
       - wave-count: number of wave dispatches planned (optional)
       - plan-status: draft | active | completed | superseded
       - abstraction-level: always 4 (Intent level)

   Usage:
     ;; Index a plan
     (index-plan! {:type \"plan\" :content \"...\" :tags [...] :project-id \"hive-mcp\"})

     ;; Semantic search
     (search-plans \"authentication refactoring\" :limit 3)

     ;; Get specific plan
     (get-plan \"20260206110839-4b3dadd6\")

     ;; Query plans by project
     (query-plans :project-id \"hive-mcp\" :limit 10)"
  (:require [hive-mcp.dns.result :as result]
            [hive-weave.safe :as ws]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-spi.embeddings.ports :as embed]
            [hive-mcp.protocols.vector :as vp]
            [hive-mcp.embeddings.active :as active]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private collection-name
  "The plan index collection.

   NOT `hive-mcp-plans`: that collection was migrated from Chroma with the
   memory schema (top-level status columns, no `metadata` column), while the
   vector-store port writes one JSON `metadata` column. Reusing the name made
   every index write fail against a collection the adapter could resolve but
   not insert into. `-index` is a fresh port-native collection; the old one is
   left untouched as the backup of the records it holds."
  "hive-mcp-plan-index")

(def high-abstraction-types
  "Memory types routed to OpenRouter-backed plans collection.
   Plans are long-form content that benefits from larger embedding
   models (4096 dims vs Ollama's 768 dims).
   Only plans route here — everything else (decisions, notes, etc.) → Ollama."
  #{"plan"})

(defn high-abstraction-type?
  "Returns true if the memory type should use the OpenRouter-backed plans collection."
  [type]
  (contains? high-abstraction-types type))

(def plan-statuses
  "Plan statuses in lifecycle order.

   `draft -> active -> completed` is the happy path, walked one step at a time:
   `active` is set by plan-to-kanban (the work is now dispatched) and
   `completed` by the plan itself being finished. `superseded` is terminal and
   reachable from any non-terminal state (a plan replaced before it finished).
   Both `completed` and `superseded` are therefore sinks, which is what makes
   `completed -> active` a refusal rather than a reopen: nothing in the machine
   owns a backwards edge."
  ["draft" "active" "completed" "superseded"])

(def ^:private valid-plan-statuses
  "Valid plan-status values, as a set for membership tests."
  (set plan-statuses))

(defn plan-status?
  "True when STATUS is one of the four plan statuses."
  [status]
  (contains? valid-plan-statuses status))

(def TransitionResult
  "What `transition-status` answers: the verdict, the edge it judged, and a
   sentence a caller can hand straight back to an LLM."
  [:map
   [:ok? :boolean]
   [:from [:string {:gen/elements ["draft" "active" "completed" "superseded"]}]]
   ;; nil when TO was not a status at all (an unknown request, echoed back).
   [:to [:maybe [:string {:gen/elements ["draft" "active" "completed" "superseded" nil]}]]]
   [:reason [:enum :noop :advanced :completed :superseded :invalid-status :illegal-transition]]
   [:message [:string {:min 1}]]])

(def ^:private allowed-transitions
  "The forward edges of the machine. `superseded` is handled separately because
   it is reachable from every non-terminal state."
  #{["draft" "active"] ["active" "completed"]})

(defn- transition-message [from to reason]
  (case reason
    :noop (str "plan is already " to)
    :advanced (str from " -> " to)
    :completed (str "plan completed (" from " -> completed)")
    :superseded (str "plan superseded (" from " -> superseded)")
    :invalid-status (str "unknown plan status: " (pr-str to)
                         "; valid: " (str/join ", " plan-statuses))
    :illegal-transition (str "refused: " from " -> " to
                             " is not an edge of the plan machine"
                             (when (= to "active")
                               " (completed and superseded are terminal)"))))

(defn transition-status
  "Pure: judge a plan status transition FROM -> TO.

   The machine is `draft -> active -> completed`, plus anything -> `superseded`
   (a plan can be replaced before or after it finished). Re-applying the
   current status is a NOOP and succeeds — the verbs are idempotent, so
   completing twice is one completion, not an error. Everything else is
   refused, including `completed -> active` (active is not a reopen edge).

   FROM is the stored status; a plan that carries none is a `draft`, which is
   what the index and the write path both default it to. Returns a
   TransitionResult: `:ok? false` is a refusal, never a throw, so callers can
   answer it as an MCP error with `:message` intact."
  [from to]
  (let [from (if (contains? valid-plan-statuses from) from "draft")
        reason (cond
                 (not (contains? valid-plan-statuses to)) :invalid-status
                 (= from to) :noop
                 (= to "superseded") :superseded
                 (contains? allowed-transitions [from to]) (if (= to "completed") :completed :advanced)
                 :else :illegal-transition)
        ok? (contains? #{:noop :advanced :completed :superseded} reason)]
    {:ok? ok?
     :from from
     :to to
     :reason reason
     :message (transition-message from to reason)}))

(m/=> plan-status? [:=> [:cat :any] :boolean])
(m/=> transition-status [:=> [:cat [:maybe :string] :any] TransitionResult])

(defonce ^:private collection-cache (atom nil))

(defn- try-get-existing-collection
  "Try to get existing collection. Returns nil on failure."
  []
  (result/rescue nil
                 (vp/-get-collection (vp/require-store) collection-name)))

(defn- delete-collection!
  "Delete the plans collection. Returns true on success."
  []
  (result/rescue false
                 (when-let [coll (try-get-existing-collection)]
                   (vp/-delete-collection (vp/require-store) coll)
                   (Thread/sleep 50))
                 true))

(defn- create-collection-with-dimension
  "Create a new collection with the given dimension.
   Returns fresh collection reference to avoid stale cache issues."
  [dim]
  ;; Verify collection doesn't exist before creating
  (when-let [_stale (try-get-existing-collection)]
    (log/warn "Stale plans collection found after delete, forcing re-delete")
    (delete-collection!))
  ;; Create the collection
  (vp/-create-collection (vp/require-store)
                         collection-name
                         {:metadata {:dimension dim
                                     :created-by "hive-mcp"
                                     :purpose "plan-memory-entries"}})
  ;; Get fresh reference
  (Thread/sleep 50)
  (or (try-get-existing-collection)
      (throw (ex-info "Failed to get plans collection after creation"
                      {:collection collection-name :dimension dim}))))

(defn- cache-and-return-collection!
  "Cache `coll` under the plans collection cache, log the action,
   and return `coll`. Used by both the dimension-mismatch recreate
   branch and the fresh-create branch of `get-or-create-collection`
   to DRY up the common tail (cache + log + return)."
  [coll required-dim action]
  (reset! collection-cache coll)
  (log/info (case action
              :recreated "Recreated plans collection:"
              :created   "Created plans collection:"
              "Cached plans collection:")
            collection-name "dimension:" required-dim)
  coll)

(defn- get-or-create-collection
  "Get existing plans collection or create new one.

   Flex Embedding Dimensions:
   If the existing collection's dimension doesn't match the current provider,
   the collection is automatically recreated with the correct dimension.
   This handles provider switches (e.g., Ollama 768 -> OpenRouter 4096).

   COLLECTION-AWARE: Uses chroma/get-provider-for to get the provider
   configured specifically for this collection (if any), falling back
   to global provider."
  []
  (if-let [coll @collection-cache]
    coll
    (let [provider (active/get-provider-for collection-name)]
      (when-not provider
        (throw (ex-info "Embedding provider not configured for plans collection."
                        {:type :no-embedding-provider
                         :collection collection-name})))
      (let [required-dim (embed/embedding-dimension provider)
            existing (try-get-existing-collection)]
        (if existing
          ;; Check dimension match
          (let [existing-dim (get-in existing [:metadata :dimension])]
            (if (= existing-dim required-dim)
              ;; Dimension matches - reuse existing collection
              (do
                (reset! collection-cache existing)
                (log/info "Using existing plans collection:" collection-name "dimension:" existing-dim)
                existing)
              ;; Dimension mismatch - recreate collection!
              (do
                (log/warn "Plans embedding dimension changed:" existing-dim "->" required-dim ". Recreating collection.")
                (delete-collection!)
                (reset! collection-cache nil)
                (cache-and-return-collection!
                  (create-collection-with-dimension required-dim)
                  required-dim
                  :recreated))))
          ;; No existing collection - create new
          (cache-and-return-collection!
            (create-collection-with-dimension required-dim)
            required-dim
            :created))))))

(defn reset-collection-cache!
  "Reset the collection cache. For testing."
  []
  (reset! collection-cache nil))

(defn- entry-to-document
  "Convert plan entry to searchable document string.
   Includes structured metadata header for better semantic search."
  [{:keys [type content tags project-id plan-status steps-count decision-id]}]
  (let [entry-type (or (some-> type name) "plan")
        label (str "Plan Entry [" (or plan-status "draft") "]")]
    (str label "\n"
         "Type: " entry-type "\n"
         "Project: " (or project-id "unknown") "\n"
         (when steps-count (str "Steps: " steps-count "\n"))
         (when decision-id (str "Decision: " decision-id "\n"))
         "Tags: " (if (sequential? tags) (str/join ", " tags) (or tags "")) "\n\n"
         content)))

(defn count-plan-steps
  "Heuristic to count steps in plan content.
   Looks for numbered lists, ## Step headers, etc.
   Public — used by tools/memory/crud/write to enrich plan-type entries
   when the IMemoryStore add-entry! path stores `:steps-count` metadata."
  [content]
  (when content
    (let [numbered (count (re-seq #"(?m)^\s*\d+[\.\)]\s+" content))
          step-headers (count (re-seq #"(?m)^#+\s*[Ss]tep\s+\d+" content))
          ;; EDN plans carry no numbered lines; their steps are :id entries.
          edn-steps (count (re-seq #":id\s+\"step-" content))]
      (max numbered step-headers edn-steps))))

(defn- extract-entry-metadata
  "Extract metadata from plan entry map.
   Returns metadata map suitable for Chroma storage."
  [{:keys [type content tags project-id duration expires content-hash
           steps-count decision-id wave-count plan-status
           abstraction-level knowledge-gaps agent-id]}]
  (let [entry-type (or (some-> type name) "plan")
        is-plan? (= entry-type "plan")
        auto-steps (when is-plan? (or steps-count (count-plan-steps content)))]
    (cond-> {:type entry-type
             :tags (if (sequential? tags) (str/join "," tags) (or tags ""))
             :project-id (or project-id "")
             :duration (or duration "long")
             :expires (or expires "")
             :content-hash (or content-hash "")
             :abstraction-level (or abstraction-level 4)}
      is-plan?          (assoc :plan-status (or plan-status "draft"))
      auto-steps        (assoc :steps-count (str auto-steps))
      decision-id       (assoc :decision-id decision-id)
      wave-count        (assoc :wave-count (str wave-count))
      agent-id          (assoc :agent-id agent-id)
      knowledge-gaps    (assoc :knowledge-gaps
                               (if (sequential? knowledge-gaps)
                                 (str/join "|" knowledge-gaps)
                                 (or knowledge-gaps ""))))))

(defn index-plan!
  "Index a plan entry in the plans collection.

   Entry map keys:
     :type       - 'plan' (default: 'plan')
     :content    - Full entry text (can be 1000-5000+ chars)
     :tags       - Vector of tag strings
     :project-id - Project scope
     :duration   - TTL category (default: 'long')
     :expires    - ISO timestamp for expiration
     :content-hash - SHA256 of content
     :steps-count  - Number of plan steps (auto-detected if nil, plan only)
     :decision-id  - Linked decision entry ID (optional)
     :wave-count   - Number of wave dispatches planned (optional, plan only)
     :plan-status  - draft | active | completed | superseded (plan only)
     :id           - Pre-generated ID (optional, auto-generated if nil)

   Returns: entry ID string on success.

   COLLECTION-AWARE: Uses collection-specific embedding provider."
  [{:keys [id type] :as entry}]
  (let [coll (get-or-create-collection)
        provider (active/get-provider-for collection-name)
        entry-id (or id (let [ts (java.time.LocalDateTime/now)
                              fmt (java.time.format.DateTimeFormatter/ofPattern "yyyyMMddHHmmss")]
                          (str (.format ts fmt) "-" (subs (str (java.util.UUID/randomUUID)) 0 8))))
        doc-text (entry-to-document entry)
        embedding (embed/embed-text provider doc-text)
        metadata (extract-entry-metadata entry)]
    (vp/-add (vp/require-store) coll
             [{:id entry-id
               :embedding embedding
               :document doc-text
               :metadata metadata}]
             {:upsert? true})
    (log/info "Indexed" (or type "plan") "in plans collection:" entry-id
              (when (:plan-status metadata) (str "status:" (:plan-status metadata)))
              (when (:steps-count metadata) (str "steps:" (:steps-count metadata))))
    entry-id))

(defn search-plans
  "Search plan entries using semantic similarity.

   Options:
     :limit       - Max results (default: 5)
     :project-id  - Filter by project
     :type        - Filter by type (default: 'plan')
     :plan-status - Filter by status (draft, active, completed, superseded)

   COLLECTION-AWARE: Uses collection-specific embedding provider.

   Returns seq of {:id, :type, :tags, :project-id, :plan-status, :distance, :preview}"
  [query-text & {:keys [limit project-id type plan-status] :or {limit 5}}]
  (let [coll (get-or-create-collection)
        provider (active/get-provider-for collection-name)
        query-embedding (embed/embed-text provider query-text)
        where-clause (cond-> nil
                       type (assoc :type type)
                       project-id (assoc :project-id project-id)
                       plan-status (assoc :plan-status plan-status))
        results (vp/-query (vp/require-store) coll query-embedding
                           {:n-results limit
                            :where where-clause})]
    (log/debug "Plan search for:" (subs query-text 0 (min 50 (count query-text)))
               "found:" (count results))
    (mapv (fn [{:keys [id document metadata distance]}]
            {:id id
             :type (get metadata :type "plan")
             :tags (when-let [t (get metadata :tags)]
                     (when (not= t "")
                       (str/split t #",")))
             :project-id (get metadata :project-id)
             :plan-status (get metadata :plan-status)
             :steps-count (when-let [s (get metadata :steps-count)]
                            (when (not= s "") (parse-long s)))
             :decision-id (get metadata :decision-id)
             :distance distance
             :preview (when document
                        (subs document 0 (min 300 (count document))))})
          results)))

(defn get-plan
  "Get a specific plan by ID from the plans collection.
   Returns full plan map or nil if not found."
  [plan-id]
  (result/rescue nil
                 (let [coll (get-or-create-collection)
                       results (vp/-get (vp/require-store) coll
                                        {:ids [plan-id]
                                         :include #{:documents :metadatas}})]
                   (when-let [{:keys [id document metadata]} (first results)]
                     {:id id
                      :type (get metadata :type "plan")
                      :content document
                      :tags (when-let [t (get metadata :tags)]
                              (when (not= t "")
                                (str/split t #",")))
                      :project-id (get metadata :project-id)
                      :duration (get metadata :duration)
                      :expires (get metadata :expires)
                      :plan-status (get metadata :plan-status)
                      :steps-count (when-let [s (get metadata :steps-count)]
                                     (when (not= s "") (parse-long s)))
                      :decision-id (get metadata :decision-id)
                      :wave-count (when-let [w (get metadata :wave-count)]
                                    (when (not= w "") (parse-long w)))
                      :abstraction-level (when-let [a (get metadata :abstraction-level)]
                                           (if (string? a) (parse-long a) a))
                      :content-hash (get metadata :content-hash)}))))

(defn query-plans
  "Query plan entries with metadata filtering.

   Options:
     :project-id  - Filter by project
     :type        - Filter by type (default: 'plan')
     :plan-status - Filter by status
     :limit       - Max results (default: 20)
     :tags        - Filter by tags (entries must contain ALL tags)

   Returns seq of entry maps (without full content for efficiency)."
  [& {:keys [project-id type plan-status limit tags] :or {limit 20}}]
  (result/rescue []
                 (let [coll (get-or-create-collection)
                       where-clause (cond-> {}
                                      type (assoc :type type)
                                      project-id (assoc :project-id project-id)
                                      plan-status (assoc :plan-status plan-status))
                       ;; The port's `where` is a post-filter over an
                       ;; arbitrary vendor-ordered page, so asking for exactly
                       ;; LIMIT rows can return none after filtering. Read a
                       ;; wide page and take LIMIT after the filter.
                       results (vp/-get (vp/require-store) coll
                                        {:where where-clause
                                         :include #{:metadatas :documents}
                                         :limit (max limit 1000)})]
                   (->> results
                        (map (fn [{:keys [id metadata document]}]
                               {:id id
                                :type (get metadata :type "plan")
                                :tags (when-let [t (get metadata :tags)]
                                        (when (not= t "")
                                          (str/split t #",")))
                                :project-id (get metadata :project-id)
                                :plan-status (get metadata :plan-status)
                                :steps-count (when-let [s (get metadata :steps-count)]
                                               (when (not= s "") (parse-long s)))
                                :decision-id (get metadata :decision-id)
                                :duration (get metadata :duration)
                                :preview (when document
                                           (subs document 0 (min 200 (count document))))}))
           ;; Tag filter runs in memory: the backend's `where` is equality over
           ;; metadata and cannot match a substring inside the joined tag string.
                        (filter (fn [entry]
                                  (if (seq tags)
                                    (let [entry-tags (set (:tags entry))]
                                      (every? #(contains? entry-tags %) tags))
                                    true)))
                        (take limit)
                        (vec)))))

(defn update-plan-status!
  "Update the status of a plan.
   Valid statuses: draft, active, completed, superseded."
  [plan-id new-status]
  (when-not (contains? valid-plan-statuses new-status)
    (throw (ex-info (str "Invalid plan status: " new-status
                         ". Valid: " (str/join ", " valid-plan-statuses))
                    {:type :invalid-plan-status
                     :status new-status})))
  ;; Re-index the whole row rather than sending a metadata-only update: the
  ;; Milvus adapter's update is an upsert of the record it is given, so a
  ;; partial record would ship an empty document and vector. `index-plan!`
  ;; re-embeds the same document and replaces the row by id.
  (result/rescue nil
                 (when-let [plan (get-plan plan-id)]
                   (index-plan! (assoc plan :plan-status new-status))
                   (log/info "Updated plan status:" plan-id "->" new-status)
                   plan-id)))

(defn delete-plan!
  "Delete a plan from the plans collection."
  [plan-id]
  (let [coll (get-or-create-collection)]
    (vp/-delete (vp/require-store) coll {:ids [plan-id]})
    (log/debug "Deleted plan:" plan-id)
    plan-id))

(defn status
  "Get plans collection integration status."
  []
  (let [base {:collection collection-name
              :chroma-configured? (active/embedding-configured?)}]
    (if (active/embedding-configured?)
      (let [plans (query-plans)
            rescue-err (some-> plans meta ::result/error)]
        (if rescue-err
          (assoc base :error (:message rescue-err))
          (assoc base
                 :count (count plans)
                 :statuses (frequencies (map :plan-status plans))
                 :projects (frequencies (map :project-id plans)))))
      base)))

(defn reindex-plans!
  "Re-index every entry in `entries` into the plan collection.

   Used after a collection-name/schema move, where the source of truth (the
   memory store) is intact but the index is not. Skips entries that are not
   type plan; returns {:indexed n :skipped n}. A failed entry is logged and
   counted as skipped rather than aborting the rest."
  [entries]
  (reduce (fn [acc {:keys [type] :as entry}]
            (if (= "plan" (some-> type name))
              (try
                (index-plan! entry)
                (update acc :indexed inc)
                (catch Throwable t
                  (log/warn "Plan reindex failed:" (:id entry) (ex-message t))
                  (update acc :skipped inc)))
              (update acc :skipped inc)))
          {:indexed 0 :skipped 0}
          entries))

(m/=> reindex-plans!
      [:=> [:cat [:sequential :map]]
       [:map [:indexed :int] [:skipped :int]]])

;; =============================================================================
;; Function Contracts (m16 coverage batch)
;; =============================================================================

;; IO boundary: these fns talk to the vector store and embedding provider.
;; Inputs permissive; outputs follow the docstrings.

(m/=> high-abstraction-type?
      [:=> [:cat :any]
       :boolean])

(m/=> reset-collection-cache!
      [:=> [:cat]
       :nil])

(m/=> count-plan-steps
      [:=> [:cat :any]
       [:maybe :int]])

(m/=> index-plan!
      [:=> [:cat :map]
       :string])

;; & {:keys ...} rest-arg arity: keyword options are splatted at call
;; sites ((f "q" :limit 5)), modeled as a trailing [:* :any] in one :cat.

(m/=> search-plans
      [:=> [:cat :string [:* :any]] [:vector :map]])

(m/=> get-plan
      [:=> [:cat :any]
       [:maybe :map]])

(m/=> query-plans
      [:=> [:cat [:* :any]] [:vector :map]])

(m/=> update-plan-status!
      [:=> [:cat :any :any]
       [:maybe :string]])

(m/=> delete-plan!
      [:=> [:cat :any]
       :any])

(m/=> status
      [:=> [:cat]
       :map])
