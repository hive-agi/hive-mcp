(ns hive-mcp.tools.memory.crud.query
  "Query operations for memory with filtered retrieval and scope hierarchy."
  (:require [hive-mcp.tools.memory.core :refer [with-store]]
            [hive-mcp.tools.memory.scope :as scope]
            [hive-mcp.tools.memory.format :as fmt]
            [hive-mcp.tools.core
 :as
 core
 :refer
 [mcp-json mcp-error coerce-int! coerce-vec!]]
            [hive-mcp.memory.domain :as domain]
            [hive-dsl.adt :refer [adt-case]]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.knowledge-graph.edges :as kg-edges]
            [hive-mcp.knowledge-graph.scope :as kg-scope]
            [hive-mcp.context.request :as ctx]
            [taoensso.timbre :as log]
            [hive-mcp.vectordb.resilience :refer [with-resilience]]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-mcp.tools.memory.read-outcome :as read-outcome]
            [hive-mcp.tools.memory.duration :as dur]
            [hive-mcp.protocols.memory-read :as mread]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- apply-tag-filter
  "Filter entries by required tags."
  [tags entries]
  (if (seq tags)
    (filter (fn [entry]
              (let [entry-tags (set (:tags entry))]
                (every? #(contains? entry-tags %) tags)))
            entries)
    entries))

(defn- apply-duration-filter
  "Filter entries by duration. Stores answer :duration as a keyword or a
   string, the request carries a string; both sides compare by name."
  [duration entries]
  (if duration
    (let [want (name duration)]
      (filter #(some-> (:duration %) name (= want)) entries))
    entries))

(defn entry-after?
  "True iff the entry timestamp under `k` (:created or :updated) is strictly
   greater than `threshold` (ISO-8601 lexicographic compare, same contract as
   kanban filters/entry-after-ts?). Nil threshold matches every entry; a
   non-nil threshold with no entry timestamp excludes the entry."
  [entry k threshold]
  (or (nil? threshold)
      (let [ts (get entry k)]
        (boolean (and ts (pos? (compare (str ts) (str threshold))))))))

(def max-query-limit
  "Largest safe memory-query page before per-store over-fetch and backend timeouts.
   Narrow with temporal filters for larger audits."
  1000)

(defn- record-batch-co-access!
  "Record co-access pattern for batch query results (non-blocking)."
  [result-ids scope]
  (when (>= (count result-ids) 2)
    (future
      (try
        (kg-edges/record-co-access!
         result-ids
         {:scope scope :created-by "system:batch-recall"})
        (catch Exception e
          (log/debug "Co-access recording failed (non-fatal):" (.getMessage e)))))))

(defn apply-auto-scope-filter
  "Filter entries for auto-scope mode using hierarchical scope resolution."
  ([entries project-id]
   (apply-auto-scope-filter entries project-id false))
  ([entries project-id include-descendants?]
   (let [in-project? (and project-id (not= project-id "global"))
         scope-tags (cond-> (if include-descendants?
                              (kg-scope/full-hierarchy-scope-tags project-id)
                              (kg-scope/visible-scope-tags project-id))
                      in-project? (disj "scope:global"))
         visible-ids (cond-> (set (if include-descendants?
                                    (into (vec (kg-scope/visible-scopes project-id))
                                          (kg-scope/descendant-scopes project-id))
                                    (kg-scope/visible-scopes project-id)))
                       in-project? (disj "global"))]
     (filter (fn [entry]
               (let [tags (set (or (:tags entry) []))]
                 (or
                  (some tags scope-tags)
                  (contains? visible-ids (:project-id entry)))))
             entries))))

(defn- resolve-project-ids-for-db
  "Compute visible project-ids for DB-level filtering.
   Dispatches via ScopeFilter ADT."
  [sf include-descendants?]
  (domain/scope->project-ids sf include-descendants?))

(defn store-read-failure
  "The failure a store answered to a read, or nil when it answered rows.

   A row sequence (empty included) and nil are answers. Anything else is a
   store that could not look: a timed-out or partial read (hive-milvus
   `{:error :milvus/read-incomplete ...}`) or the resilience wrapper's
   `{:success? false ...}` failure value. Filtering such a map as rows drops
   every key and answers `[]`, which a caller cannot tell from a real empty
   result. Pure.
   An empty vector the memory port degraded from such a failure
   (`hive-mcp.protocols.memory-read/incomplete` metadata) is a failure too."
  [answer]
  (cond
    (and (sequential? answer) (mread/incomplete answer)) (mread/incomplete answer)
    (or (nil? answer) (sequential? answer))              nil
    :else                                                answer))

(defn- fetch-entries
  "Read entries from the IMemoryStore with an over-fetch factor, and answer
   a ReadOutcome (`read-outcome/classify`) carrying the :fetch-limit used.

   Temporal thresholds are pushed INTO the store query; `:order-by` asks for
   newest-first. Filters the store does not apply (duration, and the scope
   safety net) run after the fetch, so a query carrying a temporal threshold
   or a duration widens the window (min 200, cap `max-query-limit`). The
   handler reports a window the store filled, because matching rows past it
   are not seen.

   Wraps the IMemoryStore `query-entries` call in `with-resilience` so a
   dropped Milvus HTTP transport is recovered via the heal loop and the
   call retries once. A store that answers an error Result or a Failure map
   is classified as :failed or :incomplete, never iterated as entries; so is
   an empty vector the memory port degraded from such an answer
   (`store-read-failure` recovers the failure from its metadata)."
  [type project-ids-for-db tags limit-val include-descendants?
   & {:keys [exclude-tags created-after updated-after duration]}]
  (let [over-fetch-factor (if include-descendants? 4 3)
        base-limit        (* limit-val over-fetch-factor)
        fetch-limit       (if (or created-after updated-after duration)
                            (min max-query-limit (max 200 base-limit))
                            base-limit)
        raw               (with-resilience
                            (mem-proto/query-entries (mem-proto/get-store)
                                                     {:type type
                                                      :project-ids project-ids-for-db
                                                      :tags tags
                                                      :exclude-tags exclude-tags
                                                      :created-after created-after
                                                      :updated-after updated-after
                                                      :order-by [:created :desc]
                                                      :limit fetch-limit}))]
    (assoc (read-outcome/classify (or (store-read-failure raw) raw))
           :fetch-limit fetch-limit)))

(defn- apply-scope-filter
  "Apply in-memory scope filter as safety net.
   Dispatches via ScopeFilter ADT."
  [entries sf include-descendants?]
  (adt-case domain/ScopeFilter sf
            :scope/all     entries
            :scope/global  (let [scope-filter #{"scope:global"}]
                             (filter #(scope/matches-hierarchy-scopes? % scope-filter) entries))
            :scope/project (let [scope-filter (if include-descendants?
                                                (kg-scope/full-hierarchy-scope-tags (:project-id sf))
                                                (scope/derive-hierarchy-scope-filter sf))]
                             (if scope-filter
                               (filter #(scope/matches-hierarchy-scopes? % scope-filter) entries)
                               entries))
            :scope/auto    (apply-auto-scope-filter entries (:project-id sf) include-descendants?)))

(defn- apply-post-filters
  "Chain tag, duration, and temporal filters on scope-filtered entries,
   sort newest-first by :created, then cap at limit."
  [entries {:keys [tags duration created-after updated-after limit-val]}]
  (->> entries
       (apply-tag-filter tags)
       (apply-duration-filter duration)
       (filter #(entry-after? % :created created-after))
       (filter #(entry-after? % :updated updated-after))
       (sort-by (comp str :created) #(compare %2 %1))
       (take limit-val)))

(defn- format-query-results
  "Format results and record co-access pattern asynchronously. With no
   WARNINGS the answer is the plain vector of rows; with any, it is
   {:results rows :count n :warnings [..]} so a short or empty answer says why."
  ([results project-id metadata-only?]
   (format-query-results results project-id metadata-only? []))
  ([results project-id metadata-only? warnings]
   (record-batch-co-access! (mapv :id results) project-id)
   (let [rows (if metadata-only?
                (mapv fmt/entry->metadata results)
                (mapv fmt/entry->json-alist results))]
     (if (seq warnings)
       (mcp-json {:results rows :count (count rows) :warnings (vec warnings)})
       (mcp-json rows)))))

(defn- tag-encodes-scope?
  "True when a tag string explicitly anchors a scope (e.g. \"scope:project:topic:X\")."
  [tag]
  (and (string? tag)
       (clojure.string/starts-with? tag "scope:project:")))

(def project-id-tag-prefix
  "Prefix of a query tag that names an entry's :project-id field rather than
   a stored tag: `project-id:topic:microservices` matches entries whose
   :project-id is `topic:microservices`."
  "project-id:")

(defn split-project-id-tags
  "Partition query `tags` into stored-tag predicates and :project-id
   predicates. Returns {:tags [...] :project-ids [...]}; :project-ids holds
   the ids named by `project-id:<id>` tags (blank ids dropped), in order."
  [tags]
  (let [pid-tag?  #(and (string? %) (str/starts-with? % project-id-tag-prefix))
        ids       (into [] (comp (filter pid-tag?)
                                 (map #(subs % (count project-id-tag-prefix)))
                                 (remove str/blank?)
                                 (distinct))
                        tags)]
    {:tags        (into [] (remove pid-tag?) tags)
     :project-ids ids}))

(defn apply-project-id-filter
  "Keep entries whose :project-id is one of `project-ids`; an empty or nil
   `project-ids` keeps every entry."
  [project-ids entries]
  (if (seq project-ids)
    (let [wanted (set project-ids)]
      (filter #(contains? wanted (:project-id %)) entries))
    entries))

(defn- resolve-scope
  "Honor a caller-supplied :tags scope-predicate by skipping pwd auto-derivation.

   When `:scope` is unspecified AND any tag in `tags` encodes an explicit scope
   (e.g. `scope:project:topic:data-intensive`), the caller has already pinned
   the scope structurally — auto-deriving a competing pwd scope would silently
   AND-filter to zero results. In that case, fall through to `\"all\"` so the
   tag predicate becomes the sole scope filter.

   Otherwise pass scope through unchanged (nil → auto-derive via parse-scope)."
  [scope tags]
  (cond
    (some? scope)                       scope
    (some tag-encodes-scope? tags)      "all"
    :else                                nil))

(defn- unconstrained?
  "True when NOTHING narrows the result set: no type, no tags, no exclude-tags,
   no scope, no duration, no temporal threshold.

   Such a query has no predicate at all — the backend filter collapses to
   project-scope + not-expired and the `limit` default silently caps it at 20
   arbitrary rows. That is a noop default masquerading as an answer, so it is
   rejected rather than served. Any single narrowing predicate is enough to keep
   type-less browsing legal (tag-only, scope-only, and since-timestamp queries
   are supported paths)."
  [type tags exclude-tags scope duration created-after updated-after]
  (and (nil? type)
       (empty? tags)
       (empty? exclude-tags)
       (nil? scope)
       (nil? duration)
       (nil? created-after)
       (nil? updated-after)))

(defn query-directory
  "The directory a query resolves its project from. An explicit :directory
   wins; otherwise the request context's directory, then the caller-directory
   chain (bb-mcp's caller cwd, the server's working directory).

   The request context alone was nil on the MCP path, so an omitted
   directory resolved project \"global\" and `memory query type=tool-friction`
   answered [] although every report lives under its owner project."
  [directory]
  (scope/effective-directory
   {:directory directory
    :current   (or (ctx/current-directory)
                   (ctx/resolve-caller-directory nil))}))

(defn handle-query
  "Query project memory by type with scope, temporal, and verbosity filtering.
   `created_after` / `updated_after` are ISO-8601 strings — entries whose
   timestamp is strictly greater survive (pushed down to the store filter
   AND re-checked client-side). Results sort newest-first.
   A `project-id:<id>` tag matches the entry's :project-id field instead of a
   stored tag; with no explicit scope it replaces pwd auto-scoping.

   A failed or partial store read, rows dropped for a missing id, and a
   fetch window the store filled before the post-filters ran each add a
   :warnings line; the answer is then {:results :count :warnings}. A
   :duration outside `dur/duration-order` is refused, never answered [].
   A read the store could not answer at all (ReadOutcome :failed, see
   `store-read-failure`) is also marked :isError, so a caller that only
   looks at rows (the guard memory source) cannot take it for an empty
   result."
  [{:keys [type tags exclude_tags limit duration scope directory include_descendants verbosity query
           created_after updated_after]}]
  (let [directory (query-directory directory)
        include-descendants? (if (some? include_descendants)
                               (boolean include_descendants)
                               true)
        metadata-only? (not= verbosity "full")
        raw-tags     (coerce-vec! tags :tags [])
        {tags :tags pid-filter :project-ids} (split-project-id-tags raw-tags)
        exclude-tags (coerce-vec! exclude_tags :exclude_tags [])
        raw-scope    scope
        scope        (if (and (nil? scope) (seq pid-filter))
                       "all"
                       (resolve-scope scope tags))]
    (log/info "mcp-memory-query:" type "scope:" scope "directory:" directory
              "include_descendants:" include-descendants? "verbosity:" (or verbosity "metadata"))
    (try
      (cond
        (some? query)
        (mcp-error (str "memory query is structured filtering and does not accept :query text. "
                        "Use command=search with :query for semantic retrieval."))

        (unconstrained? type raw-tags exclude-tags raw-scope duration created_after updated_after)
        (mcp-error (str "memory query: no filter given. Provide :type "
                        "(or narrow with :tags / :exclude_tags / :scope / :duration / "
                        ":created_after / :updated_after) — an unfiltered query would "
                        "return an arbitrary slice of memory, not an answer."))

        (and (some? duration) (not (dur/valid-duration? (name duration))))
        (mcp-error (str "memory query :duration " (pr-str duration) " is not a duration; use one of "
                        (str/join ", " dur/duration-order) "."))

        :else
        (let [limit-val (coerce-int! limit :limit 20)]
          (if (or (neg? limit-val) (> limit-val max-query-limit))
            (mcp-error (str "memory query :limit must be between 0 and " max-query-limit
                            "; large backend reads can time out and masquerade as empty results. "
                            "Narrow with :created_after / :updated_after and use smaller pages."))
            (with-store
              (let [project-id  (scope/get-current-project-id directory)
                    sf          (domain/parse-scope scope project-id)
                    project-ids (if (seq pid-filter)
                                  pid-filter
                                  (resolve-project-ids-for-db sf include-descendants?))
                    outcome     (fetch-entries type project-ids tags limit-val include-descendants?
                                               :exclude-tags exclude-tags
                                               :created-after created_after
                                               :updated-after updated_after
                                               :duration duration)
                    {kept :rows dropped :dropped-null-ids} (read-outcome/kept-rows (:rows outcome))
                    filtered    (->> (apply-scope-filter kept sf include-descendants?)
                                     (apply-project-id-filter pid-filter))
                    results     (vec (apply-post-filters filtered
                                                         {:tags tags
                                                          :duration duration
                                                          :created-after created_after
                                                          :updated-after updated_after
                                                          :limit-val limit-val}))
                    window-full? (and (>= (count (:rows outcome)) (:fetch-limit outcome))
                                      (< (count results) limit-val))
                    warnings    (read-outcome/warnings outcome {:dropped-null-ids dropped
                                                                :window-full? window-full?
                                                                :fetch-limit (:fetch-limit outcome)})]
                (when (seq warnings)
                  (log/warn "mcp-memory-query answered with warnings:" warnings))
                (cond-> (format-query-results results project-id metadata-only? warnings)
                  (= :failed (:status outcome)) (assoc :isError true)))))))
      (catch clojure.lang.ExceptionInfo e
        (if (= :coercion-error (:type (ex-data e)))
          (mcp-error (.getMessage e))
          (throw e))))))

(defn handle-query-metadata
  "Backward-compatible alias: delegates to handle-query with verbosity=metadata."
  [params]
  (handle-query (assoc params :verbosity "metadata")))

(m/=> query-directory [:=> [:cat [:maybe :string]] [:maybe :string]])

;;; =============================================================================
;;; Contracts
;;; =============================================================================

(def ScopedEntry
  "An entry as the scope filter reads it: :tags and :project-id, both optional."
  [:map
   [:tags {:optional true} [:maybe [:sequential :string]]]
   [:project-id {:optional true} [:maybe :string]]])

(m/=> apply-project-id-filter
  [:=> [:cat [:maybe [:sequential :string]] [:sequential ScopedEntry]]
   [:sequential ScopedEntry]])

(m/=> split-project-id-tags
  [:=> [:cat [:maybe [:sequential :any]]]
   [:map [:tags [:vector :any]] [:project-ids [:vector :string]]]])

(m/=> entry-after? [:=> [:cat [:maybe :map] :keyword :any] :boolean])

(m/=> apply-auto-scope-filter
  [:function
   [:=> [:cat [:sequential ScopedEntry] [:maybe :string]] [:sequential ScopedEntry]]
   [:=> [:cat [:sequential ScopedEntry] [:maybe :string] :any] [:sequential ScopedEntry]]])

(m/=> handle-query [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-query-metadata [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> store-read-failure [:=> [:cat :any] [:maybe :any]])