(ns hive-mcp.knowledge-graph.edges.queries
  (:require [hive-mcp.knowledge-graph.connection :as conn]
            [malli.core :as m]
            [hive-mcp.knowledge-graph.edges.schema :as es]))

(declare get-edge get-edges-from get-edges-to get-edges-by-relation get-edges-by-scope find-edge find-edges-between pull-edge-batch get-all-edges get-all-edge-arcs count-edges)

(def ^:private edge-pull-pattern
  "Narrow pull pattern for edge rows.
   Enumerates every attribute callers of get-all-edges actually read, so we
   never fall back to `(pull ?e [*])` — that was the 4GB OOM trigger on 1.2M
   edges (noted 2026-04-23)."
  [:kg-edge/id
   :kg-edge/from
   :kg-edge/to
   :kg-edge/relation
   :kg-edge/scope
   :kg-edge/confidence
   :kg-edge/last-verified
   :kg-edge/created-at
   :kg-edge/source-type
   :kg-edge/created-by])

(def ^:const default-edge-batch-size
  "Edges pulled per batch in the streaming get-all-edges path.
   500 keeps per-batch allocations well under the OOM threshold
   even at 1.2M edges, while amortizing per-call overhead."
  500)

(defn get-edge
  "Get an edge by its ID.
   Returns the edge entity map or nil if not found."
  [edge-id]
  (when-let [eid (conn/entid [:kg-edge/id edge-id])]
    (conn/pull-entity '[*] eid)))

(defn get-edges-from
  "Query all outgoing edges from a source node.
   Optional scope filter limits to edges visible from that scope."
  ([from-node-id]
   (get-edges-from from-node-id nil))
  ([from-node-id scope]
   (let [base-query '[:find [(pull ?e [*]) ...]
                      :in $ ?from
                      :where [?e :kg-edge/from ?from]]
         scoped-query '[:find [(pull ?e [*]) ...]
                        :in $ ?from ?scope
                        :where
                        [?e :kg-edge/from ?from]
                        [?e :kg-edge/scope ?scope]]]
     (if scope
       (conn/query scoped-query from-node-id scope)
       (conn/query base-query from-node-id)))))

(defn get-edges-to
  "Query all incoming edges to a target node.
   Optional scope filter limits to edges visible from that scope."
  ([to-node-id]
   (get-edges-to to-node-id nil))
  ([to-node-id scope]
   (let [base-query '[:find [(pull ?e [*]) ...]
                      :in $ ?to
                      :where [?e :kg-edge/to ?to]]
         scoped-query '[:find [(pull ?e [*]) ...]
                        :in $ ?to ?scope
                        :where
                        [?e :kg-edge/to ?to]
                        [?e :kg-edge/scope ?scope]]]
     (if scope
       (conn/query scoped-query to-node-id scope)
       (conn/query base-query to-node-id)))))

(defn get-edges-by-relation
  "Query all edges of a specific relation type.
   Optional scope filter."
  ([relation]
   (get-edges-by-relation relation nil))
  ([relation scope]
   (let [base-query '[:find [(pull ?e [*]) ...]
                      :in $ ?rel
                      :where [?e :kg-edge/relation ?rel]]
         scoped-query '[:find [(pull ?e [*]) ...]
                        :in $ ?rel ?scope
                        :where
                        [?e :kg-edge/relation ?rel]
                        [?e :kg-edge/scope ?scope]]]
     (if scope
       (conn/query scoped-query relation scope)
       (conn/query base-query relation)))))

(defn get-edges-by-scope
  "Query all edges within a specific scope.
   Returns all edges that have the given scope.

   With {:limit n}: at most n edges, the first n by entity id. The scope's
   eids are read lazily from the :kg-edge/scope value index and only those n
   are pulled (narrow `edge-pull-pattern`), so the read touches O(n) datoms
   instead of materializing every edge of the scope."
  ([scope]
   (let [query '[:find [(pull ?e [*]) ...]
                 :in $ ?scope
                 :where
                 [?e :kg-edge/scope ?scope]]]
     (conn/query query scope)))
  ([scope {:keys [limit]}]
   (if (nil? limit)
     (get-edges-by-scope scope)
     (into []
           (comp (partition-all default-edge-batch-size)
                 (mapcat pull-edge-batch))
           (take limit (conn/eids-with-value :kg-edge/scope scope))))))

(defn find-edge
  "Find an edge between two nodes.
   Optional relation filter only returns edge if it matches.
   Returns the edge entity map or nil if not found."
  ([from-node-id to-node-id]
   (find-edge from-node-id to-node-id nil))
  ([from-node-id to-node-id relation]
   (let [base-query '[:find [(pull ?e [*]) ...]
                      :in $ ?from ?to
                      :where
                      [?e :kg-edge/from ?from]
                      [?e :kg-edge/to ?to]]
         relation-query '[:find [(pull ?e [*]) ...]
                          :in $ ?from ?to ?rel
                          :where
                          [?e :kg-edge/from ?from]
                          [?e :kg-edge/to ?to]
                          [?e :kg-edge/relation ?rel]]
         results (if relation
                   (conn/query relation-query from-node-id to-node-id relation)
                   (conn/query base-query from-node-id to-node-id))]
     (first results))))

(defn find-edges-between
  "Find all edges where both :from and :to are within the given node-id set.
   Single Datahike query + post-filter instead of O(n²) individual queries.
   Returns a vector of edge entity maps."
  [node-id-set]
  (if (< (count node-id-set) 2)
    []
    (let [query '[:find [(pull ?e [*]) ...]
                  :in $ [?node ...]
                  :where
                  [?e :kg-edge/from ?node]]
          ;; Query: all edges originating from any node in the set
          ;; Post-filter: :to must also be in the set
          candidates (conn/query query (vec node-id-set))]
      (filterv #(contains? node-id-set (:kg-edge/to %)) candidates))))

(def ^:private edge-batch-query
  ;; One read for a whole batch: `[?e :kg-edge/id]` keeps only eids that
  ;; still name an edge, `?e` in :find keeps one row per entity.
  (list :find '?e (list 'pull '?e edge-pull-pattern)
        :in '$ '[?e ...]
        :where '[?e :kg-edge/id]))

(defn pull-edge-batch
  "Pull `edge-pull-pattern` for a batch of entity IDs as ONE store read,
   answered in the order of `eids`. Drops eids that no longer name an edge
   (retracted between enumeration and pull) and strips :db/id so callers see
   the same shape as the old query path."
  [eids]
  (if (empty? eids)
    []
    (let [by-eid (into {} (map (fn [[e pulled]] [e (dissoc pulled :db/id)]))
                       (conn/query edge-batch-query (vec eids)))]
      (into [] (keep by-eid) eids))))

(defn edge-rows
  "Lazy seq of [eid edge] for every edge, ascending by entity id, each edge
   shaped like a `pull-edge-batch` row, read as one AEVT walk per
   `edge-pull-pattern` attribute from one snapshot. nil when the active
   engine has no AEVT walk; callers then pull per entity."
  []
  (conn/entity-rows :kg-edge/id edge-pull-pattern))

(m/=> edge-rows [:=> [:cat] [:maybe [:sequential [:tuple :int :map]]]])

(defn get-all-edges
  "Get all edges in the KG, streamed.

   On an engine with an AEVT walk (Datahike, DataScript) the edges come from
   `edge-rows`: one index walk per edge attribute, merge-joined on the entity
   id, from one snapshot. Elsewhere it enumerates :kg-edge/id and pulls
   `edge-pull-pattern` in batches of `:batch-size` entities. Either way no
   `(pull ?e [*])`, the OOM trigger on 1.2M edges.

   Returns a lazy sequence of edge maps with :kg-edge/* keys, ascending by
   entity id.

   Options:
     :batch-size - Edges pulled per batch on the pull path (default 500)

   Arities:
     (get-all-edges)                => all edges
     (get-all-edges scope)          => edges with :kg-edge/scope = scope
     (get-all-edges scope opts-map) => scope + options"
  ([]
   (get-all-edges nil nil))
  ([scope]
   (get-all-edges scope nil))
  ([scope {:keys [batch-size] :or {batch-size default-edge-batch-size}}]
   (let [all (if-let [rows (edge-rows)]
               (map second rows)
               (let [batch (max 1 (long batch-size))]
                 (mapcat pull-edge-batch
                         (partition-all batch (conn/eids-by-attr :kg-edge/id)))))]
     (if scope
       (filter #(= scope (:kg-edge/scope %)) all)
       all))))

(def ^:private edge-arc-query
  ;; ?e is in :find to keep one row per EDGE: :find returns a set, so two
  ;; distinct edges agreeing on all four projected values collapse into one
  ;; row without it (measured: 265k of 1.04M edges, 2026-09-07).
  '[:find ?e ?from ?to ?relation ?confidence
    :where
    [?e :kg-edge/from ?from]
    [?e :kg-edge/to ?to]
    [?e :kg-edge/relation ?relation]
    [(get-else $ ?e :kg-edge/confidence 1.0) ?confidence]])

(def ^:private scoped-edge-arc-query
  '[:find ?e ?from ?to ?relation ?confidence
    :in $ ?scope
    :where
    [?e :kg-edge/scope ?scope]
    [?e :kg-edge/from ?from]
    [?e :kg-edge/to ?to]
    [?e :kg-edge/relation ?relation]
    [(get-else $ ?e :kg-edge/confidence 1.0) ?confidence]])

(defn- row->arc
  [[_eid from to relation confidence]]
  {:from from :to to :relation relation :confidence confidence})

(defn get-all-edge-arcs
  "Get every edge as an ARC: {:from :to :relation :confidence}.

   One Datalog query joining the four arc attributes, in place of a narrow
   pull per edge. `:kg-edge/confidence` is optional and defaults to 1.0;
   the other three are required, and an edge missing any of them is absent
   from the result.

   Returns a vector of arc maps — realized, not lazy.

   Arities:
     (get-all-edge-arcs)       => all edges
     (get-all-edge-arcs scope) => edges with :kg-edge/scope = scope"
  ([]
   (get-all-edge-arcs nil))
  ([scope]
   (mapv row->arc
         (if scope
           (conn/query scoped-edge-arc-query scope)
           (conn/query edge-arc-query)))))

(defn get-oldest-verified-edges
  "The `limit` edges with the oldest :kg-edge/last-verified, oldest first
   (ties by entity id), optionally restricted to `scope`.

   Walks the last-verified value index (conn/attr-values-ascending, AVET -
   norm 010) and stops after `limit` hits, so it touches O(limit) entities
   for an unscoped read instead of pulling every edge and sorting in memory.
   With :scope it reads each candidate's scope until `limit` match.

   Same rows, same order as
     (take limit (sort-by last-verified (filter in-scope (get-all-edges))))
   for every edge that carries a last-verified datom. An edge with NO
   last-verified is not in the index and is not returned; `add-edge!` always
   stamps one (defaulting to creation time).

   Options:
     :scope - restrict to edges with this :kg-edge/scope
     :limit - cap on edges returned (nil = all, which walks the whole index)

   Returns a vector of edge maps shaped like `get-all-edges` rows."
  [& [{:keys [scope limit]}]]
  (let [eids     (map first (conn/attr-values-ascending :kg-edge/last-verified))
        in-scope (if scope
                   (filter #(= scope (:kg-edge/scope (conn/pull-entity [:kg-edge/scope] %))) eids)
                   eids)]
    (pull-edge-batch (cond->> in-scope limit (take limit)))))

(m/=> get-oldest-verified-edges
     [:=> [:cat [:? [:maybe [:map
                             [:scope {:optional true} [:maybe es/Scope]]
                             [:limit {:optional true} [:maybe nat-int?]]]]]]
      [:vector es/Edge]])

(defn count-edges
  "Count total edges, optionally filtered by scope.
   Uses aggregate query — does not load all edges into memory."
  ([]
   (count-edges nil))
  ([scope]
   (let [base-query '[:find (count ?e) .
                       :where [?e :kg-edge/id]]
         scoped-query '[:find (count ?e) .
                        :in $ ?scope
                        :where
                        [?e :kg-edge/id]
                        [?e :kg-edge/scope ?scope]]]
     (or (if scope
           (conn/query scoped-query scope)
           (conn/query base-query))
         0))))

(defn get-edges-since
  "Query edges created since a given instant. For session-scoped wrap harvest.

   Args:
     since-instant - java.time.Instant (session start time)

   Options:
     :scope - Filter by project scope
     :limit - Max edges to return (default 200)
     :exclude-relations - Set of relation keywords to skip (e.g. #{:co-accessed})

   Returns:
     Seq of edge maps sorted by created-at (chronological)"
  [since-instant & {:keys [scope limit exclude-relations]
                    :or {limit 200 exclude-relations #{:co-accessed}}}]
  (let [since-date (java.util.Date/from since-instant)
        base-query '[:find [(pull ?e [*]) ...]
                     :in $ ?since
                     :where
                     [?e :kg-edge/id]
                     [?e :kg-edge/created-at ?t]
                     [(<= ?since ?t)]]
        scoped-query '[:find [(pull ?e [*]) ...]
                       :in $ ?since ?scope
                       :where
                       [?e :kg-edge/id]
                       [?e :kg-edge/created-at ?t]
                       [(<= ?since ?t)]
                       [?e :kg-edge/scope ?scope]]
        raw (if scope
              (conn/query scoped-query since-date scope)
              (conn/query base-query since-date))
        filtered (cond->> raw
                   (seq exclude-relations)
                   (remove #(contains? exclude-relations
                                       (keyword (:kg-edge/relation %)))))]
    (->> filtered
         (sort-by :kg-edge/created-at)
         (take limit)
         (map #(dissoc % :db/id)))))

(m/=> get-edge [:=> [:cat :any] [:maybe es/Edge]])
(m/=> get-edges-from [:function [:=> [:cat [:maybe :string]] es/Edges] [:=> [:cat [:maybe :string] es/Scope] es/Edges]])
(m/=> get-edges-to [:function [:=> [:cat [:maybe :string]] es/Edges] [:=> [:cat [:maybe :string] es/Scope] es/Edges]])
(m/=> get-edges-by-relation [:function
                             [:=> [:cat es/Relation] es/Edges]
                             [:=> [:cat es/Relation es/Scope] es/Edges]])
(m/=> get-edges-by-scope [:function
                          [:=> [:cat :string] es/Edges]
                          [:=> [:cat :string [:maybe [:map [:limit {:optional true} [:maybe pos-int?]]]]]
                           es/Edges]])
(m/=> find-edge [:function
                 [:=> [:cat :string :string] [:maybe es/Edge]]
                 [:=> [:cat :string :string [:maybe es/Relation]] [:maybe es/Edge]]])
;; membership is tested with contains?, so the ids must be a set
(m/=> find-edges-between [:=> [:cat [:set :string]] [:vector es/Edge]])
(m/=> pull-edge-batch [:=> [:cat [:sequential :int]] [:vector es/Edge]])
(m/=> get-all-edges [:function
                     [:=> [:cat] es/Edges]
                     [:=> [:cat es/Scope] es/Edges]
                     [:=> [:cat es/Scope es/AllEdgesOpts] es/Edges]])
(m/=> get-all-edge-arcs [:function
                         [:=> [:cat] [:vector es/Arc]]
                         [:=> [:cat es/Scope] [:vector es/Arc]]])
(m/=> count-edges [:function
                   [:=> [:cat] es/Count]
                   [:=> [:cat es/Scope] es/Count]])
(m/=> get-edges-since [:=> [:cat es/Instant es/SinceOpts] es/Edges])