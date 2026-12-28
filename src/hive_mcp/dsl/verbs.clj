(ns hive-mcp.dsl.verbs
  "Compressed verb DSL for the Multi-tool batch engine.

   Maps short verb codes to {:tool :command} pairs, with parameter aliases
   for token-efficient batch composition. ~60% token reduction vs verbose JSON.

   Three layers of abstraction:
   1. parse-sentence  — single [verb params] → standard operation map
   2. parse-dsl       — vector of sentences → vector of operations
   3. compile-paragraph — sentences with $ref → batch ops with auto IDs + depends_on

   Usage:
     (parse-sentence [\"m+\" {\"c\" \"hello\" \"t\" \"note\"}])
     ;=> {:tool \"memory\" :command \"add\" :content \"hello\" :type \"note\"}

     (compile-paragraph [[\"m+\" {\"c\" \"hello\"}]
                          [\"k>\" {\"from\" \"$ref:$0.data.id\" \"to\" \"node-2\"
                                  \"relation\" \"implements\"}]])
     ;=> [{:id \"$0\" :tool \"memory\" :command \"add\" :content \"hello\"}
          {:id \"$1\" :tool \"kg\" :command \"edge\" :from \"$ref:$0.data.id\"
           :to \"node-2\" :relation \"implements\" :depends_on [\"$0\"]}]

   Design decision: 20260211212019-b8499942 (Multi DSL plan, Phase 2)"
  (:require [clojure.string :as str]
            [hive-mcp.dsl.param-domain :as pd]
            [hive-mcp.extensions.delegate :refer [delegate-or-noop]]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Extension Delegation Helper
;; =============================================================================

;; =============================================================================
;; Verb Table — 36 verbs covering all consolidated tools
;; =============================================================================
;;
;; Convention: first char = tool family, remaining char(s) = action.
;;   + create/add    ? query/status/list   @ get       / search
;;   > move/push     ! dispatch/action     # stats     ~ wrap
;;   < catchup       . complete            x kill      y/n approve/reject
;;   ^ traverse      * list-all

(def verb-table
  "Maps compressed verb codes to {:tool :command} pairs.
   36 verbs across 10 tool families."
  {;; Memory (m)
   "m+" {:tool "memory"   :command "add"}
   "m?" {:tool "memory"   :command "query"}
   "m@" {:tool "memory"   :command "get"}
   "m/" {:tool "memory"   :command "search"}
   "m="  {:tool "memory"  :command "edit"}
   "m#"  {:tool "memory"  :command "tags"}
   "m^"  {:tool "memory"  :command "promote"}
   "m_"  {:tool "memory"  :command "demote"}

   ;; Knowledge Graph (k)
   "k>" {:tool "kg"       :command "edge"}
   "k^" {:tool "kg"       :command "traverse"}
   "k!" {:tool "kg"       :command "impact"}
   "k#" {:tool "kg"       :command "stats"}

   ;; Agent (a)
   "a+" {:tool "agent"    :command "spawn"}
   "a?" {:tool "agent"    :command "status"}
   "a!" {:tool "agent"    :command "dispatch"}
   "ax" {:tool "agent"    :command "kill"}

   ;; Kanban (b — "board")
   "b+" {:tool "kanban"   :command "create"}
   "b>" {:tool "kanban"   :command "update"}
   "b?" {:tool "kanban"   :command "list"}
   "b#" {:tool "kanban"   :command "status"}
   "b-" {:tool "kanban"   :command "delete"}

   ;; Session (s)
   "s." {:tool "session"  :command "complete"}
   "s~" {:tool "session"  :command "wrap"}
   "s?" {:tool "session"  :command "whoami"}
   "s<" {:tool "session"  :command "catchup"}

   ;; Magit/Git (g)
   "g?" {:tool "magit"    :command "status"}
   "g+" {:tool "magit"    :command "stage"}
   "g!" {:tool "magit"    :command "commit"}
   "g>" {:tool "magit"    :command "push"}

   ;; Hivemind (h)
   "h!" {:tool "hivemind" :command "shout"}
   "h?" {:tool "hivemind" :command "ask"}

   ;; Preset (p)
   "p?" {:tool "preset"   :command "list"}
   "p@" {:tool "preset"   :command "get"}
   "p/" {:tool "preset"   :command "search"}

   ;; Config (c)
   "c?" {:tool "config"   :command "get"}
   "c!" {:tool "config"   :command "set"}
   "c*" {:tool "config"   :command "list"}})

(def verb-params
  "Param keys each verb's target handler honours, keyed by verb code, as the
   caller writes them (after alias expansion, before any id remap). A verb
   with an entry rejects every other key except `verb-meta-params`; a verb
   without one forwards its params unchecked."
  {"b?" #{:status :priority :tags :tag_match :query :fields :limit :offset
          :created_after :updated_after :scope :project_id :include_descendants}
   "b#" #{:scope :include_descendants}
   "m?" #{:type :tags :exclude_tags :scope :duration :limit :verbosity
          :include_descendants :created_after :updated_after}
   "m/" #{:query :type :scope :limit :exclude_tags :include_descendants :include_superseded}
   "m@" #{:id :ids}
   "p?" #{:verbosity}
   "p/" #{:query :limit :category}})

(def verb-meta-params
  "Keys any verb may carry: op routing, caller scope and explicit ordering."
  #{:tool :command :directory :_caller_cwd :depends_on})

(defn unknown-param-error
  "nil when VERB has no `verb-params` entry or accepts every key of the
   alias-expanded PARAMS; otherwise the per-op error map naming the keys it
   would have dropped."
  [verb params]
  (when-let [accepted (get verb-params verb)]
    (let [unknown (->> (keys params)
                       (remove #(or (contains? accepted %)
                                    (contains? verb-meta-params %)))
                       (sort-by str)
                       vec)]
      (when (seq unknown)
        {:error          (str "Unknown param(s) for " verb ": "
                              (str/join ", " (map name unknown)))
         :verb           verb
         :unknown-params unknown
         :accepted       accepted}))))

;; =============================================================================
;; Parameter Aliases — Short keys → full keywords
;; =============================================================================

(def param-aliases
  "Maps single-char (or short) parameter aliases to full keywords.
   Applied during sentence parsing to expand compressed params."
  {"c"   :content
   "t"   :type
   "#"   :tags
   "d"   :directory
   "q"   :query
   "n"   :name
   "id"  :id
   "p"   :prompt
   "f"   :files
   ;; k> edge: docs/examples use "rel"; map to the handler's :relation key.
   "rel" :relation
   ;; b+ idempotency-key: short alias so the verb stays terse.
   ;; Underscored long form is the canonical handler param shape;
   ;; both the alias and the snake-case name reach the same handler
   ;; param via memory-kanban/normalize-idempotency-key.
   "idk" :idempotency_key})

;; =============================================================================
;; Parameter Expansion
;; =============================================================================

(defn expand-param-key
  "Expand a parameter key using aliases.
   String keys check alias table first, then keywordize.
   Keyword keys check alias table via (name k), then pass through.
   Other types are coerced to keyword via str."
  [k]
  (cond
    (keyword? k) (get param-aliases (name k) k)
    (string? k)  (get param-aliases k (keyword k))
    :else        (keyword (str k))))

(defn expand-params
  "Expand all param aliases in a map. Returns map with full keyword keys.
   nil input returns nil. Empty map returns empty map."
  [params]
  (when params
    (reduce-kv (fn [m k v]
                 (assoc m (expand-param-key k) v))
               {}
               params)))

;; =============================================================================
;; $ref Collection (for auto depends_on in compile-paragraph)
;; =============================================================================

(defn ref-target
  "Extract the op-id from a $ref string. Returns nil if not a ref.
   \"$ref:$0.data.id\" => \"$0\"
   \"$ref:op-1\"       => \"op-1\"
   \"not-a-ref\"       => nil"
  [v]
  (when (and (string? v) (str/starts-with? v "$ref:"))
    (let [body    (subs v 5)
          dot-idx (str/index-of body ".")]
      (if dot-idx
        (subs body 0 dot-idx)
        body))))

(defn collect-refs
  "Collect all $ref op-id targets from an operation's param values.
   Walks maps and vectors recursively. Skips meta keys AND prose params
   (pd/prose-param-keys) — a `$ref:` inside prose is quotation, not a
   dependency. Returns a set of op-id strings."
  [op]
  (let [refs (volatile! #{})]
    (letfn [(walk [v]
              (cond
                (string? v)     (when-let [target (ref-target v)]
                                  (vswap! refs conj target))
                (map? v)        (run! walk (vals v))
                (sequential? v) (run! walk v)
                :else           nil))]
      (doseq [[_ v] (pd/ref-walkable-entries op)]
        (walk v)))
    @refs))

;; =============================================================================
;; Sentence Parsing
;; =============================================================================

(def entity-id-remaps
  "Verbs whose advertised `id` param is rewritten into a different handler
   shape, keyed by [tool command]. Every other verb keeps its `id`: the batch
   compiler moves it to `pd/entity-id-key` before assigning the op's \"$N\"
   label, and the executor hands it back to the handler as :id.

   Each entry is {:unless k :rewrite (fn [op id] op')}: skipped when the op
   already holds k; otherwise :rewrite receives the op without :id."
  {["kanban" "update"] {:unless  :task_id
                        :rewrite (fn [op id] (assoc op :task_id id))}
   ["kanban" "delete"] {:unless  :task_id
                        :rewrite (fn [op id] (assoc op :task_id id))}
   ["memory" "get"]    {:unless  :ids
                        :rewrite (fn [op id]
                                   (assoc op
                                          :command "batch-get"
                                          :ids (if (sequential? id) (vec id) [id])))}})

(defn parse-sentence
  "Parse a DSL sentence [verb params-map] into a standard operation map.
   Resolves verb code to {:tool :command}, expands parameter aliases.

   A verb listed in `verb-params` rejects any expanded param outside its set
   (and `verb-meta-params`), checked before the id remap below, so a typo or
   an unsupported filter is an error rather than a silently widened result.

   For verbs listed in `entity-id-remaps` the advertised `id` param is moved
   to the key the handler reads (b> update / b- delete -> :task_id, m@ get ->
   batch-get :ids) and the op-local :id is freed so the batch compiler can
   assign its \"$N\" ref id.

   Returns expanded operation map, or {:error \"...\" :verb verb} for an
   unknown verb or unknown params (the latter adds :unknown-params and
   :accepted).

   Examples:
     (parse-sentence [\"m+\" {\"c\" \"hello\" \"t\" \"note\"}])
     ;=> {:tool \"memory\" :command \"add\" :content \"hello\" :type \"note\"}

     (parse-sentence [\"b>\" {\"id\" \"20260101-abcd\" \"new_status\" \"done\"}])
     ;=> {:tool \"kanban\" :command \"update\" :task_id \"20260101-abcd\" :new_status \"done\"}

     (parse-sentence [\"m@\" {\"id\" \"20260101-abcd\"}])
     ;=> {:tool \"memory\" :command \"batch-get\" :ids [\"20260101-abcd\"]}

     (parse-sentence [\"b?\" {\"id\" \"20260101-abcd\"}])
     ;=> {:error \"Unknown param(s) for b?: id\" :verb \"b?\"
     ;    :unknown-params [:id] :accepted #{:status ...}}

     (parse-sentence [\"zz\" {}])
     ;=> {:error \"Unknown verb: zz\" :verb \"zz\"}"
  [[verb params]]
  (if-let [{:keys [tool command]} (get verb-table verb)]
    (let [expanded (expand-params params)]
      (or (unknown-param-error verb expanded)
          (let [op                       (merge {:tool tool :command command} expanded)
                {:keys [unless rewrite]} (get entity-id-remaps [tool command])]
            (if (and rewrite
                     (contains? op :id)
                     (not (contains? op unless)))
              (rewrite (dissoc op :id) (:id op))
              op))))
    {:error (str "Unknown verb: " verb)
     :verb  verb}))

;; =============================================================================
;; DSL Parsing (multiple sentences)
;; =============================================================================

(defn parse-dsl
  "Parse a vector of DSL sentences into standard operation maps.
   Each sentence is [verb params-map]. Returns vector of expanded operations.
   Unknown verbs produce {:error ...} entries in the output."
  [sentences]
  (mapv parse-sentence sentences))

;; =============================================================================
;; Paragraph Compilation (auto IDs + auto depends_on from $ref)
;; =============================================================================

(defn- compile-paragraph-local
  "Local fallback: assign sequential IDs and collect $ref dependencies.
   Used when extension is not available.

   A parsed op that still holds an `id` param keeps it as its entity id under
   `pd/entity-id-key` (unless one is already set) before :id becomes the
   \"$N\" label; a `$ref:` there is collected as a dependency."
  [sentences]
  (let [parsed (parse-dsl sentences)]
    (mapv (fn [idx op]
            (let [id         (str "$" idx)
                  op-with-id (-> op
                                 (cond-> (and (contains? op :id)
                                              (not (contains? op pd/entity-id-key)))
                                   (assoc pd/entity-id-key (:id op)))
                                 (assoc :id id))]
              (if (:error op)
                op-with-id
                (let [ref-deps     (collect-refs op-with-id)
                      explicit-deps (when-let [d (:depends_on op)]
                                      (cond
                                        (string? d) #{d}
                                        (sequential? d) (set d)
                                        :else #{}))
                      all-deps     (into (or explicit-deps #{}) ref-deps)]
                  (if (seq all-deps)
                    (assoc op-with-id :depends_on (vec (sort all-deps)))
                    op-with-id)))))
          (range)
          parsed)))

;; =============================================================================
;; Extension Stub — delegates to extension or returns local fallback
;; =============================================================================

(defn- positional-ref?
  "True only for a DSL positional op label that names an op of THIS paragraph
   ($0..$n-1), not arbitrary dollar-prefixed text such as \"$100\"."
  [n v]
  (and (string? v)
       (str/starts-with? v "$")
       (> (count v) 1)
       (every? #(<= (int \0) (int %) (int \9)) (subs v 1))
       (boolean (some-> (parse-long (subs v 1)) (< n)))))

(defn- canonicalize-positional-refs
  "Turn positional references in addressable DSL params into batch refs.
   Prose and batch metadata remain literal; nested vectors/maps are traversed."
  [sentences]
  (letfn [(convert [v]
            (cond
              (positional-ref? (count sentences) v) (str "$ref:" v ".data.id")
              (map? v) (into (empty v) (map (fn [[k x]] [k (convert x)])) v)
              (vector? v) (mapv convert v)
              (sequential? v) (doall (map convert v))
              :else v))]
    (mapv (fn [[verb params :as sentence]]
            (if (map? params)
              [verb (into (empty params)
                          (map (fn [[k v]]
                                 [k (if (or (pd/prose-param? (expand-param-key k))
                                            (contains? pd/meta-param-keys (expand-param-key k)))
                                      v
                                      (convert v))]))
                          params)]
              sentence))
          sentences)))

(defn compile-verb
  "Compile DSL sentences into batch operations.
   Delegates to extension if available."
  [sentences]
  (let [sentences (canonicalize-positional-refs sentences)]
    (delegate-or-noop :dv/compile
                      (compile-paragraph-local sentences)
                      [sentences])))

(defn compile-paragraph
  "Compile DSL sentences into a fully-resolved batch operations vector.

   Auto-assigns sequential IDs (\"$0\", \"$1\", \"$2\"...).
   Detects $ref strings in params and auto-populates :depends_on.
   Merges auto-detected refs with any explicit :depends_on from params.
   Error sentences (unknown verbs) pass through with ID assigned.

   Returns vector ready for multi-tool batch execution (handle-batch).

   Example:
     (compile-paragraph [[\"m+\" {\"c\" \"hello\" \"t\" \"note\"}]
                          [\"k>\" {\"from\" \"$ref:$0.data.id\" \"to\" \"node-2\"
                                  \"relation\" \"implements\"}]])
     ;=> [{:id \"$0\" :tool \"memory\" :command \"add\" :content \"hello\" :type \"note\"}
          {:id \"$1\" :tool \"kg\" :command \"edge\" :from \"$ref:$0.data.id\" :to \"node-2\"
           :relation \"implements\" :depends_on [\"$0\"]}]"
  [sentences]
  (compile-verb sentences))

(def Verb
  "A compressed verb code, e.g. \"m+\"."
  :string)

(def SentenceParams
  "Caller-written params of one sentence: string or keyword keys."
  [:maybe [:map-of [:or :keyword :string] :any]])

(def Sentence
  "One DSL sentence: [verb params]."
  [:tuple Verb SentenceParams])

(def DslOp
  "An expanded operation map, or the per-op error map."
  [:map-of :any :any])

(def UnknownParamError
  "The per-op error naming the keys a strict verb would have dropped."
  [:map
   [:error :string]
   [:verb :string]
   [:unknown-params [:vector :keyword]]
   [:accepted [:set :keyword]]])

(m/=> unknown-param-error
      [:=> [:cat Verb [:maybe [:map-of :keyword :any]]] [:maybe UnknownParamError]])

(m/=> expand-param-key [:=> [:cat :any] :keyword])

(m/=> expand-params [:=> [:cat [:maybe :map]] [:maybe [:map-of :keyword :any]]])

(m/=> ref-target [:=> [:cat :any] [:maybe :string]])

(m/=> collect-refs [:=> [:cat [:map-of :any :any]] [:set :string]])

(m/=> parse-sentence [:=> [:cat Sentence] DslOp])

(m/=> parse-dsl [:=> [:cat [:sequential Sentence]] [:vector DslOp]])

(m/=> compile-verb [:=> [:cat [:sequential Sentence]] [:vector DslOp]])

(m/=> compile-paragraph [:=> [:cat [:sequential Sentence]] [:vector DslOp]])
