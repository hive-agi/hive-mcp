(ns hive-mcp.tools.memory-kanban.query
  (:require [clojure.string :as str]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.project.tree :as tree]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.tools.core :as core :refer [mcp-json]]
            [hive-mcp.tools.kanban.diff :as kdiff]
            [hive-mcp.tools.kanban.diff.schema :as ds]
            [hive-mcp.tools.kanban.list.plan :as plan]
            [hive-mcp.tools.kanban.list.schema :as ls]
            [hive-mcp.tools.kanban.list.source :as src]
            [hive-mcp.tools.kanban.transitions :as kt]
            [hive-mcp.tools.memory.scope :as scope]
            [hive-mcp.vectordb.kanban-facade :as kanban-facade]
            [malli.core :as m]))

(declare query-kanban-entries resolve-project-ids-with-descendants resolve-visible-project-ids effective-dir stats* filter-kanban-by-tags list-slim* list-slim-data fetch-board diff-data diff*)

(defn query-kanban-entries
  "Fetch kanban entries from the underlying memory store.

   Routes via `kanban-facade` so reads honor the `:memory/kanban-store`
   config toggle: `:default` keeps milvus behavior, `:dual-read` merges
   :kanban + :default with kanban-first preference, `:kanban` reads
   only the dedicated qdrant collection.

   `query-tags` are pushed into the store query (server-side AND-filter)
   and `limit` is the store window the caller planned; nothing here widens
   or narrows it. Callers size it with `plan/whole-board`.

   Scope resolution honours the SAME inheritance the rest of the memory
   system uses (knowledge_graph/scope.clj): a list sees its own scope +
   ANCESTORS (UP, always on), plus DESCENDANTS (DOWN) when
   `include-descendants?` is set. See `resolve-visible-project-ids`.

   `opts` (optional) :scope \"all\" lifts the project filter entirely and
   returns the whole board across every workspace."
  ([project-id include-descendants? limit query-tags]
   (query-kanban-entries project-id include-descendants? limit query-tags nil))
  ([project-id include-descendants? limit query-tags {:keys [scope include-ancestors?]}]
   (let [all-scopes?    (= scope "all")
         global?        (= project-id "global")
         visible-ids    (when-not (or all-scopes? global?)
                          (resolve-visible-project-ids project-id include-descendants?
                                                       (if (false? include-ancestors?) false true)))
         multi-project? (boolean (or all-scopes? global? (and visible-ids (next visible-ids))))
         entries (cond
                   (or all-scopes? (and global? include-descendants?))
                   (kanban-facade/query-entries :type "note" :tags query-tags
                                                :limit limit)
                   visible-ids
                   (kanban-facade/query-entries :type "note" :tags query-tags
                                                :project-ids (vec visible-ids)
                                                :limit limit)
                   :else
                   (kanban-facade/query-entries :type "note" :tags query-tags
                                                :project-id project-id
                                                :limit limit))]
     {:entries entries :multi-project? multi-project?})))

(defn resolve-project-ids-with-descendants
  "Self + all DESCENDANT project-ids (DOWN-walk via the cached project tree).
   Returns nil for global or for a leaf with no descendants (callers fall back
   to a singular :project-id filter). Retained as the pure descendant helper;
   `resolve-visible-project-ids` composes it with the ancestor chain."
  [project-id]
  (when-let [pid (when-not (= project-id "global") project-id)]
    (when-let [desc (seq (tree/get-descendant-ids pid))]
      (vec (cons pid desc)))))

(defn visible-project-ids
  "Pure core of `resolve-visible-project-ids`: the scope chain and the
   descendant ids arrive as data, so the composition is testable without
   touching the project tree.

   CHAIN is [self ... \"global\"] as `scope/resolve-scope-chain` yields it.
   When INCLUDE-ANCESTORS? is false the chain collapses to [project-id]
   (kanban 20260913181359-7756fa87: a leaf listing otherwise drags in every
   ancestor board). DESCENDANTS are added only when INCLUDE-DESCENDANTS?.
   Returns nil for nil or \"global\" project-id."
  [{:keys [project-id chain descendants include-ancestors? include-descendants?]}]
  (when (and project-id (not= project-id "global"))
    (let [up   (if (false? include-ancestors?) [project-id] chain)
          down (when include-descendants? (seq descendants))]
      (vec (distinct (concat up down))))))

(defn resolve-visible-project-ids
  "Project-ids visible from `project-id`, honouring the documented scope
   inheritance (knowledge_graph/scope.clj):

     - self + ANCESTORS  (UP — 'child sees parent', ALWAYS) via the same
       `kg/visible-scopes` chain memory queries use; and
     - DESCENDANTS       (DOWN) only when `include-descendants?` is set.

   This is the fix for kanban HCR scope-blindness: the prior code path
   (`resolve-project-ids-with-descendants`) walked DOWN only, so listing from
   a child scope dropped every parent task. Returns nil for global (caller
   handles the no-filter / single-scope branches).

   The 3-arity takes `include-ancestors?` (default true): false drops the
   ancestor chain and keeps self (+ descendants). Composition lives in the
   pure `visible-project-ids`."
  ([project-id include-descendants?]
   (resolve-visible-project-ids project-id include-descendants? true))
  ([project-id include-descendants? include-ancestors?]
   (when (and project-id (not= project-id "global"))
     (visible-project-ids
      {:project-id           project-id
       :chain                (when-not (false? include-ancestors?)
                               (scope/resolve-scope-chain project-id))   ; [self … "global"]
       :descendants          (when include-descendants?
                               (tree/get-descendant-ids project-id))
       :include-ancestors?   include-ancestors?
       :include-descendants? include-descendants?}))))

(defn effective-dir [directory]
  (kt/effective-dir directory ctx/current-directory))

(defn stats* [{:keys [include_descendants include_ancestors scope]
                :or {include_descendants true}
                :as params}]
  ;; HCR: explicit :directory > :_caller_cwd (bb-mcp session pwd) >
  ;; request-ctx > server user.dir.
  (let [eff-dir    (ctx/resolve-caller-directory params)
        project-id (scope/get-current-project-id eff-dir)
        {:keys [entries multi-project?]} (query-kanban-entries
                                          project-id include_descendants
                                          plan/whole-board ["kanban"]
                                          {:scope scope
                                           :include-ancestors? (not (false? include_ancestors))})
        ;; Session todos are an agent's own step list, not backlog: they are
        ;; left out of the counts unless the caller opts in.
        kanban-entries (-> (plan/select-tagged entries ["kanban"])
                           (plan/drop-hidden (plan/hidden-tags params)))
        ;; Entries with a missing/invalid status are dropped from the
        ;; bucket counts rather than defaulted to :todo.
        bucket-keys    #{:todo :doing :review :done}
        stats (reduce (fn [counts entry]
                        (let [s (some-> (kt/content-val (:content entry) :status nil)
                                        keyword)]
                          (cond-> counts
                            (contains? bucket-keys s) (update s (fnil inc 0)))))
                      {:todo 0 :doing 0 :review 0 :done 0}
                      kanban-entries)
        result (if multi-project?
                 (let [by-project
                       (reduce (fn [acc entry]
                                 (let [proj (or (kt/extract-project-id-from-tags entry) "unknown")
                                       s (some-> (kt/content-val (:content entry) :status nil)
                                                 keyword)]
                                   (cond-> acc
                                     (contains? bucket-keys s)
                                     (update-in [proj s] (fnil inc 0)))))
                               {}
                               kanban-entries)]
                   (assoc stats :by-project by-project))
                 stats)]
    (mcp-json result)))

(defn filter-kanban-by-tags
  "Kanban entries carrying every tag in `required-tags`."
  [entries required-tags]
  (plan/select-tagged entries required-tags))

(defrecord FacadeBoardSource []
  src/IBoardSource
  (scoped-board [_ {:keys [project-id include-descendants? include-ancestors? scope]} {:keys [required-tags window]}]
    (query-kanban-entries project-id include-descendants? window required-tags
                          {:scope scope :include-ancestors? include-ancestors?})))

(def ^:dynamic *board-source*
  "IBoardSource `list-slim*` reads at call time. Rebind to inject a board."
  (->FacadeBoardSource))

(defn list-slim*
  "List kanban tasks with optional token-budget filters.

   Filters (all optional):
   - :status               todo | inprogress | inreview | done (pushed to store)
   - :project_id           explicit project scope override (defaults to dir-resolved)
   - :include_descendants  aggregate child-project tasks (default true)
   - :include_ancestors    false drops the ancestor boards (default true)
   - :scope                \"all\" lifts the project filter (whole board)
   - :query                case-insensitive substring on title + description
   - :tags                 extra tag filter beyond [kanban, status]
   - :tag_match            \"all\" (default, AND, pushed to store) or \"any\" (OR, post-filter)
   - :priority             exact: high | medium | low
   - :created_after        ISO-8601 string; entries with content :created > threshold
   - :updated_after        ISO-8601 string; checks :updated/:started/:completed
   - :limit                cap response array size
   - :offset               skip first N (after sort)
   - :fields               seq of field names to project (default = full slim shape)
   - :claimed_by           owner id (or \"me\"): only cards whose live claim names it

   Collect (this fn) -> Promote (`plan/plan`) -> Boundary (`*board-source*`)
   -> Promote (`plan/shape`). The store window comes from the plan, so the
   caller's limit, offset and filters can never be cut by a fixed window."
  [params]
  (mcp-json (list-slim-data params)))

(defn fetch-board
  "The scoped board a FetchPlan selects, read through `*board-source*`: one
   store query per `plan/store-queries` tag set (OR-tags fan out so the store
   narrows by tag), merged by id (`src/merge-boards`). Session todos
   (`session-todo` tag) are dropped unless the request opts in
   (`plan/hidden-tags`). `params` carries the scope keys (directory,
   project_id, scope, include_descendants, include_ancestors) and the opt-in.
   Shared by `kanban list` and `kanban diff`."
  [{:keys [include_descendants include_ancestors project_id scope]
    :or   {include_descendants true}
    :as   params}
   fetch-plan]
  ;; HCR: explicit :directory > :_caller_cwd (bb-mcp session pwd) >
  ;; request-ctx > server user.dir.
  (let [eff-dir    (ctx/resolve-caller-directory params)
        scoped-pid (or project_id (scope/get-current-project-id eff-dir))
        scope-spec {:project-id           scoped-pid
                    :include-descendants? include_descendants
                    :include-ancestors?   (not (false? include_ancestors))
                    :scope                scope}
        board      (src/merge-boards
                    (mapv #(src/scoped-board *board-source* scope-spec
                                             (assoc fetch-plan :required-tags %))
                          (plan/store-queries fetch-plan)))]
    (update board :entries plan/drop-hidden (plan/hidden-tags params))))

(def me
  "The `claimed_by` value that names the caller itself."
  "me")

(defn resolve-claimed-by
  "`params` with `claimed_by` resolved: the literal `me` (any case) becomes
   `caller-id`, the caller's session agent id (a coordinator answers as
   `coordinator:<session>`). Any other value passes through. `me` with no
   caller id known stays `me`, which matches no claim: the list answers
   empty rather than every card."
  [params caller-id]
  (let [v (:claimed_by params)]
    (if (and (string? v) (= me (str/lower-case (str/trim v))) caller-id)
      (assoc params :claimed_by caller-id)
      params)))

(defn list-slim-data
  "The slim board rows `list-slim*` serializes, as data. Same params.

   The board comes from `fetch-board`; the post-filters in `plan/shape` then
   run over it. `claimed_by=me` is resolved to the caller's session agent id
   here, at the boundary."
  [params]
  (let [params     (cond-> params
                     (:claimed_by params)
                     (resolve-claimed-by (swallow/attempt (ctx/current-session-agent-id params))))
        fetch-plan (plan/plan params)
        {:keys [entries multi-project?]} (fetch-board params fetch-plan)]
    (plan/shape fetch-plan
                (plan/select-claimed-by entries (:claimed_by params))
                multi-project?)))

(defn diff-data
  "`kanban diff` as data: {:ok DiffReport} or {:error message}.

   Collect: each side is read like `kanban list tags=<side> status=all`, the
   same plan and the same board source, so a diff sees exactly the rows the
   two lists would. Promote: `kdiff/diff`. Scope params apply to both sides."
  [params]
  (let [{:keys [ok error]} (kdiff/request params)]
    (if error
      {:error error}
      (let [side (fn [tags]
                   (:entries (fetch-board (assoc params :tags tags)
                                          (plan/plan {:status plan/all-statuses :tags tags}))))]
        {:ok (kdiff/diff ok (side (:tags-a ok)) (side (:tags-b ok)))}))))

(defn diff*
  "MCP boundary of `kanban diff`: the DiffReport as JSON, or an MCP error."
  [params]
  (let [{:keys [ok error]} (diff-data params)]
    (if error
      (core/mcp-error (str "kanban diff: " error))
      (mcp-json ok))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ProjectId
  "A project id; \"global\" and nil both mean no project filter."
  [:maybe :string])

(def ProjectIds
  "Visible project ids in order: self, ancestors, then descendants; nil for
   global or no project."
  [:maybe [:vector :string]])

(def KanbanEntries
  "Entries as the kanban facade answers them: memory entry maps."
  [:sequential [:map [:tags {:optional true} [:maybe [:sequential :string]]]]])

(def ScopedBoard
  [:map [:entries [:maybe KanbanEntries]] [:multi-project? :boolean]])

(def VisibleIdsInput
  "The chain arrives as a sequence; the project tree answers descendants as
   a SET, so either collection is accepted for both."
  [:map
   [:project-id ProjectId]
   [:chain {:optional true} [:maybe [:or [:sequential :string] [:set :string]]]]
   [:descendants {:optional true} [:maybe [:or [:sequential :string] [:set :string]]]]
   [:include-ancestors? {:optional true} :any]
   [:include-descendants? {:optional true} :any]])

(m/=> query-kanban-entries
  [:function
   [:=> [:cat ProjectId :any [:maybe [:int {:min 0}]] [:maybe [:sequential :string]]] ScopedBoard]
   [:=> [:cat ProjectId :any [:maybe [:int {:min 0}]] [:maybe [:sequential :string]] [:maybe :map]] ScopedBoard]])

(m/=> resolve-project-ids-with-descendants [:=> [:cat ProjectId] ProjectIds])

(m/=> visible-project-ids [:=> [:cat VisibleIdsInput] ProjectIds])

(m/=> resolve-visible-project-ids
  [:function
   [:=> [:cat ProjectId :any] ProjectIds]
   [:=> [:cat ProjectId :any :any] ProjectIds]])

(m/=> effective-dir [:=> [:cat [:maybe :string]] [:maybe :string]])

(m/=> stats* [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> filter-kanban-by-tags [:=> [:cat [:maybe KanbanEntries] [:maybe [:sequential :string]]] [:sequential :map]])

(m/=> list-slim* [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> list-slim-data [:=> [:cat [:maybe :map]] [:vector :map]])

(m/=> resolve-claimed-by [:=> [:cat [:maybe :map] [:maybe :string]] [:maybe :map]])

(m/=> fetch-board [:=> [:cat [:maybe :map] ls/FetchPlan] ScopedBoard])

(m/=> diff-data [:=> [:cat [:maybe :map]]
                 [:or [:map {:closed true} [:ok ds/DiffReport]]
                  [:map {:closed true} [:error :string]]]])

(m/=> diff* [:=> [:cat [:maybe :map]] core/McpResponse])
