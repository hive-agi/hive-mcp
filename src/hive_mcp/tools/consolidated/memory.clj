(ns hive-mcp.tools.consolidated.memory
  "Consolidated memory tool — core: memory CRUD + kg + migration.

   Memory's own commands stay flat (add, query, search, etc.).
   Core subdomains use nested prefixes: 'kg edge', 'migration backup'.
   Addons extend via contribute-commands! \"memory\" (OCP)."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-mcp.events.core :as ev]
            [hive-mcp.memory.type-registry :as type-registry]
            [hive-mcp.tools.composite :as composite]
            [hive-mcp.tools.memory :as mem]
            [hive-mcp.tools.memory.batch :as memory-batch]
            [hive-mcp.batch.cli-adapter :as bca]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn- dispatch-memory-read
  "Dispatch a memory read event and extract :mcp-response.
   Falls back to direct call if event system not initialized."
  [event-id params]
  (if (ev/handler-registered? event-id)
    (get-in (ev/dispatch-sync [event-id params]) [:effects :mcp-response])
    ;; Fallback for early startup before event handlers are registered
    (case event-id
      :memory/query  (mem/handle-mcp-memory-query params)
      :memory/search (mem/handle-mcp-memory-search-semantic params)
      :memory/get    (mem/handle-mcp-memory-get-full params)
      :memory/get-metadata (mem/handle-mcp-memory-get-metadata params))))

;; The four read verbs are DEFS, not inline `fn`s in the table. They route
;; through `dispatch-memory-read` rather than naming a handler, so there was no
;; var to quote — but an inline `fn` in the map is still a captured value: a
;; reload of the table's own namespace rebinds nothing for it to follow, and
;; anything that census-checks the table for captured entries has to special-case
;; these four. Naming them makes every entry in `handlers` a var, which is the
;; invariant `hive-mcp.tools.consolidated.memory-var-seam-test` holds.

(defn- read-query
  "`query`: the structured read path."
  [params]
  (dispatch-memory-read :memory/query params))

(defn- read-metadata
  "`metadata` is an alias onto the QUERY path, which cannot consume an :id
   (handle-query's destructuring drops it) — so an id-bearing call must be
   routed to the by-id RETRIEVAL path instead, or it degrades into an
   unfiltered in-scope scan that answers with unrelated entries."
  [{:keys [id] :as params}]
  (if (some? id)
    (dispatch-memory-read :memory/get-metadata params)
    (dispatch-memory-read :memory/query
                          (assoc params :verbosity "metadata"))))

(defn- read-get
  "`get`: retrieval by id."
  [params]
  (dispatch-memory-read :memory/get params))

(defn- read-search
  "`search`: the semantic retrieval path."
  [params]
  (dispatch-memory-read :memory/search params))

(def handlers
  "The `memory` verbs, stored as VARS so a reload of `hive-mcp.tools.memory`
   reaches this table (20260817195749-0d407e9c). Almost every entry there is
   itself an alias def onto a deeper crud/retrieve namespace, so this seam is
   the first of two: quoting here makes the TABLE follow a reload of the facade,
   and the facade's own alias defs are a separate freeze, converted with the
   rest of them rather than ad hoc.

   The four read verbs are the exception in ORIGIN, not in KIND: they route
   through `dispatch-memory-read` rather than naming a handler, so there is no
   existing var to quote — hence the `read-*` defns above, one per verb, so
   that every value in this table is a var and no reader has to special-case
   four entries. See `read-metadata` for why the id-bearing form is not simply
   an alias onto the query path."
  {:add         #'mem/handle-mcp-memory-add
   :query       #'read-query
   :metadata    #'read-metadata
   :get         #'read-get
   :search      #'read-search
   :duration    #'mem/handle-mcp-memory-set-duration
   :promote     #'mem/handle-mcp-memory-promote
   :demote      #'mem/handle-mcp-memory-demote
   :log_access  #'mem/handle-mcp-memory-log-access
   :feedback    #'mem/handle-mcp-memory-feedback
   :helpfulness #'mem/handle-mcp-memory-helpfulness-ratio
   :tags        #'mem/handle-mcp-memory-update-tags
   :cleanup     #'mem/handle-mcp-memory-cleanup-expired
   :expiring    #'mem/handle-mcp-memory-expiring-soon
   :expire      #'mem/handle-mcp-memory-expire
   :migrate     #'mem/handle-mcp-memory-migrate-project
   :migrate-scoped #'mem/handle-mcp-memory-migrate-scoped
   :import      #'mem/handle-mcp-memory-import-json
   :decay             #'mem/handle-mcp-memory-decay
   :xpoll             #'mem/handle-mcp-memory-xpoll-promote
   :rename            #'mem/handle-mcp-memory-rename-project
   :batch-get         #'mem/handle-mcp-memory-batch-get
   :edit              #'mem/handle-mcp-memory-edit
   :batch-edit        #'mem/handle-mcp-memory-batch-edit
   :reembed           #'mem/handle-mcp-memory-reembed
   :batch-reembed     #'mem/handle-mcp-memory-batch-reembed
   ;; Read-only drift report (vector ids vs entry-store ids); not a write command.
   :reconcile         #'mem/handle-mcp-memory-reconcile
   ;; Imports the shipped seed pack; idempotent and synchronous, so the caller
   ;; reads the created/diverged report in the same turn (not in write-commands).
   :seed              #'mem/handle-mcp-memory-seed
   ;; Human review queue for write-gated types. Deliberately NOT in
   ;; write-commands: a reviewer wants the verdict applied and reported in the
   ;; same turn, not queued behind an async task.
   :review            #'mem/handle-mcp-memory-review})

(defn dry-run-refusal
  "The refusal text when PARAMS ask a single-command batch for a dry run
   (dry-run, dry_run or dry-run?, any value but false/\"false\"), else nil.
   These batches have no preview mode, so a dry run is refused before any op
   runs rather than silently performed as a write. Pure."
  [cmd-name params]
  (let [flag (some (fn [k] (when (contains? params k) [k (get params k)]))
                   [:dry-run :dry_run :dry-run?])]
    (when (and flag (not (contains? #{false nil "false"} (second flag))))
      (str "Refused: batch-" cmd-name " has no dry-run mode and "
           (name (first flag)) " was given; nothing was written. "
           "Drop the param to perform the writes (batch-edit is the batch verb "
           "with a validating dry-run)."))))

(m/=> dry-run-refusal [:=> [:cat :string [:maybe :map]] [:maybe :string]])

(defn- make-single-command-batch
  "Batch handler for ops targeting one memory command, run through a
   `Batchable` runner (RUN-FN, default `hive-mcp.tools.memory.batch/run-batch`)
   by way of `bca/cli-batch-handler`, which answers the `{:results :summary}`
   envelope `make-batch-handler` always did. The default runner resolves CMD-KW
   in `canonical-handlers`, so the verb's handler is the one registered there.
   The outer call's params are merged under each op, as before.

   An op that names CMD-KW, or names nothing at all, reaches the runner with
   :command set to `(name cmd-kw)` — the behaviour a defaulted op has always
   had, and the reason an op may still omit :command. An op naming
   anything else — a nested sub-domain like \"kg edge\", or an unknown verb —
   is answered per-op WITHOUT invoking the runner.

   Rewriting EVERY op's :command (the 20260803 behaviour) coerced nine `memory
   batch-add :command \"kg edge\"` ops into nine `add` calls that each answered
   \"Invalid memory type: nil\", while the envelope still reported
   {:success true} for all nine and summary {:total 9 :success 9 :failed 0}.

   A batch the runner refuses before executing anything (duplicate op ids, a
   dependency cycle) answers no per-op results, only :errors; each accepted op
   is then reported failed with those errors rather than left empty."
  ([cmd-kw] (make-single-command-batch cmd-kw #'memory-batch/run-batch))
  ([cmd-kw run-fn]
   (let [cmd-name (name cmd-kw)
         batch-fn (bca/cli-batch-handler {:run-fn run-fn
                                          :cmd-kw cmd-kw
                                          :shared-params? true})
         targets? (fn [op]
                    (let [c (some-> (:command op) (str/trim) (str/lower-case))]
                      (or (nil? c) (str/blank? c) (= c cmd-name))))
         rejection (fn [op]
                     {:success false
                      :command (:command op)
                      :error (str "batch-" cmd-name " only accepts '" cmd-name
                                  "' operations; got: " (pr-str (:command op))
                                  ". Use the multi tool's operations batch for mixed-command batches.")})]
     (fn [{:keys [operations] :as params}]
       (cond
         (dry-run-refusal cmd-name params)
         {:type "text" :isError true :text (dry-run-refusal cmd-name params)}

         (or (nil? operations) (empty? operations))
         (batch-fn params)

         :else
         (let [accepted (filterv targets? operations)
               ;; Only accepted ops reach the runner, so its results vector is
               ;; aligned with ACCEPTED, not with OPERATIONS. Zip it back onto
               ;; the positions the caller supplied.
               body     (when (seq accepted)
                          (json/read-str (:text (batch-fn (assoc params :operations accepted)))
                                         :key-fn keyword))
               refused  (fn [] {:success false
                                :command cmd-name
                                :error (str "batch refused: " (str/join "; " (:errors body)))})
               by-index (zipmap (->> operations
                                     (map-indexed (fn [i op] (when (targets? op) i)))
                                     (remove nil?))
                                (concat (:results body) (repeatedly refused)))
               results (mapv (fn [i op]
                               (if (targets? op) (get by-index i) (rejection op)))
                             (range) operations)
               succeeded (count (filter :success results))]
           {:type "text"
            :text (json/write-str
                   {:results results
                    :summary {:total   (count operations)
                              :success succeeded
                              :failed  (- (count operations) succeeded)}})}))))))

(def ^:private bare-batch-pointer
  (str "memory has no generic `batch` verb. To batch memory sub-commands call "
       "command=batch-add, batch-edit, batch-get (or batch-feedback, batch-tags, "
       "batch-duration, batch-promote, batch-demote, batch-reembed); for mixed "
       "commands such as `kg edge` use the multi tool's operations batch. Bare "
       "`batch` belongs to the ingest addon: file ingestion is "
       "command=\"ingest batch\" with paths (array of file paths) or dir."))

(defn bare-batch-refusal
  "The refusal text for a bare `memory batch` call PARAMS, or nil when PARAMS
   name files (paths or dir) and no operations, so the call is the ingest
   addon's file batch. Pure."
  [{:keys [operations paths dir]}]
  (let [has-ops?   (if (string? operations)
                     (not (str/blank? operations))
                     (seq operations))
        has-files? (or (if (string? paths) (not (str/blank? paths)) (seq paths))
                       (and (string? dir) (not (str/blank? dir))))]
    (cond
      has-ops?         (str "Refused: operations were given to bare `batch`, which is not run. "
                            bare-batch-pointer)
      (not has-files?) (str "Refused: bare `batch` with no operations and no files. "
                            bare-batch-pointer)
      :else            nil)))

(m/=> bare-batch-refusal [:=> [:cat [:maybe :map]] [:maybe [:string {:min 1}]]])

(defn make-bare-batch-handler
  "Handler for the bare `batch` verb of the memory tool. A call naming files is
   handed to DELEGATE as `ingest batch`, the addon verb it used to reach by
   auto-qualification; anything else is refused synchronously by
   `bare-batch-refusal`, so no ingest job is started for it."
  [delegate]
  (fn [params]
    (if-let [msg (bare-batch-refusal params)]
      {:type "text" :text msg :isError true}
      (delegate (assoc params :command "ingest batch")))))

(m/=> make-bare-batch-handler [:=> [:cat hive-mcp.tools.core/ToolHandler] hive-mcp.tools.core/ToolHandler])

;; =============================================================================
;; Canonical Handlers — memory flat + kg/migration nested (core-owned)
;; Addon subdomains (ingest, enrich) injected via contribute-commands! "memory"
;; =============================================================================

(declare handle-memory)

;; The batch verbs are BUILT (one closure per target command), so like the four
;; read verbs they have no existing var to quote. Each gets its own private def,
;; for the same reason: the table then holds only vars, and a reload of this
;; namespace rebinds the var the table points at instead of leaving the table
;; holding a closure built by the previous load.

(def ^:private batch-add-handler
  (make-single-command-batch :add))

(def ^:private batch-feedback-handler
  (make-single-command-batch :feedback))

;; PR4.3 — additional batch siblings via the same iterator pattern.
;; A real single-store-call optimization for these is PR5+ work.
(def ^:private batch-tags-handler
  (make-single-command-batch :tags))

(def ^:private batch-duration-handler
  (make-single-command-batch :duration))

(def ^:private batch-promote-handler
  (make-single-command-batch :promote))

(def ^:private batch-demote-handler
  (make-single-command-batch :demote))

(def ^:private batch-handler
  (make-bare-batch-handler #'handle-memory))

(def canonical-handlers
  "The full `memory` handler tree: `handlers` plus the batch verbs.

   Every LEAF here is a VAR, so a reload of any handler namespace reaches
   dispatch without this namespace being reloaded in the same pass (see
   `handlers`). `:kg` and `:migration` are the two exceptions in kind: each is a
   whole subtree that `composite/lazy-resolve-handlers` re-reads per call, so
   their leaves are late-bound individually rather than var-quoted here."
  (merge handlers
         {:batch-add      #'batch-add-handler
          :batch-feedback #'batch-feedback-handler
          :batch-tags     #'batch-tags-handler
          :batch-duration #'batch-duration-handler
          :batch-promote  #'batch-promote-handler
          :batch-demote   #'batch-demote-handler
          :batch          #'batch-handler
          ;; Nested subdomains resolved lazily via composite/lazy-resolve-handlers
          ;; — drops the static `c-kg`/`c-mig` :requires that previously
          ;; coupled this ns to those consolidators (DIP).
          :kg         (composite/lazy-resolve-handlers 'hive-mcp.tools.kg/handlers)
          :plan       (composite/lazy-resolve-handlers 'hive-mcp.tools.memory.plan/handlers)
          :migration  (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.migration/handlers)}))

(def write-commands
  "Memory commands that default to :async true.

   `edit` and `batch-edit` are deliberately NOT here (friction
   20261205220801-4606006d): a caller edits an entry in order to read it back,
   and an async edit gave no result block it could see, so a get right after
   it read the old text. Like `review`, they answer in the same turn; async:true
   still queues them on request."
  #{:add :batch-add
    :duration :promote :demote
    :log_access :feedback :helpfulness :tags
    :cleanup :expire :decay :xpoll
    :migrate :migrate-scoped :import :rename
    :batch-feedback :batch-tags :batch-duration
    :batch-promote :batch-demote
    :reembed :batch-reembed})

(def handle-memory
  (composite/build-merged-handler "memory" #'canonical-handlers))

;; =============================================================================
;; Tool Definition
;; =============================================================================

(def tool-def
  {:name "memory"
   :consolidated true
   :default-async-commands write-commands
   :description "Consolidated memory operations. Commands: add, query, metadata, get, search, duration, promote, demote, log_access, feedback, helpfulness, tags, cleanup, expiring, expire, migrate, migrate-scoped, import, decay, xpoll, rename, edit, review, reembed, reconcile, seed, batch-add, batch-edit, batch-feedback, batch-get, batch-reembed. Plan records are first-class under the nested subdomain 'plan' (plan list|search|get|status|update|archive); plan-to-kanban consumes the same records. There is no generic 'batch': batch memory sub-commands with batch-add/batch-edit/batch-get (mixed commands such as 'kg edge' go through the multi tool's operations); bare 'batch' is the ingest addon's file batch (paths or dir) and refuses an operations array. Use 'query' only for structured filters (type/tags/scope/duration); use 'search' for natural-language semantic retrieval. Use 'help' command to list all.\n\nProject scope on add: the entry's project-id is resolved in this order: (1) the first `scope:project:<id>` tag in `tags` (caller-explicit wins), (2) the project of `directory`, (3) the session project. `scope:global` is a visibility tag and never overrides the project-id. migrate-scoped is a write and is queued; if no ---TOOLRESULT--- arrives, read the result back with batch-get (project-id).\n\nAxiom gate: `type: \"axiom\"` is NOT written directly — it is a NOMINATION. The entry is parked as type `axiom-candidate`, tagged `axiom-pending`, and listed for human review at the next catchup; the add response carries `queued_for_review`. Nominate freely, but write the entry so a reviewer can judge it: state the invariant and why breaking it is a category error rather than a footgun. Only a human resolves it, via 'review'.\n\nReview: 'review' with NO id lists EVERY gate's pending queue, grouped by queue type (limit per queue, default 25, scope all, metadata). Optional `type` narrows listing to one queue type. 'review' with id + verdict=\"approve\" lands the originally requested type (axiom); verdict=\"reject\" lands `as` (default principle). Both strip the pending tags and stamp an audit trail. Reviewing is a human decision — do not call approve on your own nomination unless the user asked you to.\n\nEdit: 'edit' mutates an entry in place (id preserved → KG edges preserved). Params: id (required), type, content, find+replace, tags, duration, abstraction_level, reason. find+replace (exclusive with content) swaps the one exact occurrence of find in the content; zero or several occurrences is an error. Any other param is rejected with an error, never ignored. Content change triggers re-embed. 'batch-edit' takes operations:[...] and optional dry-run:true for validation preview.\n\nReembed: 'reembed' re-vectorizes an entry without rewriting content (id required). Use after embedding-model swaps, vector-index rebuilds, or stale-vector recovery. Preserves id, content, tags, edges, duration, abstraction-level, project-id. 'batch-reembed' takes ids:[...] for sequential per-op processing.\n\nReconcile: 'reconcile' reports drift between the entry store (source of truth) and the vector index: orphan-vector-ids (in the index, not the store), unindexed-store-ids, nil-vector-ids and counts (limit caps each id list, default 100). Read-only and synchronous by default; on a big store it is a full id scan, so run it off-peak. purge=true adds a DRY RUN of deleting the orphan vector records (counts only); purge=true with i_mean_it=true deletes them through the vector index's purge port, after re-reading the store ids so no id the store holds is deleted. It never deletes or edits an entry-store row. It answers purge mode 'refused' (nothing deleted, reason given) unless the sources positively report both listings complete, when the store listing is empty while orphan candidates exist, and when the plan exceeds half of the vector ids. A store whose vectors share the entry row answers purge mode 'unsupported'.\n\nWrites default to async: they return {:queued true :task-id ...} immediately and deliver the real result via ---TOOLRESULT--- on the caller's next tool call. Pass async:false to force sync. Exceptions: edit and batch-edit are synchronous by default, so the answer says whether the write landed and a get right after sees it; pass async:true to queue them. Reads (query/metadata/get/search/expiring/batch-get/review) stay synchronous by default; pass async:true to queue them."
   :inputSchema {:type "object"
                 :properties {"command" {:type "string"
                                         :description "Command to execute. Memory commands are flat (add, query, etc.). Subdomains: 'kg edge', 'kg traverse', 'plan list', 'plan update', 'migration backup', 'ingest file', 'enrich enrich'. Use command='help' to list all."}
                              "type" {:type "string"
                                      :description (str "[add/query] Type of memory entry. [review list] Optional queue type; omit to list every gate's queue. "
                                                        (type-registry/mcp-type-hint))}
                              "verdict" {:type "string"
                                         :enum ["approve" "reject"]
                                         :description "[review] approve lands the originally requested (gated) type; reject lands `as`. Required when review is given an id."}
                              "as" {:type "string"
                                    :description "[review] Type a REJECTED candidate lands as (default: principle). Ignored on approve."}
                              "content" {:type "string"
                                         :description "[add] Content of the memory entry"}
                              "content_path" {:type "string"
                                              :description "[add/edit] Absolute path of a plain text file (UTF-8, at most 1 MiB) to read the content from; stored as given, never sealed (content_file is the sealing source). Exclusive with content, content_file, find and replace."}
                              "find" {:type "string"
                                      :description "[edit] Exact text to replace; must occur exactly once in the entry content. Requires replace; exclusive with content."}
                              "replace" {:type "string"
                                         :description "[edit] Replacement for find (may be empty to delete it)."}
                              "tags" {:type "array"
                                      :items {:type "string"}
                                      :description "[add/query/tags] Tags for categorization. On `tags` it REPLACES the whole set (use add_tags/remove_tags to edit it; a call with none of the three is refused and writes nothing), and the answer is {id, tags} only. On add, a scope:project:<id> tag sets the entry's project-id and wins over `directory` and the session project."}
                              "add_tags" {:type "array"
                                          :items {:type "string"}
                                          :description "[tags] Tags to ADD to the entry's existing set (union, no duplicates). Use instead of `tags`, which replaces the whole set."}
                              "remove_tags" {:type "array"
                                             :items {:type "string"}
                                             :description "[tags] Tags to REMOVE from the entry's existing set. Use instead of `tags`, which replaces the whole set."}
                              "duration" {:type "string"
                                          :enum ["ephemeral" "short" "medium" "long" "permanent"]
                                          :description "[add/query] Duration/TTL category"}
                              "directory" {:type "string"
                                           :description "[add/query/search] Working directory for project scope. On add, an explicit scope:project:<id> tag overrides it."}
                              "agent_id" {:type "string"
                                          :description "[add] Agent identifier for attribution"}
                              "kg_implements" {:type "array"
                                               :items {:type "string"}
                                               :description "[add] Entry IDs this implements (KG edge)"}
                              "kg_supersedes" {:type "array"
                                               :items {:type "string"}
                                               :description "[add] Entry IDs this supersedes (KG edge)"}
                              "kg_depends_on" {:type "array"
                                               :items {:type "string"}
                                               :description "[add] Entry IDs this depends on (KG edge)"}
                              "kg_refines" {:type "array"
                                            :items {:type "string"}
                                            :description "[add] Entry IDs this refines (KG edge)"}
                              "abstraction_level" {:type "integer"
                                                   :minimum 1
                                                   :maximum 4
                                                   :description "[add] Abstraction level 1-4"}
                              "reserved_id" {:type "string"
                                             :description "[add] Entry id a timed-out add answered as reserved_id. Repeat the add with it to retry without duplicating: an entry already stored under that id is answered, not written twice."}
                              "limit" {:type "integer"
                                       :description "[query/search/expiring] Maximum number of results"}
                              "scope" {:type "string"
                                       :description "[query/search] Scope filter: nil=auto, 'all', 'global', or specific"}
                              "verbosity" {:type "string"
                                           :enum ["full" "metadata"]
                                           :description "[query] Output detail: 'metadata' (default) or 'full'"}
                              "status" {:type "string"
                                        :enum ["draft" "active" "completed" "superseded"]
                                        :description "[plan list/update] Plan status filter (list) or target status (update)."}
                              "project_id" {:type "string"
                                            :description "[plan list/status] Project scope filter for plan records."}
                              "id" {:type "string"
                                    :description "[get/metadata/promote/demote/feedback/tags/reembed] Memory entry ID. On 'metadata' it is a by-id lookup: returns that one entry in metadata shape, or an error if it does not exist."}
                              "ids" {:type "array"
                                     :items {:type "string"}
                                     :description "[batch-get/batch-reembed] Array of memory entry IDs"}
                              "query" {:type "string"
                                       :description "[search only] Natural-language semantic query. command=query rejects this field; structured query uses type/tags/scope/duration."}
                              "exclude_tags" {:type "array"
                                              :items {:type "string"}
                                              :description "[query/search] Tags to exclude from results"}
                              "created_after" {:type "string"
                                               :description "[query] ISO-8601 threshold; only entries with :created strictly after survive. Counts as a filter on its own (since-timestamp browsing)."}
                              "updated_after" {:type "string"
                                               :description "[query] ISO-8601 threshold; only entries with :updated strictly after survive."}
                              "feedback" {:type "string"
                                          :enum ["helpful" "unhelpful"]
                                          :description "[feedback] Helpfulness rating"}
                              "days" {:type "integer"
                                      :description "[expiring] Days to look ahead (default: 7)"}
                              "include_descendants" {:type "boolean"
                                                     :description "[query/search] Include child project memories (HCR). Default true — pass false to restrict to current project only."}
                              "force" {:type "boolean"
                                       :description "[reembed] Force re-embed even if content-hash unchanged (currently no-op; reserved)"}
                              "purge" {:type "boolean"
                                       :description "[reconcile] Ask for the orphan-vector purge. Alone it is a dry run (counts only); deletes only with i_mean_it true. Never touches entry-store rows."}
                              "i_mean_it" {:type "boolean"
                                           :description "[reconcile] Must be boolean true with purge=true, or nothing is deleted: a JSON true. Sent straight to this tool, a string (\"true\" included) is NOT a confirmation. Routed through the multi tool, which decodes declared booleans before the handler runs, the strings \"true\", \"yes\" and \"1\" (any case) arrive as true and DO confirm. Any other value is a dry run or a decode error."}
                              ;; KG params
                              "from" {:type "string" :description "[kg edge] Source node ID"}
                              "to" {:type "string" :description "[kg edge] Target node ID"}
                              "relation" {:type "string"
                                          :enum ["implements" "supersedes" "refines" "contradicts" "depends-on" "derived-from" "applies-to" "relates"]
                                          :description (str "[kg edge] Relation type. `relates` is the OPEN relation: pair it with `predicate` "
                                                            "to express arbitrary semantics instead of forcing a structural type. "
                                                            "Relations advertised beyond the core set (e.g. co-accessed, projects-to, contains) are "
                                                            "system-generated — do not hand-author them. "
                                                            "Server validates against kg-schema/relation-types; addons may register more.")}
                              "node_id" {:type "string" :description "[kg] Node ID for analysis"}
                              "start_node" {:type "string" :description "[kg traverse] Start node"}
                              "confidence" {:type "number" :description "[kg edge] Confidence 0.0-1.0"}
                              "max_depth" {:type "integer" :description "[kg] Max traversal depth"}
                              ;; Migration params
                              "path" {:type "string" :description "[migration] Backup file path"}
                              "backend" {:type "string" :description "[migration] Backend filter"}
                              ;; Shared
                              "async" {:type "boolean"
                                       :description "Run in background by default for writes; pass false to wait for the result."}
                              "operations" {:type "array"
                                            :items {:type "object"}
                                            :description "Array of operation objects for batch commands"}
                              "parallel" {:type "boolean"
                                          :description "Run batch operations in parallel (default: false)"}
                              "old-project-id" {:type "string" :description "[rename/migrate] Old project-id"}
                              "new-project-id" {:type "string" :description "[rename/migrate] New project-id"}
                              "dry-run" {:type "boolean" :description "[rename/migrate] Preview mode"}
                              "entry-ids" {:type "array" :items {:type "string"} :description "[migrate-scoped] Entry IDs"}
                              "tag-filter" {:type "string" :description "[migrate-scoped] Tag filter"}}
                 :required ["command"]}
   :handler #'handle-memory})

(defn tool-defs
  "Advertisement-time tool-defs for the memory supertool.

   A FN, not a def: the `relation` enum is registry-backed
   (hive-mcp.knowledge-graph.schema/relation-types) and addons register their
   relation types during initialize!, AFTER this namespace loads. A static enum
   freezes at ns-load and drifts from the set the store actually accepts — that
   is how the core `:relates` relation became a dead capability (advertised
   nowhere, therefore never chosen). Resolving here (registry/get-base-tools
   runs per tools/list, post-init) keeps the advertised enum a faithful mirror.

   Also advertises `predicate`, the free-text lane of the OPEN `:relates`
   relation. Falls back to the static `tool-def` (core enum) if the KG schema
   ns is unresolvable (KG addon absent).

   Folds in the advertised params of every subdomain `canonical-handlers`
   delegates to (kg, migration), so a subdomain param survives the MCP
   boundary instead of being dropped and silently defaulted. Memory's own
   declarations win on conflict.

   requiring-resolve, not a static :require — memory.clj lazily resolves the KG
   namespace by design (DIP; see canonical-handlers)."
  []
  (let [subdomain-props (merge (composite/lazy-resolve-schema-props
                                'hive-mcp.tools.kg/tool-def)
                               (composite/lazy-resolve-schema-props
                                'hive-mcp.tools.consolidated.migration/tool-def))
        base (update-in tool-def [:inputSchema :properties]
                        #(merge subdomain-props %))]
    (try
      ;; Sorted, because this enum lands in the tools span: the FIRST span of
      ;; an LLM request, which a provider caches on its BYTES. relation-types
      ;; answers a SET, so its iteration order shifts the moment an addon
      ;; registers a relation, and an unsorted enum would invalidate the whole
      ;; cached prefix without one relation actually changing.
      (let [relation-names (vec (sort (map name ((requiring-resolve 'hive-mcp.knowledge-graph.schema/relation-types)))))]
        [(-> base
             (assoc-in [:inputSchema :properties "relation" :enum] relation-names)
             (assoc-in [:inputSchema :properties "predicate"]
                       {:type "string"
                        :description (str "[kg edge] Free-text semantic predicate for an OPEN `relates` edge "
                                          "(e.g. \"causes\", \"part-of\", \"motivates\"). Use with relation=\"relates\"; "
                                          "normalized to kebab-case; ignored for structural relations.")}))])
      (catch Exception _ [base]))))

(def AdvertisedToolDef
  "One advertised MCP tool-def: a name, a description and an object
   inputSchema whose properties are keyed by param name."
  [:map
   [:name [:string {:min 1}]]
   [:description :string]
   [:inputSchema [:map [:type [:= "object"]] [:properties [:map-of :string :map]]]]])

(m/=> tool-defs [:=> [:cat] [:vector {:min 1 :max 1} AdvertisedToolDef]])

(def tools [tool-def])
