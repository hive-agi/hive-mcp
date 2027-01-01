(ns hive-mcp.tools.consolidated.project
  "Consolidated project tool — absorbs kanban, config, session, workflow.

   Project's own commands stay flat (info, files, search, etc.).
   Absorbed domains use nested prefixes: 'kanban list', 'config get', etc.
   Addons can extend via contribute-commands! \"project\"."
  (:require [clojure.string :as str]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.dns.result :as result]
            [hive-mcp.project.tree :as tree]
            [hive-mcp.tools.composite :as composite]
            [hive-mcp.tools.core :as tcore]
            [hive-mcp.tools.result-bridge :as rb]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-spi.tool.contract :as tool-contract]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; ── Pure Result-returning functions ───────────────────────────────────────────

(defn- scan*
  [{:keys [directory max_depth force]}]
  (let [effective-dir (or directory (ctx/current-directory) ".")
        opts (cond-> {}
               max_depth (assoc :max-depth max_depth)
               force (assoc :force force))]
    (log/info "project scan" {:directory effective-dir :opts opts})
    (result/ok (tree/scan-project-tree! effective-dir opts))))

(defn- tree*
  [{:keys [project_id]}]
  (log/info "project tree" {:project-id project_id})
  (let [all-projects (tree/query-visible-projects)
        tree-data (tree/build-project-tree all-projects)]
    (if project_id
      (let [descendants (tree/get-descendants tree-data project_id)
            ancestors (tree/get-ancestors tree-data project_id)
            project (get (:by-id tree-data) project_id)]
        (result/ok {:project project
                    :ancestors ancestors
                    :descendants descendants
                    :children (get (:children tree-data) project_id [])}))
      (result/ok {:roots (:roots tree-data)
                  :total-projects (count all-projects)
                  :children (:children tree-data)
                  :projects (mapv #(select-keys % [:project/id :project/path :project/type :project/parent-id])
                                  all-projects)}))))

(defn- staleness*
  [{:keys [directory]}]
  (let [effective-dir (or directory (ctx/current-directory) ".")]
    (log/info "project staleness" {:directory effective-dir})
    (result/ok {:stale (tree/tree-stale? effective-dir)
                :directory effective-dir})))

;; ── Public handlers (MCP boundary) ────────────────────────────────────────────

(defn handle-project-scan [params]
  (rb/result->mcp (rb/try-result :project/scan-failed #(scan* params))))

(m/=> handle-project-scan [:=> [:cat [:maybe :map]] hive-mcp.tools.core/McpResponse])

(defn handle-project-tree [params]
  (rb/result->mcp (rb/try-result :project/tree-failed #(tree* params))))

(m/=> handle-project-tree [:=> [:cat [:maybe :map]] hive-mcp.tools.core/McpResponse])

(defn handle-project-staleness [params]
  (rb/result->mcp (rb/try-result :project/staleness-failed #(staleness* params))))

(m/=> handle-project-staleness [:=> [:cat [:maybe :map]] hive-mcp.tools.core/McpResponse])

;; ── Core project handlers ────────────────────────────────────────────────

(defn- lazy-verb
  "A verb whose implementation is resolved by SYMBOL at call time.

   The projectile verbs are backed by `hive-mcp.tools.projectile`, whose
   editor half is a hive-emacs extraction target, so the kernel may not
   require it. Its editor-free half (`hive-mcp.tools.project-local`, the
   answer when no editor runs) must stay in the kernel. Lazy
   resolution also keeps the property the var table had: a reload reaches the
   handler, because nothing is captured (20260817195749-0d407e9c).

   When the handler cannot be resolved the verb answers an mcp-error naming what is
   missing, rather than throwing an unresolved-symbol error at load."
  [sym]
  (fn [params]
    (if-let [h (swallow/attempt (requiring-resolve sym))]
      (h params)
      (tcore/mcp-error (str "project verb unavailable: " sym
                            " could not be resolved")))))

(def project-handlers
  "The `project` verbs. The projectile-backed ones resolve lazily by symbol
   (see `lazy-verb`); the kernel's own three stay VARS so a reload reaches
   this table (20260817195749-0d407e9c). This subtree is folded into
   `canonical-handlers`, so converting it here un-freezes the same nine
   entries in the root above."
  {:info      (lazy-verb 'hive-mcp.tools.projectile/handle-projectile-info)
   :files     (lazy-verb 'hive-mcp.tools.projectile/handle-projectile-files)
   :search    (lazy-verb 'hive-mcp.tools.projectile/handle-projectile-search)
   :find      (lazy-verb 'hive-mcp.tools.projectile/handle-projectile-find-file)
   :recent    (lazy-verb 'hive-mcp.tools.projectile/handle-projectile-recent)
   :list      (lazy-verb 'hive-mcp.tools.projectile/handle-projectile-list-projects)
   :scan      #'handle-project-scan
   :tree      #'handle-project-tree
   :staleness #'handle-project-staleness})

;; =============================================================================
;; Canonical Handlers — project flat + kanban/config/session/workflow nested
;; =============================================================================

(defn- lazy-subrouter
  "Nest a folded tool whose handler is itself a command router (it `case`s on
   :command) as a `:_handler` leaf. Strips the subdomain prefix from :command
   before delegating, so `project transcript list` reaches the inner router as
   command=\"list\". Resolves the target fn lazily (DIP — no compile coupling)."
  [subdomain sym]
  {:_handler
   (fn [params]
     (let [full (str (:command params))
           pfx  (str subdomain " ")
           sub  (if (str/starts-with? full pfx) (subs full (count pfx)) full)]
       (if-let [h (swallow/attempt (requiring-resolve sym))]
         (h (assoc params :command sub))
         (tcore/mcp-error (str subdomain " not available (handler unresolved)")))))})

(def canonical-handlers
  ;; Subdomain handler trees resolved lazily via composite/lazy-resolve-handlers
  ;; — the four `c-kanban`/`c-config`/`c-session`/`c-workflow` static :requires
  ;; that previously coupled this ns to those consolidators are gone. Same
  ;; nested handler-tree shape; same dispatch behaviour at runtime.
  (merge project-handlers
         {:kanban   (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.kanban/handlers)
          :config   (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.config/handlers)
          :session  (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.session/handlers)
          :workflow (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.workflow/handlers)
          ;; Folded standalone roots re-exposed as ergonomic subdomains.
          ;; migrate-kanban/handlers is a flat leaf map → lazy-resolve directly.
          ;; transcript routes on :command → wrap with prefix-strip subrouter.
          :migrate-kanban (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.migrate-kanban/handlers)
          :transcript     (lazy-subrouter "transcript" 'hive-mcp.tools.consolidated.transcript/handle-transcript)}))

;; Keep backward compat alias
(def handlers canonical-handlers)

(def handle-project
  (composite/build-merged-handler "project" #'canonical-handlers))

;; =============================================================================
;; Tool Definition
;; =============================================================================

(def subdomain-tool-syms
  "The `tools` of every subdomain whose handlers this root folds. Their params
   fold into the root through composite/fold-subdomain-props, as swarm and
   memory do. Without it a subdomain param is dropped at the MCP boundary and
   its handler silently runs on the default."
  '[hive-mcp.tools.consolidated.kanban/tools
    hive-mcp.tools.consolidated.config/tools
    hive-mcp.tools.consolidated.session/tools
    hive-mcp.tools.consolidated.workflow/tools
    hive-mcp.tools.consolidated.migrate-kanban/tools])

(def ^:private base-tool-def
  {:name "project"
   :consolidated true
   :description "Project operations, no editor required: info (project details), files (list files), search (content search), find (find by filename), recent (recently visited with an editor, else recently modified), list (all projects); answered by projectile when an Emacs vessel runs, else from git, ripgrep/grep and the filesystem. Also scan (discover .hive-project.edn hierarchy), tree (query cached hierarchy), staleness (check if rescan needed). Use command='help' to list all."
   :inputSchema {:type "object"
                 :properties {"command" {:type "string"
                                         :description "Project operation. Subdomains: 'kanban list', 'kanban get' (single task by id, unified across kanban + default memory stores), 'kanban retag', 'config get', 'session wrap', 'workflow forge strike', 'migrate-kanban status', 'transcript list'. Use command='help' to list all."}
                              ;; Project params
                              "pattern" {:type "string"
                                         :description "Glob pattern or search pattern"}
                              "filename" {:type "string"
                                          :description "Filename to search for"}
                              "directory" {:type "string"
                                           :description "Working directory for project scope"}
                              "max_depth" {:type "integer"
                                           :description "Maximum scan depth (default: 5)"}
                              "force" {:type "boolean"
                                       :description "Force rescan even if fresh"}
                              "project_id" {:type "string"
                                            :description "Project ID to query tree for / [kanban list] exact-match project filter / [kanban retag] alias for new_project_id"}
                              ;; Kanban params
                              "title" {:type "string" :description "[kanban create|update] Task title. On update a non-blank value replaces the current title in place — entry id, KG edges, status and scope are preserved."}
                              "description" {:type "string" :description "[kanban create|update] Task description. On update a non-blank value replaces the current description; the old text is kept in the card's description-history (kanban history / kanban restore). To add a note, use append_description."}
                              "append_description" {:type "string" :description "[kanban update] Append text to the existing description after a blank line, without replacing it"}
                              "rev" {:type "integer" :description "[kanban restore] Revision number from kanban history (1 = oldest) to put back as the description"}
                              "task_id" {:type "string" :description "[kanban get|update|delete|retag|history|restore] Task ID"}
                              "id" {:type "string" :description "[kanban get] Alias for task_id — entry id to fetch from either store"}
                              "new_status" {:type "string"
                                            :enum ["todo" "inprogress" "inreview" "done"]
                                            :description "[kanban update] Target status"}
                              "new_project_id" {:type "string"
                                                :description "[kanban retag] Target project scope (preserves entry id + KG edges)"}
                              "add_tags" {:type "array" :items {:type "string"}
                                          :description "[kanban retag|update] Extra tags to add. On update they are written in the SAME commit as new_status, so a verdict close is one call: update new_status=done add_tags=[verdict:pass]"}
                              "remove_tags" {:type "array" :items {:type "string"}
                                             :description "[kanban retag|update] Tags to remove (applied after add; on update, in the same commit as new_status)"}
                              "status" {:type "string"
                                        :enum ["todo" "inprogress" "inreview" "done" "all"]
                                        :description "[kanban create] Initial status (default: todo) / [kanban list] Filter by status; status=\"all\" returns EVERY status, done included (with tags, one call is a run's result table). Without status (with hive-knowledge mounted) the default board hides done cards. Aliases inprogress→doing, inreview→review are normalized."}
                              "include_descendants" {:type "boolean"
                                                     :description "[kanban] Include DESCENDANT (child) project tasks (HCR). Default true. Ancestor (parent) tasks are ALWAYS included regardless of this flag ('child sees parent')."}
                              "scope" {:type "string"
                                       :enum ["all"]
                                       :description "[kanban list/status] scope=\"all\" lifts the project filter — whole board across EVERY workspace (opt-in cross-workspace view). Omit for the default scoped view (current project + ancestors [+ descendants])."}
                              "plan_id" {:type "string" :description "[kanban plan-to-kanban] Memory plan entry ID / [workflow forge survey|strike] Restrict the survey and strike to the cards of this converted plan memory"}
                              "plan_path" {:type "string" :description "[kanban plan-to-kanban] File path to plan"}
                              ;; Kanban list filters (token-flood reduction)
                              "query" {:type "string"
                                       :description "[kanban list] Case-insensitive substring match on title + description"}
                              "tags" {:type "array" :items {:type "string"}
                                      :description "[kanban list] Extra required tags beyond ['kanban' status]"}
                              "tag_match" {:type "string"
                                           :enum ["any" "all"]
                                           :description "[kanban list] Tag match semantics for `tags` (default 'all')"}
                              "tags_a" {:type "array" :items {:type "string"}
                                        :description "[kanban diff] Run A tags, e.g. [\"run:AGT-1125R3\"]; read across every status"}
                              "tags_b" {:type "array" :items {:type "string"}
                                        :description "[kanban diff] Run B tags, e.g. [\"run:AGT-1125R4\"]; cards matched on scenario:<x> + persona:<p>"}
                              "priority" {:type "string"
                                          :enum ["high" "medium" "low"]
                                          :description "[kanban list] Filter by exact priority / [kanban create|update] Set the task priority. An update rewrites the `priority-*` tag together with the content field, so `list` and `get` cannot disagree."}
                              "created_after" {:type "string"
                                               :description "[kanban list] ISO-8601 timestamp; only entries with content :created >= this"}
                              "updated_after" {:type "string"
                                               :description "[kanban list] ISO-8601 timestamp; only entries with :updated >= this"}
                              "limit" {:type "integer"
                                       :description "[kanban list] Cap result count after sort (pagination)"}
                              "offset" {:type "integer"
                                        :description "[kanban list] Skip first N results after sort (pagination)"}
                              "fields" {:type "array" :items {:type "string"}
                                        :description "[kanban list] Project each result to a subset of fields (e.g. ['id' 'title'])"}
                              ;; Config params
                              "key" {:type "string" :description "[config] Dotted key path (e.g. \"embeddings.ollama.host\")"}
                              "value" {:description "[config set] Value to set"}
                              ;; Session params
                              "commit_msg" {:type "string" :description "[session complete] Git commit message"}
                              "task_ids" {:type "array" :items {:type "string"}
                                          :description "[session/workflow] Kanban task IDs to mark done"}
                              "agent_id" {:type "string" :description "[session/workflow] Agent ID. wrap/complete: yourself (default) or a ling below you; another session only once it has ended"}
                              "ctx_refs" {:type "object"
                                          :description "[session context-reconstruct] Map of category->ctx-id for ref resolution"}
                              "kg_node_ids" {:type "array" :items {:type "string"}
                                             :description "[session context-reconstruct] KG node IDs for graph traversal seeds"}
                              ;; Workflow params
                              "task_filter" {:type "string" :description "[workflow forge] Title prefix filter for survey"}
                              "max_slots" {:type "integer" :description "[workflow forge strike] Cap on concurrently forged lings (default 10)"}
                              "presets" {:type "array" :items {:type "string"}
                                         :description "[workflow forge strike] Presets applied to every forged ling"}
                              "predicates" {:type "array" :items {:type "string"}
                                            :description "[workflow] Named predicates available at run time"}
                              ;; transcript list|find|digest
                              "agent" {:type "string" :description "[transcript list|find|digest] Agent id prefix, or a glob with * / ?"}
                              "parent" {:type "string" :description "[transcript list|find|digest] Spawning coordinator/ling id"}
                              "since" {:type "string" :description "[transcript list|find|digest] 30m, 2h, 1d or an ISO-8601 instant"}
                              "role" {:type "string" :description "[transcript find] assistant|tool|user"}
                              "tool" {:type "string" :description "[transcript find] Tool name the hit must come from"}
                              "runs" {:type "integer" :description "[transcript find] Newest runs scanned (default 50)"}
                              "card" {:type "string" :description "[transcript list|find] Kanban card id: select exactly the card's exchanges (agents and runs named by its ling:/chat-run:/agent-session:coordinator: tags and claim, plus chat-point runs spawned on it; coordinator entries clipped to claim.since .. the move to review/done). find's query becomes optional"}
                              "full" {:type "boolean" :description "[transcript find card|query|tail|since] Return each entry's whole literal content instead of a 120-char preview"}
                              "max_chars" {:type "integer" :description "[transcript find card|query|tail|since] Return up to N chars of each entry's literal content"}
                              ;; Shared
                              "operations" {:type "array" :items {:type "object"}
                                            :description "Array of operations for batch commands"}
                              "parallel" {:type "boolean"
                                          :description "Run batch operations in parallel (default: false)"}}
                 :required ["command"]}
   :handler #'handle-project})

(def tool-def
  ;; Subdomain params merge UNDER the hand-written ones above, so a root
  ;; description wins over the subdomain's and every subdomain param that the
  ;; root does not restate still reaches its handler.
  (composite/fold-subdomain-props base-tool-def subdomain-tool-syms))

(defmethod tool-contract/tool-presentation "project" [_]
  ;; kanban delete removes a card.
  {:title "Projects, kanban and sessions"
   :annotations {:destructiveHint true :openWorldHint false}})

(def tools [tool-def])
