(ns hive-mcp.tools.projectile
  "Project verb handlers for MCP: info, files, find, search, recent, list.

   With an editor vessel (Emacs + the hive-mcp-projectile addon) they are
   answered by projectile. With no editor they are answered by
   `hive-mcp.tools.project-local` (git, ripgrep/grep, the filesystem), so no
   editor is required."
  (:require [hive-mcp.context.request :as ctx]
            [hive-mcp.tools.core :refer [mcp-error]]
            [taoensso.timbre :as log]
            [hive-spi.editor.services :as svc]
            [clojure.string :as str]
            [malli.core :as m]
            [clojure.data.json :as json]
            [hive-mcp.project.tree :as tree]
            [hive-mcp.project.scope :as project-scope]
            [hive-mcp.extensions.record-hooks :as record-hooks]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; =============================================================================
;; Projectile Integration Handlers (requires hive-mcp-projectile addon)
;; =============================================================================

(def ^:private vessel-never-ran
  "Vessel failures proving the op never ran in an editor: no vessel
   registered, the bridge did not load, or no daemon answered. Every
   projectile op is a read, so answering it locally after one of these is safe."
  #"(?i)capability-unavailable|bridge entrypoints failed to load|circuit breaker open|can't find socket|connection refused|server did not respond|socket.*not available|cannot run program")

(defn editor-absent?
  "Pure: true when the vessel ENVELOPE shows no editor ran the op (see
   `vessel-never-ran`), so the editor-free backend should answer it."
  [{:keys [success error]}]
  (boolean (and (not success) (re-find vessel-never-ran (str error)))))

(m/=> editor-absent? [:=> [:cat [:maybe :map]] :boolean])

(defn- dispatch-projectile
  "Dispatch a closed projectile op; keep the MCP text/error envelope.
   The editor vessel answers first (projectile, when Emacs runs); when no
   editor ran it, `hive-mcp.tools.project-local` answers from git and the
   filesystem, so the verb works with no editor at all."
  [op]
  (let [vessel (svc/invoke :vessel :dispatch op nil)
        {:keys [success result error]}
        (if (editor-absent? vessel)
          (do (log/info "project op: no editor answered, using the local backend" {:op (:op op)})
              ((requiring-resolve 'hive-mcp.tools.project-local/dispatch) op))
          vessel)]
    (if success
      {:type "text" :text result}
      (mcp-error (str "Error: " error)))))

(defn handle-projectile-info
  "Get current project info including name, root, type, and file count.

   Honors `directory` param (with ctx fallback): the :project/info op binds
   Emacs `default-directory` so projectile resolves the requested project
   rather than the JVM cwd. A blank candidate counts as absent; with neither,
   the key is omitted (the op's :directory is optional but must be non-blank
   when present)."
  [{:keys [directory]}]
  (let [dir (some #(when-not (str/blank? %) %)
                  [(some-> directory str) (some-> (ctx/current-directory) str)])]
    (log/info "projectile-info" {:directory dir})
    (dispatch-projectile (cond-> {:op :project/info}
                           dir (assoc :directory dir)))))

(defn handle-projectile-files
  "List files in current project, optionally filtered by pattern.
   A blank pattern lists every file, as an absent one does."
  [{:keys [pattern]}]
  (let [pattern (when-not (str/blank? pattern) pattern)]
    (log/info "projectile-files" {:pattern pattern})
    (dispatch-projectile {:op :project/files :pattern pattern})))

(defn handle-projectile-find-file
  "Find files matching a filename in current project."
  [{:keys [filename]}]
  (log/info "projectile-find-file" {:filename filename})
  (dispatch-projectile {:op :project/find-file :filename filename}))

(defn- strip-trailing-slash [s]
  (let [s (str s)]
    (if (and (> (count s) 1) (str/ends-with? s "/")) (subs s 0 (dec (count s))) s)))

(defn search-directory-refusal
  "Pure: the refusal text when a search names a `directory` other than the
   project the vessel searches (SESSION-DIR), else nil. The :project/search op
   carries no directory, so it always searches the session's project; an
   answer that silently ignored another directory read as 'no other hit'
   (friction 20261111164447-3f1aef0d). A blank or absent directory, or the
   session's own, is fine."
  [directory session-dir]
  (when (and (not (str/blank? directory))
             (not (str/blank? session-dir))
             (not= (strip-trailing-slash directory) (strip-trailing-slash session-dir)))
    (str "project search cannot search " directory ": it searches the session's project ("
         session-dir "), and the search op takes no directory. Nothing was searched. "
         "Search that directory with carto search / fs grep, or run from a session in that project.")))

(m/=> search-directory-refusal [:=> [:cat :any :any] [:maybe :string]])

(defn handle-projectile-search
  "Search project for a pattern using ripgrep or grep. A `directory` other than
   the session's project is refused, not ignored (see `search-directory-refusal`)."
  [{:keys [pattern directory]}]
  (log/info "projectile-search" {:pattern pattern :directory directory})
  (if-let [refusal (search-directory-refusal directory (some-> (ctx/current-directory) str))]
    (mcp-error refusal)
    (dispatch-projectile {:op :project/search :pattern pattern})))

(defn handle-projectile-recent
  "Get recently visited files in current project."
  [_]
  (log/info "projectile-recent")
  (dispatch-projectile {:op :project/recent}))

(defn- root-entity
  "The project-tree entity a projectile ROOT belongs to: the nearest
   .hive-project.edn at or above it. nil for a root in no project."
  [root]
  (let [pid (when (string? root) (project-scope/infer-scope-from-path root))]
    (when (and pid (not= "global" pid))
      {:project/id pid :project/path root})))

(defn- visible-roots
  "The projectile list JSON `text` without the roots whose project the
   :project/visible record hooks hide from the calling session. A root in no
   project is kept. Throws when `text` cannot be read, so nothing unjudged is
   shown."
  [text]
  (let [rows   (json/read-str text)
        judged (mapv (fn [row] [row (root-entity (get row "root"))]) rows)
        shown  (set (map :project/id (tree/visible-projects (keep second judged))))]
    (json/write-str (into [] (keep (fn [[row ent]]
                                     (when (or (nil? ent) (contains? shown (:project/id ent)))
                                       row)))
                          judged))))

(defn handle-projectile-list-projects
  "List all known projectile projects the calling session may see: a root
   whose project the :project/visible record hooks hide (an enclaved project,
   for a session outside its enclave) is left out. With no such hook the
   answer passes through untouched. An answer that cannot be judged is
   refused."
  [_]
  (log/info "projectile-list-projects")
  (let [out (dispatch-projectile {:op :project/list-projects})]
    (if (or (:isError out) (empty? (record-hooks/registered :project/visible)))
      out
      (try
        (assoc out :text (visible-roots (:text out)))
        (catch Exception e
          (log/warn "projectile-list-projects: answer not judged, refused:" (ex-message e))
          (mcp-error "Error: the project list could not be filtered for this session"))))))

(def tools
  "REMOVED: Flat projectile tools no longer exposed. Use consolidated `project` tool."
  [])

;; =============================================================================
;; Contracts
;; =============================================================================

(def ProjectileParams
  "Projectile handler params: an open map; every key optional (nil allowed)."
  [:maybe [:map
           [:directory {:optional true} :any]
           [:pattern {:optional true} [:maybe :string]]
           [:filename {:optional true} [:maybe :string]]]])

(def ProjectileResponse
  "The MCP text envelope on success, or an mcp-error on a failed dispatch."
  [:or
   [:map {:closed true} [:type [:= "text"]] [:text [:maybe :string]]]
   hive-mcp.tools.core/McpErrorResponse])

(def ProjectileHandler
  [:=> [:cat ProjectileParams] ProjectileResponse])

(m/=> handle-projectile-info ProjectileHandler)
(m/=> handle-projectile-files ProjectileHandler)
(m/=> handle-projectile-find-file ProjectileHandler)
(m/=> handle-projectile-search ProjectileHandler)
(m/=> handle-projectile-recent ProjectileHandler)
(m/=> handle-projectile-list-projects ProjectileHandler)
