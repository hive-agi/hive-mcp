(ns hive-mcp.tools.consolidated.git
  "Consolidated Git CLI tool (renamed from magit).

   Delegates to magit handlers. Addons can extend via contribute-commands! \"git\"."
  (:require [hive-mcp.tools.cli :refer [make-batch-handler]]
            [hive-mcp.tools.composite :as composite]
            [hive-mcp.tools.core
 :refer
 [mcp-error emacs-timeout-ms-property git-files-property]]
            [hive-mcp.tools.magit :as magit-handlers]
            [malli.core :as m]
            [hive-spi.tool.contract :as tool-contract]))

(defn parallel-refusal
  "Pure: the refusal message for a batch-commit asked to run in parallel, or nil.

   Each batch-commit operation stages its own files and then commits. Those two
   steps share ONE git index, so two operations interleaved under pmap can
   commit each other's paths (20260906164520-50e229df). Serial is the only
   correct order, and a caller that asks for parallel is refused rather than
   silently serialized, so the request and the behaviour cannot disagree.
   Only a truthy :parallel is refused; false, nil or absent pass."
  [params]
  (when (:parallel params)
    (str "batch-commit/parallel-unsupported: batch-commit runs serially because "
         "every operation stages and commits through the same git index; "
         "omit :parallel or pass false.")))

(m/=> parallel-refusal [:=> [:cat [:maybe :map]] [:maybe [:string {:min 1}]]])

(defn- handle-batch-commit
  "Batch commit multiple operations. Injects :command \"commit\" into each op."
  [{:keys [operations] :as params}]
  (cond
    (or (nil? operations) (empty? operations))
    (mcp-error "operations is required (array of commit parameter objects, each with :message)")

    (parallel-refusal params)
    (mcp-error (parallel-refusal params))

    :else
    (let [batch-fn (make-batch-handler {:commit magit-handlers/handle-magit-commit})
          ops-with-command (mapv #(assoc % :command "commit") operations)]
      (batch-fn (assoc params :operations ops-with-command)))))

(def canonical-handlers
  "The `git` verbs, stored as VARS so a reload of the magit handler namespace
   reaches this table (20260817195749-0d407e9c). Every value here names a var in
   ANOTHER namespace, which is the shape that made the freeze hardest to see: a
   reload of `hive-mcp.tools.magit` rebinds each of those vars and this map went
   on holding the functions the previous load interned, with nothing to say so."
  {:status   #'magit-handlers/handle-magit-status
   :stage    #'magit-handlers/handle-magit-stage
   :commit   #'magit-handlers/handle-magit-commit
   :push     #'magit-handlers/handle-magit-push
   :branches #'magit-handlers/handle-magit-branches
   :log      #'magit-handlers/handle-magit-log
   :diff     #'magit-handlers/handle-magit-diff
   :pull     #'magit-handlers/handle-magit-pull
   :fetch    #'magit-handlers/handle-magit-fetch
   :feature-branches #'magit-handlers/handle-magit-feature-branches
   :batch-commit #'handle-batch-commit})

(def handlers canonical-handlers)

(def handle-git
  "Routes the core `git` commands plus whatever addons contribute under
   \"git\". Named, so the tool-def can register it BY VAR: a handler folded
   into the tool map by value never sees a reload of its own namespace
   (20260817195749-0d407e9c)."
  (composite/build-merged-handler "git" #'canonical-handlers))

(def tool-def
  {:name "git"
   :consolidated true
   :description "Git operations: status (repo state), stage (add files), commit (create commit), push (to remote), branches (list all), log (recent commits), diff (view changes), pull/fetch (from remote), feature-branches (list feature/fix branches; to ship one use `git ship land|status|reconcile`). Every verb works without an editor: git runs on the plain-git CLI backend and never waits on Emacs. When an Emacs daemon answers, Magit is an optional enhancement; with the hive-git addon installed, stage/commit/push share `git local stage|commit|push`'s guard path (literal paths, staged-set scope, :local/root, AI-attribution refusal, index restored on refusal) and a broken guard refuses rather than running unguarded; without hive-git they run on plain git with literal paths, staged-set scope and :local/root checks, but no AI-attribution check. Use command='help' to list all."
   :inputSchema {:type "object"
                 :properties (merge
                              {"command" {:type "string"
                                          :enum ["status" "stage" "commit" "push" "branches" "log" "diff" "pull" "fetch" "feature-branches" "batch-commit" "help"]
                                          :description "Git operation to perform"}
                               "directory" {:type "string"
                                            :description "IMPORTANT: Pass your working directory to target YOUR project"}
                               "message" {:type "string"
                                          :description "Commit message"}
                               "all" {:type "boolean"
                                      :description "Stage all changes before committing"}
                               "include_staged" {:type "boolean"
                                                 :description "With explicit files, also commit other paths already staged (default false; otherwise refuse and name them)"}
                               "set_upstream" {:type "boolean"
                                               :description "Set upstream tracking for new branch"}
                               "count" {:type "integer"
                                        :description "Number of commits to return (default: 10)"}
                               "target" {:type "string"
                                         :enum ["staged" "unstaged" "all"]
                                         :description "What to diff (default: staged)"}
                               "remote" {:type "string"
                                         :description "Specific remote to fetch from"}
                               "operations" {:type "array"
                                             :items {:type "object"
                                                     :properties {"message" {:type "string"}
                                                                  "files" (get git-files-property "files")
                                                                  "all" {:type "boolean"}
                                                                  "include_staged" {:type "boolean"}}
                                                     :required ["message"]}
                                             :description "Array of commit operations for batch-commit. Each operation stages its own files; an explicit file list refuses unrelated staged paths unless include_staged is true."}
                               "parallel" {:type "boolean"
                                           :description "Run batch operations in parallel (default: false). batch-commit refuses true: its operations share one git index."}}
                              git-files-property
                              emacs-timeout-ms-property)
                 :required ["command"]}
   :handler #'handle-git})

(defmethod tool-contract/tool-presentation "git" [_]
  ;; pull overwrites the work tree and contributed verbs delete branches;
  ;; push, pull and fetch reach a remote.
  {:title "Git"
   :annotations {:destructiveHint true :openWorldHint true}})

(def tools [tool-def])
