(ns hive-mcp.tools.crystal
  "Crystal/wrap workflow tools for session crystallization.

   Handles progressive crystallization of session data into long-term memory.

   DDD: Application service layer exposing crystal domain functionality.

   Result DSL: Internal logic returns Result maps ({:ok val} or {:error category}).
   Single try-result boundary at each handler level. Zero nested try-catch."
  (:require [hive-mcp.dns.result :as result]
            [hive-mcp.tools.core :as core :refer [mcp-json mcp-error]]
            [hive-spi.editor.services :as svc]
            [hive-mcp.crystal.core :as crystal]
            [hive-mcp.crystal.harvest.collect :as collect]
            [hive-mcp.crystal.wrap-context :as wrap-context]
            [hive-mcp.crystal.synthesis :as synthesis]
            [hive-mcp.crystal.wrap-scope :as wrap-scope]
            [hive-mcp.swarm.datascript :as ds]
            [hive-mcp.tools.memory.scope :as scope]
            [hive-mcp.events.core :as ev]
            [hive-mcp.events.effects]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.extensions.registry :as ext]
            [clojure.data.json :as json]
            [taoensso.timbre :as log] [hive-dsl.result :refer [rescue]]
            [hive-mcp.embeddings.shared-gate :as embed-gate]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;;; =============================================================================
;;; Result DSL Helpers (boundary pattern)
;;; =============================================================================

(defn- try-result
  "Execute thunk f returning Result; catch unexpected exceptions as error Result.
   Unlike try-effect, expects f to return a Result map directly."
  [category f]
  (try
    (f)
    (catch Exception e
      (log/error e (str (name category) " failed"))
      (result/err category {:message (.getMessage e)}))))

(defn- result->mcp
  "Convert Result to MCP response.
   {:ok data} -> (mcp-json data), {:error ...} -> (mcp-error message)."
  [r]
  (if (result/ok? r)
    (mcp-json (:ok r))
    (mcp-error (or (:message r) (:cause r) (str (:error r))))))

;;; =============================================================================
;;; Extension Delegation Helpers
;;; =============================================================================

;;; =============================================================================
;;; Shared Helpers (pure calculations)
;;; =============================================================================

(defn- hive-mcp-el-available?
  "Check if hive-mcp.el is loaded in Emacs."
  []
  (let [{:keys [success result]} (svc/invoke :vessel :dispatch {:op :crystal/available?} 5000)]
    (and success (= result "t"))))

(defn resolve-agent
  "The agent a wrap runs as. Every wrap entry point (session wrap, workflow
   wrap, session complete, the :wrap-crystallize effect) lands here or calls
   `ctx/current-session-agent-id` itself, the resolver `session whoami` uses:
   an explicit specific `agent_id` wins, and a blank one or the bare
   `coordinator` role resolves to the transport's caller id, so a coordinator
   session wraps as its own `coordinator:<session>`. Then the ling env var,
   then the shared role as a last resort, logged.
   Kanban 20261002152638-34671747."
  [params]
  (or (ctx/current-session-agent-id params)
      (let [env-id (System/getenv "CLAUDE_SWARM_SLAVE_ID")]
        (log/warn "wrap-crystallize: no agent_id and no caller id."
                  (if env-id
                    (str "Falling back to env var " env-id)
                    "Defaulting to 'coordinator'. Lings should pass agent_id explicitly."))
        (or env-id ctx/coordinator-role))))

;;; =============================================================================
;;; Side-Effect Helpers (isolated actions)
;;; =============================================================================

(defn- fetch-elisp-data
  "Fetch editor-only wrap data from the elisp side. Returns data map or nil:
   nil when no editor daemon answers, which never fails the wrap."
  [effective-dir]
  (when (hive-mcp-el-available?)
    (let [{:keys [success result]} (svc/invoke :vessel :dispatch
                                             (cond-> {:op :crystal/wrap-gather}
                                               effective-dir (assoc :directory effective-dir))
                                             5000)]
      (when success
        (rescue nil (json/read-str result :key-fn keyword))))))

(defn gather-context
  "The context a wrap-gather carries: the editor-free git/recent-files half
   (always, from plain git and the filesystem) plus the editor's answer (the
   already-fetched ELISP-DATA) under :editor when an Emacs daemon answered.
   No editor means the local half only, never a missing field."
  [effective-dir elisp-data]
  (wrap-context/merge-context (wrap-context/local-context effective-dir)
                              elisp-data))

(m/=> gather-context [:=> [:cat :any :any] :map])

;;; =============================================================================
;;; Auto-KG Edge Creation
;;; =============================================================================

(defn- build-crystal-edges-default
  "Default: no KG edges. Addon overrides when available."
  [_params]
  {:derived-from nil :co-accessed nil :total-edges 0 :capped? false})

(defn- ck-a
  "Create KG edges for wrap crystallization.
   Delegates to addon extension if available, otherwise uses default."
  [summary-id harvested project-id agent-id & {:as opts}]
  (let [params (merge {:summary-id summary-id
                       :harvested harvested
                       :project-id project-id
                       :agent-id agent-id}
                      opts)]
    (if-let [f (ext/get-extension :ck/a)]
      (f params)
      (build-crystal-edges-default params))))

;;; =============================================================================
;;; Harvest / Crystallize Helpers
;;; =============================================================================

(defn- caller-scope
  "`wrap-scope/caller-scope` of a wrap asked for AGENT-ID by the request in
   flight."
  [agent-id]
  (wrap-scope/caller-scope agent-id (:id (ctx/current-attribution agent-id))))

(defn wrap-refusal
  "Why the request in flight may not wrap AGENT-ID, naming both, or nil when it
   may. For an entry point that changes something before the harvest, which
   refuses by itself."
  [agent-id]
  (:refused (caller-scope agent-id)))

(m/=> wrap-refusal [:=> [:cat [:maybe :string]] [:maybe :string]])

(defn- harvest
  "Harvest session data. Returns Result, its :ok the harvest with the :roots it
   was taken for. OPTS go to `collect/harvest-all` too.

   Scoped to the caller (`wrap-scope/caller-scope`): the agent, its own lings
   and the identity its writes are attributed to restrict everything but the git
   commits to what they did in the directory's project, so a wrap cannot
   summarize another session's work. An agent the caller may not wrap is
   refused, with nothing taken. Kanban 20261002152638-34671747."
  ([effective-dir agent-id] (harvest effective-dir agent-id {}))
  ([effective-dir agent-id opts]
   (let [scope (caller-scope agent-id)]
     (if-let [why (:refused scope)]
       (result/err :crystal/wrap-refused {:message why})
       (result/let-ok [harvested (result/try-effect*
                                  :crystal/harvest-failed
                                  (collect/harvest-all
                                   (merge opts {:directory effective-dir :agent-id agent-id} scope)))]
         (if (some #(= "harvest-all" (:fn %)) (:errors harvested))
           (result/err :crystal/harvest-failed
                       {:message "The harvest failed; what it had taken is kept for the next wrap."})
           (result/ok (vary-meta harvested assoc ::roots (:roots scope)))))))))

(defn- reset-session-starts!
  "Boundary: the sessions a finished wrap of HARVESTED was taken for, AGENT-ID's
   among them, begin anew."
  [agent-id harvested]
  (run! crystal/reset-session-start! (distinct (cons agent-id (::roots (meta harvested))))))

(defn- crystallize-session-result
  "Run crystallize-session, handling domain-level :error. Returns Result.
   A result with BOTH :summary-id and :error/:lifecycle-error is a partial
   success — the entry was stored but lifecycle ops had issues. Treat as ok.
   When no summary was stored, whatever the reason, HARVESTED goes back to the
   queue it was taken from (`collect/give-back!`)."
  [harvested project-id]
  (let [r (try
            (let [r (synthesis/synthesize harvested)]
              (if (and (:error r) (not (:summary-id r)))
                (result/err :crystal/crystallize-failed
                            {:message (:error r) :project-id project-id})
                (result/ok r)))
            (catch Throwable t
              (result/err :crystal/crystallize-failed
                          {:message (or (ex-message t) (str (class t)))})))]
    (when-not (:summary-id (:ok r))
      (collect/give-back! harvested))
    r))

(defn wrap-notify-data
  "Build the notification from harvested memory IDs and successfully stored
   summaries. A multi-project synthesis writes multiple summaries; only IDs
   returned by successful stores count as newly written entries."
  [agent-id harvested cr-result project-id stats]
  (let [cards-moved (vec (:cards-moved harvested))
        created-ids (->> (concat (map :id (:memory-ids-created harvested))
                                 (map :summary-id (or (:sub-summaries cr-result)
                                                      [cr-result])))
                         (remove nil?)
                         distinct
                         vec)]
    (cond-> {:agent-id agent-id
             :session-id (:session cr-result)
             :project-id project-id
             :created-ids created-ids
             :stats (assoc stats :wrapped (count created-ids))}
      (seq cards-moved) (assoc :cards-moved cards-moved))))

(defn- emit-wrap-notify!
  "Best-effort event dispatch for wrap notification."
  [agent-id harvested cr-result project-id stats]
  (try
    (ev/dispatch [:crystal/wrap-notify
                  (wrap-notify-data agent-id harvested cr-result project-id stats)])
    (log/info "wrap-crystallize: emitted wrap_notify for" agent-id "project:" project-id
              "summary-id:" (:summary-id cr-result))
    (catch Exception e
      (log/warn "wrap-crystallize: failed to emit wrap_notify:" (.getMessage e)))))

;;; =============================================================================
;;; Pure Logic Functions (Result-returning)
;;; =============================================================================

(defn- gather*
  "Gather session data. Returns Result with combined crystal + elisp data. It
   stores nothing, so its harvest only looks (:peek?)."
  [{:keys [directory] :as params}]
  (let [effective-dir (or directory (ctx/current-directory))
        effective-agent (resolve-agent params)]
    (log/info "wrap-gather with crystal harvesting" (str "directory:" effective-dir))
    (result/let-ok [harvested (harvest effective-dir effective-agent {:peek? true})]
                   (let [elisp-result (fetch-elisp-data effective-dir)
                         context (gather-context effective-dir elisp-result)]
                     (result/ok {:crystal harvested
                                 :elisp elisp-result
                                 :context context
                                 :session (:session harvested)
                                 :summary (merge (:summary harvested)
                                                 {:has-elisp-data (some? elisp-result)
                                                  :has-local-context true})})))))

(defn- no-activity-answer
  "What a wrap that found nothing to summarize answers: whose activity it
   looked for, in which project, and the session start it counted from (nil,
   and said so, when none is recorded). Pure."
  [harvested agent-id project-id]
  (let [start (get-in harvested [:session-timing :session-start])]
    {:skipped true
     :reason "no-activity"
     :message (str "No activity by " agent-id " or its lings in " project-id
                   (if start
                     (str " since its session start " start)
                     " (no session start is recorded for it)")
                   "; no synthesis written.")
     :session-start start
     :scope {:project-id project-id :agent-id agent-id}
     :cards-moved []
     :session (:session harvested)
     :project-id project-id
     :stats (:summary harvested)}))

(defn- crystallize*
  "Crystallize session data into long-term memory. Returns Result.

   The harvest is scoped to the caller's project and lineage (see `harvest`).
   When nothing is left after that scoping the wrap writes NO synthesis and
   says whose activity it looked for, rather than summarizing another
   session. Kanban 20261002152638-34671747."
  [{:keys [directory] :as params}]
  (let [effective-dir (or directory (ctx/current-directory))
        effective-agent (resolve-agent params)
        project-id (scope/get-current-project-id effective-dir)
        t-start (System/currentTimeMillis)]
    (log/info "wrap-crystallize" (str "agent-id:" effective-agent " directory:" effective-dir))
    (result/let-ok [harvested (harvest effective-dir effective-agent)
                    _t1 (do (log/info "wrap-crystallize: harvest" (- (System/currentTimeMillis) t-start) "ms")
                            (result/ok nil))]
      (if-not (crystal/meaningful-harvest? harvested)
        (do
          (log/info "wrap-crystallize: skipped no-activity"
                    "agent:" effective-agent "project:" project-id)
          (collect/give-back! harvested)
          (reset-session-starts! effective-agent harvested)
          (result/ok (no-activity-answer harvested effective-agent project-id)))
        (result/let-ok [cr-result (crystallize-session-result harvested project-id)
                        _t2 (do (log/info "wrap-crystallize: crystallize" (- (System/currentTimeMillis) t-start) "ms")
                                (result/ok nil))]
          (let [safe-stats (or (when (map? (:stats cr-result)) (:stats cr-result)) {})
                summary-id (:summary-id cr-result)]
            (when summary-id
              (future (embed-gate/with-lane :batch (try
                  (let [kg-result (ck-a summary-id harvested project-id effective-agent)]
                    (log/info "wrap-crystallize: KG edges completed"
                              "edges:" (:total-edges kg-result)
                              "capped?" (:capped? kg-result)))
                  (catch Throwable t
                    (log/warn "wrap-crystallize: KG edges failed" (ex-message t)))))))
            (emit-wrap-notify! effective-agent harvested cr-result project-id safe-stats)
            (when summary-id
              (reset-session-starts! effective-agent harvested))
            (log/info "wrap-crystallize: total" (- (System/currentTimeMillis) t-start) "ms")
            (result/ok (assoc cr-result
                              :project-id project-id
                              :agent-id effective-agent
                              :cards-moved (vec (:cards-moved harvested))))))))))

(defn- permeate*
  "Process wrap queue entries. Returns Result."
  [{:keys [directory include_children]}]
  (let [effective-dir (or directory (ctx/current-directory))
        project-id (scope/get-current-project-id effective-dir)
        include-children? (not (false? include_children))]
    (log/info "permeate-crystals: processing wrap queue for project:" project-id
              "include-children:" include-children?)
    (let [queue-items (if include-children?
                        (ds/get-unprocessed-wraps-for-hierarchy project-id)
                        (ds/get-unprocessed-wraps-for-project project-id))
          agent-ids (mapv :wrap-queue/agent-id queue-items)
          project-ids (distinct (map :wrap-queue/project-id queue-items))]
      (doseq [item queue-items]
        (ds/mark-wrap-processed! (:wrap-queue/id item)))
      (result/ok {:processed (count queue-items)
                  :agent-ids agent-ids
                  :project-id project-id
                  :project-ids-matched (vec project-ids)
                  :include-children include-children?
                  :status "ok"}))))

;;; =============================================================================
;;; Public Handlers (thin boundary: try-result + result->mcp)
;;; =============================================================================

(defn handle-wrap-gather
  "Gather session data for wrap workflow without storing.

   Uses progressive crystallization to harvest:
   - Session progress notes (from kanban completions)
   - Completed tasks (ephemeral notes tagged session-progress)
   - Git commits since session start
   - Recall patterns (for smart promotion)

   Params:
   - directory: Working directory for git operations.

   Returns gathered data for confirmation before crystallization."
  [params]
  (result->mcp (try-result :crystal/gather-failed #(gather* params))))

(defn handle-wrap-crystallize
  "Crystallize session data into long-term memory.

   Takes harvested data (from wrap-gather) and:
   1. Creates session summary (short-term duration)
   2. Promotes entries that meet score threshold
   3. Flushes recall buffer
   4. Emits wrap_notify event for hivemind permeation

   Params:
   - agent_id (REQUIRED for lings): Ling's slave-id.
   - directory: Working directory for project scoping.

   Call after wrap-gather when ready to persist."
  [params]
  (result->mcp (try-result :crystal/crystallize-failed #(crystallize* params))))

(defn handle-permeate-crystals
  "Process wrap queue entries from ling sessions.

   Coordinator calls this to process wrap notifications from lings:
   1. Gets unprocessed wraps from DataScript queue (filtered by project)
   2. Marks each as processed
   3. Returns stats about what was permeated

   Params:
   - directory: Working directory for project scoping.
   - include_children: When true (default), includes wraps from child projects."
  [params]
  (result->mcp (try-result :crystal/permeate-failed #(permeate* params))))

;;; =============================================================================
;;; Contracts
;;; =============================================================================

(def WrapNotify
  "The :crystal/wrap-notify payload wrap-notify-data builds."
  [:map
   [:agent-id :any]
   [:session-id :any]
   [:project-id :any]
   [:created-ids [:vector :any]]
   [:stats [:map [:wrapped [:int {:min 0}]]]]])

(m/=> resolve-agent [:=> [:cat [:maybe :map]] :string])

(m/=> wrap-notify-data
      [:=> [:cat :any [:maybe :map] [:maybe :map] :any [:maybe :map]] WrapNotify])

;; The handlers are try-result boundaries: one MCP text response, never a throw.
(m/=> handle-wrap-gather [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-wrap-crystallize [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-permeate-crystals [:=> [:cat [:maybe :map]] core/McpResponse])

;; Tool definitions
(def tools
  "REMOVED: Flat crystal tools no longer exposed. Use consolidated `session` tool with `wrap` command."
  [])
