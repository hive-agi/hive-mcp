(ns hive-mcp.tools.consolidated.session
  "Consolidated Session CLI tool for lifecycle and context store operations."
  (:require [hive-mcp.tools.cli :refer [make-cli-handler]]
            [hive-mcp.tools.session-complete :as session-handlers]
            [hive-mcp.tools.result-bridge :as rb]
            [hive-mcp.tools.core :as tc :refer [mcp-error mcp-json]]
            [hive-mcp.tools.crystal :as crystal]
            [hive-mcp.tools.catchup :as catchup]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.channel.context-store :as ctx-store]
            [hive-mcp.context.reconstruction :as reconstruction]
            [hive-mcp.dns.result :as result]
            [hive-mcp.tools.memory.scope :as scope]
            [taoensso.timbre :as log]
            [hive-mcp.tools.consolidated.session-config :as session-config]
            [hive-mcp.embeddings.shared-gate :as embed-gate]
            [malli.core :as m]
            [hive-mcp.crystal.history :as history]
            [hive-mcp.crystal.trajectory :as trajectory]
            [hive-mcp.channel.wrap-receipt :as wrap-receipt]
            [hive-mcp.channel.journal-core :as jc]
            [hive-mcp.channel.wrap-receipt-journal :as wj]))

;; Loading the session tool makes the memory domain the `trajectory` catchup
;; block's contributor (SYNTHESIS-HISTORY slice (d)); the kernel catchup only
;; composes registered blocks and never names it.
(trajectory/register!)

(defn- evict-agent-context!
  "Evict context-store entries for a completing agent."
  [agent-id]
  (when (and agent-id (not= agent-id "unknown") (not= agent-id "coordinator"))
    (try
      (let [tags #{(str "agent:" agent-id)
                   (str "session:" agent-id)
                   agent-id}
            n (ctx-store/evict-by-tags! tags)]
        (when (pos? n)
          (log/info "evict-agent-context! evicted" n "entries for" agent-id))
        {:evicted n})
      (catch Exception e
        (log/warn "evict-agent-context! failed for" agent-id ":" (.getMessage e))
        {:evicted 0 :error (.getMessage e)}))))

(defn- trigger-gc-sweep!
  "Trigger bounded atom GC sweep before crystallization (gc-fix-5).
   Evicts stale/over-capacity entries to free memory before session wrap.
   Non-fatal: if sweep fails, session lifecycle continues."
  []
  (try
    (when-let [trigger-fn (requiring-resolve 'hive-mcp.events.handlers.lifecycle/trigger-sweep!)]
      (let [result (trigger-fn)]
        (when (and (map? result) (pos? (get result :total-evicted 0)))
          (log/info "[gc-fix-5] Pre-crystallization GC sweep evicted"
                    (:total-evicted result) "entries from"
                    (:atom-count result) "atoms in"
                    (:duration-ms result) "ms"))
        result))
    (catch Exception e
      (log/warn "[gc-fix-5] GC sweep failed (non-fatal):" (.getMessage e))
      {:total-evicted 0 :error (.getMessage e)})))

;; ── Pure Result-returning functions ───────────────────────────────────────────

(defn- keywordize-refs
  "Normalize string-keyed ctx_refs map to keyword-keyed."
  [ctx_refs]
  (reduce-kv (fn [m k v] (assoc m (keyword k) v)) {} ctx_refs))

(defn- context-put*
  "Store data in ephemeral context store. Returns Result."
  [{:keys [data tags ttl_ms]}]
  (if-not data
    (result/err :session/context-put {:message "Missing required field: data"})
    (let [args (cond-> []
                 tags   (into [:tags (set tags)])
                 ttl_ms (into [:ttl-ms (long ttl_ms)]))
          id (apply ctx-store/context-put! data args)]
      (result/ok {:ctx-id id :ttl-ms (or ttl_ms ctx-store/default-ttl-ms)}))))

(defn- context-get*
  "Retrieve entry from context store by ID. Returns Result."
  [{:keys [ctx_id]}]
  (if-not ctx_id
    (result/err :session/context-get {:message "Missing required field: ctx_id"})
    (if-let [entry (ctx-store/context-get ctx_id)]
      (result/ok entry)
      (result/ok {:not-found true :ctx-id ctx_id}))))

(defn- context-query*
  "Query context store entries by tags. Returns Result."
  [{:keys [tags limit]}]
  (let [args (cond-> []
               tags  (into [:tags (set tags)])
               limit (into [:limit (long limit)]))
        results (apply ctx-store/context-query args)]
    (result/ok {:count (count results) :entries results})))

(defn- context-evict*
  "Remove entry from context store by ID. Returns Result."
  [{:keys [ctx_id]}]
  (if-not ctx_id
    (result/err :session/context-evict {:message "Missing required field: ctx_id"})
    (let [removed? (ctx-store/context-evict! ctx_id)]
      (result/ok {:evicted removed? :ctx-id ctx_id}))))

(defn- context-stats*
  "Return context store statistics. Returns Result."
  [_params]
  (result/ok (ctx-store/context-stats)))

(defn- context-reconstruct*
  "Reconstruct compressed context from context-store refs and KG traversal. Returns Result."
  [{:keys [ctx_id ctx_refs kg_node_ids scope directory]}]
  (let [effective-refs (cond
                         (seq ctx_refs)
                         (keywordize-refs ctx_refs)

                         ctx_id
                         (when-let [entry (ctx-store/context-get ctx_id)]
                           (let [data (:data entry)]
                             (if (map? data) data {})))

                         :else {})
        effective-kg-ids (vec (or kg_node_ids []))
        effective-scope (or scope
                            (when directory
                              (scope/get-current-project-id directory)))
        r (reconstruction/reconstruct-context
           (or effective-refs {})
           effective-kg-ids
           effective-scope)]
    (result/ok {:reconstructed r
                :chars (count r)
                :refs-count (count effective-refs)
                :kg-nodes-count (count effective-kg-ids)})))

;; ── Public handlers (MCP boundary) ────────────────────────────────────────────

(defn handle-whoami
  "Return the calling agent's identity context."
  [{:keys [directory] :as args}]
  (let [effective-dir (or directory
                          (ctx/current-directory)
                          (System/getProperty "user.dir"))
        effective-agent-id (or (ctx/current-session-agent-id args)
                               (session-config/swarm-slave-id)
                               "unknown")
        project-id (when effective-dir
                     (scope/get-current-project-id effective-dir))]
    (log/info "session-whoami" {:agent effective-agent-id :project project-id :cwd effective-dir})
    (mcp-json {:agent-id   effective-agent-id
               :project-id project-id
               :cwd        effective-dir})))

(m/=> handle-whoami [:=> [:cat [:maybe :map]] tc/McpJsonResponse])

(defn- wrap-async!
  "Execute wrap crystallization + eviction in background thread.
   Logs completion/failure. Notifies via hivemind shout (already in crystallize path).
   Records every stage through wrap-receipt so the caller can later look up the outcome
   with `session wrap-status job_id=<id>` (20261128022024-433bd72c).

   `agent-id` must already be resolved on the request thread (handle-wrap
   does it with crystal/resolve-agent): the future runs after the request
   returns, so the identity is handed over as a value instead of being read
   from a context the background thread may no longer see."
  [owner job-id agent-id directory]
  (let [t0 (System/currentTimeMillis)]
    (future (embed-gate/with-lane :batch (try
        (wrap-receipt/record-stage! owner job-id :harvest)
        (trigger-gc-sweep!)
        (wrap-receipt/record-stage! owner job-id :crystallize)
        (let [crystallize-result (crystal/handle-wrap-crystallize {:directory directory :agent_id agent-id})]
          (wrap-receipt/record-stage! owner job-id :evict)
          (evict-agent-context! agent-id)
          (wrap-receipt/record-completed! owner job-id
            {:summary-id (:summary-id crystallize-result)
             :created-ids (:created-ids crystallize-result)
             :stats (:stats crystallize-result)
             :partial-failures (:partial-failures crystallize-result)
             :skipped (when (empty? (:created-ids crystallize-result)) :no-activity)})
          (log/info "session-wrap: DONE" (- (System/currentTimeMillis) t0) "ms"))
        (catch Throwable t
          (wrap-receipt/record-failed! owner job-id
            {:stage :crystallize :error (ex-message t)})
          (log/error t "session-wrap: background crystallization failed"
                     {:agent agent-id :job-id job-id :elapsed-ms (- (System/currentTimeMillis) t0)})))))))

(defn handle-wrap
  "Wrap session -- fire-and-forget crystallization.
   Returns immediately after kicking off harvest+crystallize in background.
   Completion notified via hivemind shout (:crystal/wrap-notify).

   The caller is resolved HERE, on the request thread, through
   crystal/resolve-agent (the whoami resolver), and both the response and the
   background crystallization use that one value. Kanban 20261002152638-34671747.

   Now records a durable receipt: the response carries :job-id :owner :durable
   so the caller can poll `session wrap-status job_id=<id>` without consuming
   anyone's wrap row (20261128022024-433bd72c + Deltas 20261128022332-45c11773).

   OWNER comes from trusted transport context, never from payload (Delta 1).
   DEGRADED acceptance (Delta 3): the work still runs when the journal cannot
   be written, and :durable false + :receipt {:available? false} are reported."
  [{:keys [directory] :as params}]
  (let [directory (or directory (ctx/current-directory))
        agent-id  (crystal/resolve-agent params)
        owner     (ctx/current-owner-id)
        job-id    (wrap-receipt/new-job-id)
        kind      :wrap]
    (log/info "session-wrap: START (async)" {:agent agent-id :directory directory :owner owner :job-id job-id})
    (let [{:keys [durable? degraded already-accepted?]}
          (if owner
            (wrap-receipt/record-accepted! owner job-id {:directory directory :agent-id agent-id :kind kind})
            {:durable? false :degraded "no transport session id; receipt is untethered" :already-accepted? false})]
      (wrap-async! (or owner :unsigned) job-id agent-id directory)
      (if durable?
        (mcp-json {:status "wrap-started"
                   :agent-id agent-id
                   :directory directory
                   :job-id job-id
                   :owner owner
                   :durable true
                   :receipt-via (str "session wrap-status job_id=" job-id)
                   :message "Crystallization running in background. Completion notified via hivemind."})
        (mcp-json {:status "wrap-started"
                   :agent-id agent-id
                   :directory directory
                   :job-id job-id
                   :owner owner
                   :durable false
                   :receipt {:available? false :reason degraded}
                   :message "Crystallization running in background. Completion notified via hivemind."})))))

(m/=> handle-wrap [:=> [:cat [:maybe :map]] tc/McpJsonResponse])

(defn handle-wrap-status
  "Look up the receipt for a wrap job by exact job-id. Read-only: touches
   nothing, no prune, no mark, no TTL. Safe to poll.

   OWNER comes from trusted transport context (Delta 1), so only the session
   that started the wrap can read its receipt. With no owner (no credential,
   no transport id), answers a typed error rather than a nil read.

   No `latest` fallback (Delta 2): with no job_id answers a typed error.
   A degraded journal answers :state :unrecorded, distinct from :unknown
   (Delta 3)."
  [{:keys [job_id]}]
  (let [owner (ctx/current-owner-id)]
    (cond
      (not owner)
      (mcp-error "wrap-status requires a transport session id that is absent from this request context")

      (not job_id)
      (mcp-error "wrap-status requires :job_id; there is no browse-by-latest (Delta 2)")

      :else
      (let [status (wrap-receipt/lookup owner job_id)]
        (if status
          (mcp-json status)
          (let [jc-status (-> (hive-mcp.channel.journal-core/status
                                hive-mcp.channel.wrap-receipt-journal/default-path-sub)
                              :degraded)]
            (if jc-status
              (mcp-json {:job-id job_id :owner owner :state :unrecorded
                         :reason (str "journal is degraded; this job was never written: " jc-status)})
              (mcp-json {:job-id job_id :owner owner :state :unknown}))))))))

(m/=> handle-wrap-status [:=> [:cat [:maybe :map]] tc/McpJsonResponse])

(defn- auto-arm-coordinator-inbox!
  "Bind a coordinator caller to its encoded inbox (`coordinator-<pid>`) so no
   explicit `inbox arm` is needed. Off the request thread (arming talks to the
   broker) and never throws: a missing bus or a non-coordinator caller is a
   no-op."
  [params]
  (try
    (let [caller (or (some-> (:_caller_id params) str not-empty)
                     (ctx/current-caller-id))]
      (when caller
        (future
          (try
            (when-let [arm! (requiring-resolve 'hive-mcp.tools.consolidated.inbox/auto-arm!)]
              (let [r (arm! caller)]
                (log/debug "session-catchup: coordinator inbox auto-arm" r)))
            (catch Throwable t
              (log/debug t "session-catchup: coordinator inbox auto-arm failed"))))))
    (catch Throwable t
      (log/debug t "session-catchup: coordinator inbox auto-arm skipped"))))

(defn handle-catchup
  "Restore session context from Chroma memory.
   Delegates to catchup/handle-native-catchup which already returns MCP response.
   A coordinator caller is also auto-armed on its encoded inbox."
  [{:keys [directory] :as params}]
  (log/info "session-catchup" {:directory directory})
  (auto-arm-coordinator-inbox! params)
  (let [r (rb/try-result :session/catchup-failed
                         #(result/ok (catchup/handle-native-catchup params)))]
    (if (result/ok? r)
      (:ok r)
      (mcp-error (str "Catchup failed: " (or (:message r) (str (:error r))))))))

(m/=> handle-catchup [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-context-put
  "Store data in ephemeral context store, returns ctx-id for pass-by-reference."
  [params]
  (rb/result->mcp (rb/try-result :session/context-put-failed #(context-put* params))))

(m/=> handle-context-put [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-context-get
  "Retrieve entry from context store by ID."
  [params]
  (rb/result->mcp (rb/try-result :session/context-get-failed #(context-get* params))))

(m/=> handle-context-get [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-context-query
  "Query context store entries by tags."
  [params]
  (rb/result->mcp (rb/try-result :session/context-query-failed #(context-query* params))))

(m/=> handle-context-query [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-context-evict
  "Remove entry from context store by ID."
  [params]
  (rb/result->mcp (rb/try-result :session/context-evict-failed #(context-evict* params))))

(m/=> handle-context-evict [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-context-stats
  "Return context store statistics."
  [params]
  (rb/result->mcp (rb/try-result :session/context-stats-failed #(context-stats* params))))

(m/=> handle-context-stats [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-context-reconstruct
  "Reconstruct compressed context from context-store refs and KG traversal."
  [params]
  (rb/result->mcp (rb/try-result :session/context-reconstruct-failed #(context-reconstruct* params))))

(m/=> handle-context-reconstruct [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-complete
  "Complete a ling session with GC sweep and context eviction.
   Runs GC sweep before crystallization to free memory (gc-fix-5)."
  [{:keys [agent_id] :as params}]
  ;; gc-fix-5: Run bounded atom GC sweep before crystallization
  (let [gc-result (trigger-gc-sweep!)]
    (log/debug "session-complete: GC sweep result" gc-result))
  (let [result (session-handlers/handle-session-complete params)
        effective-agent (crystal/resolve-agent {:agent_id agent_id})
        eviction (evict-agent-context! effective-agent)]
    (when eviction
      (log/info "session-complete: context eviction" eviction))
    result))

(m/=> handle-complete [:=> [:cat [:maybe :map]] :map])

(defn history*
  "`session history` over PORT (a `crystal.history/ISummaryHistory`, nil when
   no store or KG is up). The project is `project_id` when given, else the
   project of `directory` (or the request's directory). Returns a Result whose
   :ok is the History plus its compact :text render."
  [port {:keys [directory project_id limit]}]
  (let [project-id (or (some-> project_id str not-empty)
                       (scope/get-current-project-id
                        (or directory (ctx/current-directory))))]
    (if (nil? port)
      (result/err :session/history-unavailable
                  {:message "session history needs a memory store and the KG; neither port is up"
                   :project-id project-id})
      (result/ok (history/report port project-id limit)))))

(m/=> history* [:=> [:cat :any [:maybe :map]] :map])

(defn handle-history
  "Walk the :supersedes chain of wrap summaries of the current project,
   newest first, bounded by `limit` (default 10, max 100) and a cycle guard.
   Answers the data shape plus a compact text render under :text."
  [params]
  (rb/result->mcp (rb/try-result :session/history-failed
                                 #(history* (history/store-history) params))))

(m/=> handle-history [:=> [:cat [:maybe :map]] tc/McpResponse])

(def handlers
  "The `session` verbs, stored as VARS so a reload of THIS namespace reaches the
   table (20260817195749-0d407e9c). Every value is a local def, which is the
   case where the freeze is easiest to miss: reloading the file rebinds each
   `handle-*` and rebuilds this map in the same pass, so the table looks fresh.
   It is fresh only because the whole file reloaded — a targeted reload of one
   handler, or a table captured by a caller that did not reload, still sees the
   old function."
  {:complete             #'handle-complete
   :wrap                 #'handle-wrap
   :wrap-status          #'handle-wrap-status
   :whoami               #'handle-whoami
   :catchup              #'handle-catchup
   :history              #'handle-history
   :context-put          #'handle-context-put
   :context-get          #'handle-context-get
   :context-query        #'handle-context-query
   :context-evict        #'handle-context-evict
   :context-stats        #'handle-context-stats
   :context-reconstruct  #'handle-context-reconstruct})

(def handle-session
  (make-cli-handler #'handlers))

(def tool-def
  {:name "session"
   :consolidated true
   :description "Session lifecycle: complete (commit + kanban + wrap + shout), wrap (crystallize only without commit), whoami (get agent identity context), catchup (restore session context from memory), history (the project's wrap summaries newest-first along their :supersedes chain, with date + one-line digest; limit default 10, max 100). Context store: context-put (store data, get ID), context-get (retrieve by ID), context-query (search by tags), context-evict (remove by ID), context-stats (store metrics), context-reconstruct (compressed reconstruction from refs). Use command='help' to list all."
   :inputSchema {:type "object"
                 :properties {"command" {:type "string"
                                         :enum ["complete" "wrap" "wrap-status" "whoami" "catchup" "history"
                                                "context-put" "context-get" "context-query"
                                                "context-evict" "context-stats"
                                                "context-reconstruct" "help"]
                                         :description "Session operation to perform"}
                              "commit_msg" {:type "string"
                                            :description "Git commit message (required for complete)"}
                              "task_ids" {:type "array"
                                          :items {:type "string"}
                                          :description "Kanban task IDs to mark done"}
                              "agent_id" {:type "string"
                                          :description "Ling's slave-id (CLAUDE_SWARM_SLAVE_ID)"}
                              "directory" {:type "string"
                                           :description "Working directory for git/kanban scoping; [history] the project whose chain is walked"}
                              "project_id" {:type "string"
                                            :description "[history] Project whose chain is walked (default: the project of directory)"}
                              "data" {:description "[context-put] Structured data to store (any JSON value)"}
                              "ctx_id" {:type "string"
                                        :description "[context-get/context-evict] Context entry ID"}
                              "tags" {:type "array"
                                      :items {:type "string"}
                                      :description "[context-put/context-query] Tags for filtering"}
                              "ttl_ms" {:type "integer"
                                        :description "[context-put] Time-to-live in milliseconds (default: 300000 = 5 min)"}
                              "limit" {:type "integer"
                                       :description "[context-query] Max entries to return (default: 100) / [history] Max summaries walked (default 10, max 100)"}
                              "ctx_refs" {:type "object"
                                          :description "[context-reconstruct] Map of category->ctx-id for ref resolution"}
                              "kg_node_ids" {:type "array"
                                             :items {:type "string"}
                                             :description "[context-reconstruct] KG node IDs for graph traversal seeds"}
                              "scope" {:type "string"
                                       :description "[context-reconstruct] Project scope for KG traversal"}
                              "job_id" {:type "string"
                                       :description "[wrap-status] The wrap job id from `session wrap`"}}
                 :required ["command"]}
   :handler #'handle-session})

(def tools [tool-def])
