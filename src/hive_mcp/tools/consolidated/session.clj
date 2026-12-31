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
            [clojure.data.json :as json]
            [hive-mcp.crystal.history :as history]
            [hive-mcp.crystal.trajectory :as trajectory]
            [hive-mcp.crystal.wrap-scope :as wrap-scope]
            [hive-mcp.presence.hooks :as presence-hooks]))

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

(def ^:private wrap-ledger-cap 200)

(defonce ^:private wrap-ledger
  ;; wrap-id -> status row. Written by the background wrap, read (never
  ;; consumed) by `session wrap-status`. In-memory: it answers for the life of
  ;; this server, and an unknown id says so instead of guessing.
  (atom {}))

(defn new-wrap-id
  "A correlation id for one accepted wrap."
  []
  (str "wrap-" (subs (.replace (str (java.util.UUID/randomUUID)) "-" "") 0 12)))

(m/=> new-wrap-id [:=> [:cat] :string])

(defn- ledger-put!
  "Record `row` under `wrap-id`, merging over any earlier row and evicting the
   oldest rows beyond `wrap-ledger-cap`."
  [wrap-id row]
  (swap! wrap-ledger
         (fn [m]
           (let [m' (update m wrap-id merge row)]
             (if (> (count m') wrap-ledger-cap)
               (into {} (take wrap-ledger-cap)
                     (sort-by (comp :accepted-at-ms val) > m'))
               m')))))

(defn wrap-outcome
  "Project the MCP response `resp` of the crystallization into the terminal
   facts a status reader needs. Pure; never throws on a malformed body."
  [resp]
  (let [body (try (some-> (:text resp) (json/read-str :key-fn keyword))
                  (catch Throwable _ nil))]
    (cond-> {:error? (boolean (:isError resp))}
      (map? body)
      (assoc :summary-id (:summary-id body)
             :skipped (:skipped body)
             :reason (:reason body)
             :project-id (:project-id body)
             :cards-moved (vec (:cards-moved body))
             :message (:message body))
      (:embedding-deferred body)
      (assoc :embedding-deferred (:embedding-deferred body))
      (and (:isError resp) (string? (:text resp)))
      (assoc :message (:text resp)))))

(m/=> wrap-outcome [:=> [:cat [:maybe :map]] :map])

(defn wrap-status*
  "The recorded status of `wrap-id` from `ledger` (a map). Pure and
   non-consuming: reading it changes nothing. Result:
   {:found? false :wrap-id ..} for an unknown id, else the row."
  [ledger wrap-id]
  (if-let [row (get ledger wrap-id)]
    (assoc row :found? true :wrap-id wrap-id)
    {:found? false :wrap-id wrap-id
     :message "no wrap with this id on this server (ids live until the server restarts)"}))

(m/=> wrap-status* [:=> [:cat [:maybe :map] :any] :map])

(defn- wrap-async!
  "Execute wrap crystallization + eviction in background thread.
   Logs completion/failure. Notifies via hivemind shout (already in crystallize path).

   `agent-id` must already be resolved on the request thread (handle-wrap
   does it with crystal/resolve-agent): the future runs after the request
   returns, so the identity is handed over as a value instead of being read
   from a context the background thread may no longer see."
  [wrap-id agent-id directory]
  (let [t0 (System/currentTimeMillis)]
    (ledger-put! wrap-id {:state :running :agent-id agent-id :directory directory
                          :accepted-at-ms t0})
    (future (embed-gate/with-lane :batch (try
        (trigger-gc-sweep!)
        (let [resp (crystal/handle-wrap-crystallize {:directory directory :agent_id agent-id})
              outcome (wrap-outcome resp)]
          (evict-agent-context! agent-id)
          (ledger-put! wrap-id (assoc outcome
                                      :state (if (:error? outcome) :failed :done)
                                      :finished-at-ms (System/currentTimeMillis)))
          (log/info "session-wrap: DONE" wrap-id (- (System/currentTimeMillis) t0) "ms"))
        (catch Throwable t
          (ledger-put! wrap-id {:state :failed :error? true :message (ex-message t)
                                :finished-at-ms (System/currentTimeMillis)})
          (log/error t "session-wrap: background crystallization failed"
                     {:wrap-id wrap-id :agent agent-id :elapsed-ms (- (System/currentTimeMillis) t0)})))))))

(defn handle-wrap
  "Wrap session -- fire-and-forget crystallization.
   Returns immediately after kicking off harvest+crystallize in background.
   Completion notified via hivemind shout (:crystal/wrap-notify).

   The caller is resolved HERE, on the request thread, through
   crystal/resolve-agent (the whoami resolver), and both the response and the
   background crystallization use that one value. Kanban 20261002152638-34671747.

   An agent the caller may not wrap is refused here, before anything changes."
  [{:keys [directory] :as params}]
  (let [directory (or directory (ctx/current-directory))
        agent-id  (crystal/resolve-agent params)
        wrap-id   (new-wrap-id)]
    (if-let [why (crystal/wrap-refusal agent-id)]
      (mcp-error why)
      (do
        (log/info "session-wrap: START (async)" {:wrap-id wrap-id :agent agent-id :directory directory})
        (presence-hooks/remove-for-agent! agent-id)
        (wrap-async! wrap-id agent-id directory)
        (mcp-json {:status "wrap-started"
                   :wrap-id wrap-id
                   :agent-id agent-id
                   :directory directory
                   :message (str "Crystallization running in background. Completion notified via hivemind;"
                                 " a failure shows only in session wrap-status wrap_id=" wrap-id ".")})))))

(m/=> handle-wrap [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-wrap-status
  "Non-consuming status of one wrap, by the `wrap_id` `session wrap` answered.
   Reads the in-memory ledger only: it touches no wrap queue and no memory
   store, so asking changes nothing."
  [{:keys [wrap_id]}]
  (if (or (nil? wrap_id) (not (string? wrap_id)) (.isBlank ^String wrap_id))
    (mcp-error "Missing required field: wrap_id (the id `session wrap` answered)")
    (mcp-json (wrap-status* @wrap-ledger wrap_id))))

(m/=> handle-wrap-status [:=> [:cat [:maybe :map]] tc/McpResponse])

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
   Runs GC sweep before crystallization to free memory (gc-fix-5).
   Completing wraps, so an agent the caller may not wrap is refused before the
   commit."
  [{:keys [agent_id] :as params}]
  (let [effective-agent (crystal/resolve-agent {:agent_id agent_id})]
    (if-let [why (crystal/wrap-refusal effective-agent)]
      (mcp-error why)
      (do
        ;; gc-fix-5: Run bounded atom GC sweep before crystallization
        (let [gc-result (trigger-gc-sweep!)]
          (log/debug "session-complete: GC sweep result" gc-result))
        (let [result (session-handlers/handle-session-complete params)
              eviction (evict-agent-context! effective-agent)]
          (when eviction
            (log/info "session-complete: context eviction" eviction))
          (presence-hooks/remove-for-agent! effective-agent)
          result)))))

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
   :description "Session lifecycle: complete (commit + kanban + wrap + shout), wrap (crystallize only without commit; answers a wrap_id), wrap-status (non-consuming status of one wrap by wrap_id: running/done/failed, summary id, cards moved), whoami (get agent identity context), catchup (restore session context from memory), history (the project's wrap summaries newest-first along their :supersedes chain, with date + one-line digest; limit default 10, max 100). Context store: context-put (store data, get ID), context-get (retrieve by ID), context-query (search by tags), context-evict (remove by ID), context-stats (store metrics), context-reconstruct (compressed reconstruction from refs). Use command='help' to list all."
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
                              "wrap_id" {:type "string"
                                         :description "[wrap-status] The wrap_id `session wrap` answered"}
                              "agent_id" {:type "string"
                                          :description wrap-scope/agent-id-help}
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
                                       :description "[context-reconstruct] Project scope for KG traversal"}}
                 :required ["command"]}
   :handler #'handle-session})

(def tools [tool-def])
