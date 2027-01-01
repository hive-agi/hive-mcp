(ns hive-mcp.server.routes.middleware
  "Composable handler wrappers (middleware) for MCP tool dispatch.

   Each wrapper has a single responsibility (SRP). They compose via ->
   threading in build-middleware-chain.

   Execution order (request flows inward):
   handler → nats-notify → observe → retry → async → [default-async] → guard
   → normalize → compress → piggybacks → context → response → warmup

   DDD: Application Service layer — request processing pipeline."
  (:require [hive-mcp.server.routes.identity :as id]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.spi.session :as crystal]
            [hive-mcp.channel.async-result :as async-buf]
            [hive-mcp.server.routes.async-tasks :as async-tasks]
            [hive-mcp.dsl.response :as compress]
            [hive-mcp.extensions.registry :as ext]
            [hive-dsl.context.identity :as ctx-id]
            [taoensso.timbre :as log]
            [clojure.walk :as walk]
            [clojure.string :as str]
            [hive-mcp.channel.task-signal :as task-signal]
            [hive-mcp.channel.activation :as activation]
            [hive-mcp.channel.lineage :as lineage]
            [hive-mcp.channel.blocks :as blocks]
            [hive-spi.guard.ports :as gp]
            [hive-mcp.agent.grant :as grant]
            [hive-mcp.agent.identity :as agent-identity]
            [hive-mcp.server.routes.async-ack :as async-ack]
            [hive-mcp.tools.async-params :as async-params]
            [hive-mcp.server.warmup :as warmup]
            [malli.core :as m]
            [hive-mcp.server.routes.async-task.lane :as async-lane]
            [hive-mcp.server.routes.metrics-seam :as metrics]
            [hive-ttracking.tracecontext :as tc]
            [jsonrpc4clj.server :as jsonrpc-server]
            [io.modelcontext.clojure-sdk.server])
(:import [java.util.concurrent RejectedExecutionException]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1


;; =============================================================================
;; Hot-Reload Retry
;; =============================================================================

(def ^:const hot-reload-retry-delay-ms 100)
(def ^:const hot-reload-max-retries 3)

(defn- hot-reload-error?
  [^Throwable e]
  (let [msg (str (.getMessage e))]
    (or (re-find #"(?i)var.*not.*found" msg)
        (re-find #"(?i)unbound|undefined" msg)
        (re-find #"(?i)no.*protocol.*method" msg)
        (instance? IllegalStateException e))))

(def Handler
  "A tool handler or a wrapped one: a 1-arity fn of the args map."
  [:=> [:cat :any] :any])

(def ToolName
  "The tool a wrapper serves; nil for a bare handler under test."
  [:maybe :string])

(defn wrap-handler-retry
  "Wrap handler with retry logic for hot-reload resilience."
  [handler]
  (fn [args]
    (loop [attempt 1]
      (let [result (try
                     {:ok (handler args)}
                     (catch Exception e
                       (if (and (hot-reload-error? e)
                                (< attempt hot-reload-max-retries))
                         {:retry e}
                         (throw e))))]
        (if (:retry result)
          (do
            (log/warn "Hot-reload retry" {:attempt attempt
                                          :max hot-reload-max-retries
                                          :error (ex-message (:retry result))})
            (Thread/sleep hot-reload-retry-delay-ms)
            (recur (inc attempt)))
          (:ok result))))))

(m/=> wrap-handler-retry [:=> [:cat Handler] Handler])


;; =============================================================================
;; NATS Notification
;; =============================================================================

(def ^:private mutating-tool-commands
  {"memory"  #{"add" "feedback"}
   "kanban"  #{"move" "create"}
   "session" #{"start" "stop"}
   "agent"   #{"spawn" "kill"}})

(defn- mutating-call? [tool-name args]
  (when-let [commands (get mutating-tool-commands tool-name)]
    (contains? commands (some-> (:command args) name))))

(defn wrap-handler-nats-notify
  "Post-execution hook: publishes NATS notification for mutating operations."
  [handler tool-name]
  (fn [args]
    (let [result (handler args)]
      (when (mutating-call? tool-name args)
        (try
          (when-let [publish! (requiring-resolve 'hive-mcp.nats.bridge/publish-tool-notification!)]
            (publish! {:tool-name  (keyword (str tool-name "-" (name (:command args))))
                       :event-type :tool-executed
                       :timestamp  (System/currentTimeMillis)
                       :data       {:args-summary (select-keys args [:command :name :task-id :id :type])}}))
          (catch Exception e
            (log/debug "[NATS] Tool notification failed for" tool-name (.getMessage e)))))
      result)))

(m/=> wrap-handler-nats-notify [:=> [:cat Handler ToolName] Handler])


;; =============================================================================
;; Context Binding
;; =============================================================================

(def ^:dynamic *identity-get-slave*
  "1-arg port: registry row for a slave id, used to tell a spawned agent's
   caller id from a coordinator's. Rebound by tests."
  grant/registry-get-slave)

(defn- embed-lane-var
  "The memory domain's embedding admission lane var
   (hive-mcp.embeddings.shared-gate/*lane*), resolved at call time: the kernel
   does not require the memory domain. Nil when that namespace is absent."
  []
  (try (requiring-resolve 'hive-mcp.embeddings.shared-gate/*lane*)
       (catch Throwable _ nil)))

(defn in-embed-lane
  "Wrap thunk `f` so it runs with the embedding lane bound to `lane`. Without
   a memory domain, `f` is returned unchanged."
  [lane f]
  (if-let [v (embed-lane-var)]
    (fn [] (with-bindings {v lane} (f)))
    f))

(m/=> in-embed-lane [:=> [:cat :keyword [:=> [:cat] :any]] [:=> [:cat] :any]])

;; -----------------------------------------------------------------------------
;; Activity attribution (REGISTRY-STALE-HIDES-LIVE)
;;
;; get-all-slaves hides a row whose :slave/last-active-at is older than the
;; staleness window. A claude/vterm ling's tool calls arrive as
;; `_caller_id "<slave-id>:<pid>"` and nothing else attributes them to its
;; row, so a ling working for 30 min vanished from `agent status`. Every tool
;; call by a registered, not-dead slave refreshes that stamp, throttled.
;; -----------------------------------------------------------------------------

(def ^:const activity-touch-interval-ms
  "Minimum gap between two last-active-at writes for one slave."
  30000)

(defonce ^:private activity-touched-at (atom {}))

(defn reset-activity-throttle!
  "Forget every throttle stamp. Test seam."
  []
  (reset! activity-touched-at {}))

(m/=> reset-activity-throttle! [:=> [:cat] [:= {} {}]])

(defn- registry-touch-slave!
  [slave-id updates]
  (when-let [f (try (requiring-resolve 'hive-mcp.swarm.datascript.lings/update-slave!)
                    (catch Throwable _ nil))]
    (f slave-id updates)))

(def ^:dynamic *touch-slave!*
  "2-arg port: write `updates` onto the registry row `slave-id`. Rebound by tests."
  registry-touch-slave!)

(defn- claim-touch!
  "True when `slave-id` was not touched within the interval; records `now`."
  [slave-id now]
  (let [[old _] (swap-vals! activity-touched-at
                            (fn [m] (if (< (- now (get m slave-id 0)) activity-touch-interval-ms)
                                      m
                                      (assoc m slave-id now))))]
    (>= (- now (get old slave-id 0)) activity-touch-interval-ms)))

(defn touch-caller-activity!
  "Refresh :slave/last-active-at for the registry row `caller-id` belongs to
   (itself, or `<slave-id>` of `<slave-id>:<instance>`). Rows that are absent
   or explicitly dead are left alone. What an instance writes is recorded under
   its own id, so it is journaled below its slave: the wrap that takes the
   slave's work then finds the instance's too. Never throws."
  [get-slave caller-id]
  (try
    (when-let [caller (some-> caller-id str not-empty)]
      (when-let [[id slave] (some (fn [id] (when-let [s (get-slave id)] [id s]))
                                  (grant/slave-ids caller))]
        (let [sid (or (:slave/id slave) id)
              now (System/currentTimeMillis)]
          (when (not= caller sid)
            (lineage/remember-spawn! caller sid))
          (when (and (not (false? (:slave/alive? slave))) (claim-touch! sid now))
            (*touch-slave!* sid {:slave/last-active-at now})))))
    (catch Throwable e
      (log/debug "activity touch failed (non-fatal):" (ex-message e))
      nil)))

(m/=> touch-caller-activity! [:=> [:cat [:=> [:cat :string] :any] [:maybe :string]] :any])

;; =============================================================================
;; Trace context (STD-04 O1: W3C traceparent in MCP params._meta, SEP-414)
;; =============================================================================

;; Carrier rules (STD-04 O1). FAIL OPEN: no trace step may fail, delay or
;; drop a tool call.
;; - The ONLY inbound carrier is tools/call params._meta.traceparent and
;;   params._meta.tracestate (unprefixed, MCP SEP-414). The trace never travels
;;   in the tool arguments: the shim binds it in `*carrier*` around the SDK
;;   method, so a handler receives exactly the arguments the client sent, and
;;   a reload of this namespace cannot hand a tool keys it does not know.
;; - A call made while a trace is bound (a nested or multi call) continues
;;   that trace as a child: same trace-id and flags, new span id.
;; - Otherwise a valid carrier is adopted; a missing or malformed one gives a
;;   new root. An invalid tracestate is dropped.
;; - Arguments named `_traceparent` / `_tracestate` sent by a client are NOT a
;;   carrier: they are ignored for the trace and stripped before any handler
;;   sees them (`trace-arg-keys`).
;; - Any failure in a trace step means "no trace"; the call proceeds.

(def trace-arg-keys
  "Argument keys a client may send that look like a trace carrier.
   `wrap-handler-context` strips them and never reads them: the trace comes
   only from params._meta (see `*carrier*`), so a client cannot set the trace
   through an argument, nor reach a tool with one of these keys.

   NOTE for addon authors: the argument names `_traceparent` and
   `_tracestate` are RESERVED. Do not declare them in a tool's inputSchema;
   they are stripped before your handler runs."
  [:_traceparent :_tracestate])

(def ^:dynamic *carrier*
  "Inbound W3C carrier of the tools/call in flight on this thread,
   {:traceparent s} plus :tracestate when present, or nil. Bound by the
   `carry-trace-meta` shim around the SDK tools/call method (and conveyed by
   request-offload's bound-fn); read once by `request-trace`."
  nil)

(defn trace-meta->args
  "Pure and total. The carrier in tools/call PARAMS' _meta (unprefixed keys,
   MCP SEP-414): {:traceparent s} plus :tracestate when it is a string. nil
   when PARAMS is not a map, has no _meta map, or no string traceparent.
   jsonrpc4clj reads `_meta` as :meta, so both spellings are looked up. The
   arguments are never read nor changed (the name is historical).
   The 2-arity [params arguments] returns ARGUMENTS untouched: it is what a
   shim installed by an earlier build of this namespace calls after a live
   reload, and it must then inject nothing (`install-trace-meta!` wraps the
   current shim around it)."
  ([params]
   (when (map? params)
     (let [meta-map (or (:_meta params) (:meta params) (get params "_meta"))]
       (when (map? meta-map)
         (let [tp (or (get meta-map :traceparent) (get meta-map "traceparent"))
               ts (or (get meta-map :tracestate) (get meta-map "tracestate"))]
           (when (string? tp)
             (cond-> {:traceparent tp}
               (string? ts) (assoc :tracestate ts))))))))
  ([_params arguments] arguments))

(m/=> trace-meta->args [:function
                        [:=> [:cat :any]
                         [:maybe [:map [:traceparent :string]
                                  [:tracestate {:optional true} :string]]]]
                        [:=> [:cat :any :any] :any]])

(defonce ^:private trace-random
  (delay (tc/secure-random-fn)))

(defn request-trace
  "Trace context of a tools/call, in order:
   1. a child of BOUND (the :trace already in the request context, i.e. a
      nested or multi call): same trace-id and flags, new span id;
   2. the parsed CARRIER ({:traceparent :tracestate} from params._meta) when
      its traceparent is valid (an invalid tracestate is dropped);
   3. a new root.
   Total: any failure gives nil (\"no trace\") and the call proceeds. The
   0-arity reads the bound trace, `*carrier*` and one shared SecureRandom."
  ([]
   (try (request-trace (:trace (ctx/request-ctx)) *carrier* @trace-random)
        (catch Throwable _ nil)))
  ([bound carrier random-fn]
   (try
     (or (when bound (tc/child bound (tc/new-span-id random-fn)))
         (when (map? carrier) (tc/parse (:traceparent carrier) (:tracestate carrier)))
         (tc/new-root random-fn))
     (catch Throwable _ nil))))

(m/=> request-trace [:function
                     [:=> [:cat] [:maybe map?]]
                     [:=> [:cat [:maybe map?] [:maybe map?] ifn?] [:maybe map?]]])

(defn- carrier-shim?
  "True when F is a `carry-trace-meta` shim of this build (::carrier-shim). A
   568d12d6 shim (marked only ::trace-meta) is not: the current shim is
   wrapped around it once, and it passes params through unchanged."
  [f]
  (boolean (::carrier-shim (meta f))))

(defn- shim-inner
  "The fn the carrier shim F wraps (its ::sdk-orig). F itself when F is not a
   shim, or is a shim that did not record its inner fn (65f280f8)."
  [f]
  (if (carrier-shim? f) (or (::sdk-orig (meta f)) f) f))

(defn- call-with-carrier
  "Run (ORIG method context params) with `*carrier*` bound to PARAMS' _meta
   carrier. PARAMS go on untouched, whatever their shape; a carrier that
   cannot be read binds nothing."
  [orig method context params]
  (if-let [carrier (try (trace-meta->args params) (catch Throwable _ nil))]
    (binding [*carrier* carrier]
      (orig method context params))
    (orig method context params)))

(defn carry-trace-meta
  "Wrap the tools/call request-method fn ORIG so it runs with params._meta's
   traceparent and tracestate bound in `*carrier*`. PARAMS, arguments
   included, pass on unchanged.

   Never stacks: when ORIG is already a carrier shim, the fn it wraps (its
   ::sdk-orig) is wrapped again instead, so the result is ONE shim built from
   THIS namespace's vars. That matters after clj-reload (hot core-reload),
   which removes the namespace: a shim built before it closes over orphaned
   `call-with-carrier` / `*carrier*` vars, and re-wrapping is how
   `install-trace-meta!` replaces it. ORIG's metadata is kept, so a
   request-offload wrapper inside still reads as offloaded."
  [orig]
  (let [inner (shim-inner orig)]
    (with-meta
      (fn [method context params]
        (#'call-with-carrier inner method context params))
      (assoc (meta inner) ::trace-meta true ::carrier-shim true ::sdk-orig inner))))

(m/=> carry-trace-meta [:=> [:cat ifn?] ifn?])

(defn- rewrap-trace-meta
  "The tools/call method INSTALLED with exactly one carrier shim built
   from this namespace's current vars, in the same position as before:
   - shim(x), x the SDK method or request-offload's wrapper of it: shim(x);
   - offload(shim(sdk)) (boot order, offload attached after this ns loaded):
     offload(shim(sdk)), with a fresh offload wrapper;
   - anything else (the bare SDK method, offload(sdk), a 568d12d6 shim):
     shim(INSTALLED).
   Repeated calls never stack shims. request-offload is resolved at call
   time (it is not a load-time dependency of this namespace); when it cannot
   be resolved the shim goes outside the installed fn instead."
  [installed]
  (let [off-inner (:hive-mcp.server.request-offload/orig (meta installed))
        wrap-off  (when (and (not (carrier-shim? installed)) (carrier-shim? off-inner))
                    (try (requiring-resolve 'hive-mcp.server.request-offload/wrap-method)
                         (catch Throwable _ nil)))]
    (if wrap-off
      (wrap-off (carry-trace-meta off-inner))
      (carry-trace-meta installed))))

(defn install-trace-meta!
  "Install `carry-trace-meta` around the SDK's tools/call method. Every call
   REPLACES the installed shim with one built from the current vars
   (`rewrap-trace-meta`), so after a clj-reload of this namespace the shim
   binds the live `*carrier*` again; it never stacks a second shim. Safe at
   any moment, tool-table refresh or not: the shim only binds `*carrier*`
   and never touches the arguments. Returns true when the method is wrapped
   afterwards, nil when there is no such method or the install failed
   (logged; tools/call then runs as installed before)."
  []
  (try
    (when-let [installed (get (methods jsonrpc-server/receive-request) "tools/call")]
      (.addMethod ^clojure.lang.MultiFn jsonrpc-server/receive-request "tools/call"
                  (rewrap-trace-meta installed))
      true)
    (catch Throwable e
      (log/warn "trace-meta install failed (tools/call runs untraced):" (ex-message e))
      nil)))

(m/=> install-trace-meta! [:=> [:cat] [:maybe [:= true]]])

(install-trace-meta!)

(defn wrap-handler-context
  "Bind request context: keywordize args, verify identity, resolve ids, bind
   ctx vars.

   `:caller-id` is the transport's `:_caller_id`: the MCP session making the
   call, shared by its subagents, distinct per session even when every
   session's agent-id is nil.

   Session start is recorded under `ctx/session-agent-id` of the agent id and
   caller id, the same key a wrap resolves through `crystal/resolve-agent`.

   Identity: the spawn credential the transport carries as
   `:_caller_credential` is verified here (hive-mcp.agent.identity) and
   STRIPPED from the args before anything else sees them, so no handler,
   log line, transcript or piggyback ever holds it. The result is bound as
   `:identity` in the request context. Under :enforce a request that claims a
   registered spawned agent's id without a valid credential is refused here;
   under :observe (the default) it is logged and counted and proceeds.

   Activity: an admitted call by a registered slave refreshes that row's
   :slave/last-active-at (`touch-caller-activity!`, throttled), so a live
   claude/vterm ling is not hidden from get-all-slaves as stale.

   Every tool call runs in the :interactive embedding lane
   (embeddings.shared-gate/*lane*, via `in-embed-lane`), so a caller waiting
   on an embedding is admitted ahead of queued background (:batch) work such
   as an ingest. Work the call hands to the background rebinds :batch
   (wrap-handler-async, shared-gate/batch-fn).

   The layer's own work (everything before the inner handler) is recorded as
   [:mcp/mw :context]."
  [handler]
  (fn [args]
    (let [t0 (System/nanoTime)
          raw-args (walk/keywordize-keys args)
          {args :args who :identity decision :decision}
          (agent-identity/verify-request! raw-args "mcp" *identity-get-slave*)]
      (if-not (:allow? decision true)
        (do (metrics/record! [:mcp/mw :context] (- (System/nanoTime) t0) :ok)
            [{:type "text" :isError true
              :text (agent-identity/refusal-text decision (:caller-id who))}])
        (binding [ctx/*request-cache* (atom {})]
          (let [trace (request-trace)
                args (if (map? args) (apply dissoc args trace-arg-keys) args)
                agent-id (id/extract-agent-id args nil)
                project-id (id/extract-project-id args)
                directory (id/extract-directory args)]
            (crystal/record-session-start!
             (ctx/session-agent-id agent-id (:_caller_id args)))
            (touch-caller-activity! *identity-get-slave* (:_caller_id args))
            (metrics/record! [:mcp/mw :context] (- (System/nanoTime) t0) :ok)
            (ctx/with-request-context {:agent-id agent-id
                                       :caller-id (:_caller_id args)
                                       :identity who
                                       :project-id project-id
                                       :directory directory
                                       :trace trace}
              ((in-embed-lane :interactive #(handler args))))))))))

(m/=> wrap-handler-context [:=> [:cat Handler] Handler])


;; =============================================================================
;; Content Transform Wrappers
;; =============================================================================

(defn wrap-handler-normalize
  "Normalize handler result to content array."
  [handler]
  (fn [args]
    (id/normalize-content (handler args))))

(m/=> wrap-handler-normalize [:=> [:cat Handler] Handler])

(defn wrap-handler-compress
  "Apply response compression when `compact` param is present. The
   compression itself is recorded as [:mcp/mw :compress]."
  [handler]
  (fn [args]
    (let [mode (compress/resolve-compress-mode args)
          content (handler args)]
      (if mode
        (metrics/timed [:mcp/mw :compress] (compress/compress-content content mode))
        content))))

(m/=> wrap-handler-compress [:=> [:cat Handler] Handler])

(defn wrap-handler-response
  "Wrap handler result in {:content ...} response map."
  [handler]
  (fn [args]
    {:content (handler args)}))

(m/=> wrap-handler-response [:=> [:cat Handler] Handler])


;; =============================================================================
;; Async Execution
;; =============================================================================

(defn wrap-handler-default-async-for-commands
  "Inject :async true for commands in `commands` set when not explicitly set.
   An explicit :async is normalized to a boolean (`async-params/async-flag`),
   so a string \"false\" opts out instead of reading as truthy."
  [handler commands]
  (fn [{:keys [command] :as args}]
    (let [cmd-kw (when command (keyword command))
          flag   (async-params/async-flag (:async args))]
      (handler (cond
                 (some? flag)                   (assoc args :async flag)
                 (contains? commands cmd-kw)    (assoc args :async true)
                 :else                          args)))))

(m/=> wrap-handler-default-async-for-commands [:=> [:cat Handler [:maybe [:or [:set :any] [:sequential :any]]]] Handler])

(defn- report-async-outcome!
  "Boundary: journal one verdict for an acknowledged async task."
  [caller-id task-id tool-name outcome]
  (async-buf/enqueue-result! caller-id (merge {:task-id task-id :tool tool-name} outcome)))

(m/=> report-async-outcome! [:=> [:cat :any :string [:maybe :string] :map] :any])

(defn- throwable->error-text
  "Pure: `ClassName: message` for a failure that is not an Exception."
  [^Throwable t]
  (str (.getName (class t)) ": " (.getMessage t)))

(m/=> throwable->error-text [:=> [:cat :any] :string])

(defn- run-async-work!
  "The body of an acknowledged async task: run the handler on the args stripped
   of this wrapper's own params and report whichever verdict it reaches.

   Catches Throwable, not Exception, and rethrows what is not an Exception:
   the caller already holds `{:queued true}`, so the buffered result is the
   ONLY report this call will ever make (an AssertionError from a malli check,
   a StackOverflowError, an OutOfMemoryError must not leave it waiting). The
   pool still sees the error; nothing here pretends to recover from an OOM."
  [handler args task-id caller-id tool-name]
  (let [report! (partial report-async-outcome! caller-id task-id tool-name)]
    (try
      (report! {:status :completed
                :result (handler (dissoc args :async :async-timeout-ms))})
      (catch InterruptedException _
        ;; Cancelled on purpose. Say so rather than reporting it as a failure.
        (log/info "async-result: task cancelled" {:task-id task-id})
        (report! {:status :cancelled}))
      (catch Exception e
        (log/error e "async-result: background execution failed for task" task-id)
        (report! {:status :error :error (.getMessage e)}))
      (catch Throwable t
        ;; Not an Exception, so nothing below would have reported it.
        (log/error t "async-result: background execution died for task" task-id)
        (report! {:status :error :error (throwable->error-text t)})
        (throw t)))))

(defn- async-rejection-response
  "Pure: the error answer for a call the saturated pool refused."
  [task-id tool-name]
  [{:type "text"
    :isError true
    :text (pr-str {:queued false :rejected true :task-id task-id
                   :tool tool-name
                   :error "async pool saturated: nothing was started, retry shortly"})}])

(m/=> async-rejection-response [:=> [:cat :string [:maybe :string]] [:vector :map]])

(defn- submit-async-task!
  "Boundary: hand the work to the async pool. Returns the ack content, or the
   rejection response after closing the journalled submission with the same
   verdict (a record written a line earlier must not later resurface as an
   `:interrupted` result for work that never started)."
  [handler args tool-name]
  (let [task-id    (str "atask-" (random-uuid))
        caller-id  (or (:_caller_id args) "coordinator")
        timeout-ms (:async-timeout-ms args)
        ;; Execution lane (async-task.lane): a short forge verb must not
        ;; queue behind hours-long work on the default pool.
        lane       (async-lane/classify tool-name (:command args))
        durable?   (async-buf/record-submission! caller-id task-id tool-name)
        ;; Read before the submit, which adds this call to the same counts.
        behind     (async-tasks/waits-behind lane)]
    (try
      (async-tasks/submit!
       {:task-id    task-id
        :tool       tool-name
        :caller-id  caller-id
        :timeout-ms timeout-ms
        :lane       lane
        ;; Background work: back to the :batch embedding lane.
        :f          (in-embed-lane :batch
                                   #(run-async-work! handler args task-id caller-id tool-name))})
      [{:type "text"
        :text (pr-str (async-ack/ack task-id tool-name timeout-ms durable? behind))}]
      (catch RejectedExecutionException _
        (log/warn "async call refused: pool saturated"
                  {:tool tool-name :task-id task-id :caller-id caller-id})
        (report-async-outcome! caller-id task-id tool-name
                               {:status :rejected :error "async pool saturated"})
        (async-rejection-response task-id tool-name)))))

(defn wrap-handler-async
  "Intercept async:true calls: return an ack, run the work on the async pool.

   The work goes to `async-tasks/submit!`, NOT to a bare `future`, so the
   handle is retained. A bare future's handle was discarded, which left a
   long-running call impossible to list, bound or stop by any API: the only
   remedy was killing the JVM, and on a shared coordinator that ends every
   other agent's work too.

   `:async-timeout-ms` bounds one call. It is consumed here alongside
   `:async` and never reaches the handler, for the same reason `:async` does
   not: it addresses THIS wrapper, not the tool.

   The failure arm catches Throwable, not Exception (see `run-async-work!`).

   THE SUBMISSION IS JOURNALLED BEFORE THE ACK GOES OUT, so the promise is
   backed by something that outlives the process making it. The result is
   journalled too, but that is not sufficient on its own: the case this tool
   is named for is a task accepted, acknowledged, and then killed BEFORE any
   result exists. Only the submission record turns that into an
   `:interrupted` result the caller is eventually handed, instead of silence
   against an ack it already holds.

   The ack shape is `async-ack/ack`: it names where the result arrives
   (`:result-via`) and says `:durable false` when the journal cannot be
   written.

   A SATURATED POOL IS ANSWERED, NOT ABSORBED. The pool refuses rather than
   handing the work back to the submitting thread, and the submitting thread
   here is the one serving the request. The refusal becomes an error the
   caller can act on (`submit-async-task!`).

   NOTE for addon authors: a top-level `:async` is consumed here and is gone
   before any handler runs, so a tool must not name a parameter `async` and
   expect to receive it. Spell such a flag `background` (see
   `hive-ingestor.addon.registry/dispatcher-shadowed-params`)."
  [handler tool-name]
  (fn [args]
    (if (true? (async-params/async-flag (:async args)))
      (submit-async-task! handler args tool-name)
      (handler args))))

(m/=> wrap-handler-async [:=> [:cat Handler ToolName] Handler])

(defn- guard-refusal
  "Render `decision` as the content array for a refused call."
  [tool-name decision]
  [{:type "text"
    :isError true
    :text (str "REFUSED by the hive guard — " tool-name "\n\n"
               (:guard/reason decision)
               (when-let [cites (seq (:guard/citations decision))]
                 (str "\n\nStated by: " (str/join ", " cites)))
               (when-let [rid (:guard/rule-id decision)]
                 (str "\nRule: " rid)))}])

(defn guard-raw-context
  "The raw context the `:guard/decide` seam is handed for one MCP call.

   Identity is offered from three sources so the guard can attribute the call
   to the strongest one it trusts:
     :verified-caller-id - the caller id whose spawn credential the host
                           verified (hive-mcp.context.request), else absent.
     :caller-id          - the transport-stamped `_caller_id`, as asserted.
     :agent-id           - the model-supplied argument, never verified.
   The two caller keys are ADDITIVE and present only when known: a guard that
   reads only :agent-id and :input sees exactly the map it saw before."
  [tool-name args]
  (let [verified (some-> (ctx/current-verified-caller-id) str not-empty)
        caller   (some-> (:_caller_id args) str not-empty)]
    (cond-> {:tool tool-name
             :input args
             :agent-id (id/extract-agent-id args nil)
             :cwd (id/extract-directory args)}
      caller   (assoc :caller-id caller)
      verified (assoc :verified-caller-id verified))))

(m/=> guard-raw-context [:=> [:cat ToolName [:maybe :map]]
                         [:map [:tool ToolName] [:input :any] [:agent-id :any] [:cwd :any]
                          [:caller-id {:optional true} :string]
                          [:verified-caller-id {:optional true} :string]]])

(defonce ^:private guard-floor*
  (atom {:seen? false :refused 0 :let-through 0}))

(def GuardFloor
  "What the floor remembers for the life of the process: whether a guard was
   ever registered, and how many calls it then refused, or let through as part
   of the way back, while none was."
  [:map [:seen? :boolean] [:refused nat-int?] [:let-through nat-int?]])

(defn guard-floor
  "The floor's memory (`GuardFloor`)."
  []
  @guard-floor*)

(m/=> guard-floor [:=> [:cat] GuardFloor])

(defn reset-guard-floor!
  "Forget that a guard was ever registered. For tests that register one and
   take it away."
  []
  (reset! guard-floor* {:seen? false :refused 0 :let-through 0})
  nil)

(m/=> reset-guard-floor! [:=> [:cat] :nil])

(def guard-recovery-commands
  "The `hot` commands that answer while a guard this process once had is
   missing: they read the mounted addons or load one of them again, which is
   how the guard comes back. `inject` is not one: it mounts code nobody judged."
  #{"help" "list" "status" "strategies" "lifecycle" "reload" "reload-all"})

(defn missing-guard-decision
  "Pure: the floor's answer to a call no guard can judge. nil, the call
   proceeds, when no guard was `seen?` in this process: a server that mounts
   none is not guarded. Otherwise a guard is gone that was there, and only the
   way back to it (`guard-recovery-commands`) proceeds."
  [seen? tool-name args]
  (when seen?
    (if (and (= "hot" tool-name)
             (contains? guard-recovery-commands (str/trim (str (:command args)))))
      {:guard/verdict :allow :guard/gap :no-guard}
      {:guard/verdict :deny
       :guard/gap     :no-guard
       :guard/rule-id :guard/missing
       :guard/reason  (str "This server had a guard and has none now, so nobody can judge this call. "
                           "The call itself may be fine. `hot reload` of the guard addon brings the "
                           "guard back, and `hot status` and `hot list` still answer; otherwise tell "
                           "the operator.")})))

(m/=> missing-guard-decision [:=> [:cat :boolean ToolName [:maybe :map]] [:maybe :map]])

(defn- unguarded!
  "Boundary: `missing-guard-decision` for this call, counted in `guard-floor`
   and logged when a guard should have been there."
  [tool-name args]
  (when-let [d (missing-guard-decision (:seen? @guard-floor*) tool-name args)]
    (let [refused? (= :deny (:guard/verdict d))]
      (swap! guard-floor* update (if refused? :refused :let-through) inc)
      (log/error "guard: the guard this server had is not registered; the call was NOT judged"
                 {:tool tool-name :refused? refused?}))
    d))

(defn- judge!
  "Boundary: ask `decide` about this call. nil when it threw: a broken guard
   must not brick every tool on the server."
  [decide tool-name args]
  (when-not (:seen? @guard-floor*)
    (swap! guard-floor* assoc :seen? true))
  (metrics/timed [:mcp/mw :guard]
    (try
      (decide :mcp (guard-raw-context tool-name args))
      (catch Exception e
        (log/error e "guard: seam threw; call NOT judged"
                   {:tool tool-name})
        nil))))

(defn wrap-handler-guard
  "Gate the call through the `:guard/decide` seam before the handler runs.

   The vendor-independent FLOOR: every client speaks MCP, so a rule enforced
   here holds under clients that have no hook system of their own.

   Soft seam — core does not depend on the guard addon. A server that never
   had a `:guard/decide` extension lets the call proceed untouched. One that
   had it and has it no longer refuses (`missing-guard-decision`).

   The seam is handed `guard-raw-context`: tool, input, cwd and every known
   identity source (verified caller id, transport caller id, agent-id arg).

     :deny — short-circuits; the refusal is returned and the tool never runs.
     :ask  — refused the same way. The guard addon resolves an ask for this
             floor itself (the operator's yes becomes an :allow), so an :ask
             reaching here was granted by nobody.
     :warn — the tool runs and the advisory is appended to its content.
     else  — proceeds.

   A seam that THROWS is logged and the call proceeds: a broken guard must not
   brick every tool on the server. The decision is recorded as [:mcp/mw :guard]."
  [handler tool-name]
  (fn [args]
    (let [decision (if-let [decide (ext/get-extension gp/decide-ext-key)]
                     (judge! decide tool-name args)
                     (unguarded! tool-name args))]
      (case (:guard/verdict decision)
        :deny (do (log/warn "guard: refused a tool call"
                            {:tool tool-name :rule (:guard/rule-id decision)})
                  (guard-refusal tool-name decision))
        :ask  (do (log/warn "guard: refused a tool call nobody granted"
                            {:tool tool-name :rule (:guard/rule-id decision)})
                  (guard-refusal tool-name
                                 (update decision :guard/reason str
                                         "\n\nThis call needs the operator's permission and nothing granted it.")))
        :warn (conj (vec (id/normalize-content (handler args)))
                    {:type "text"
                     :text (str "GUARD WARNING — " (:guard/reason decision)
                                (when-let [rid (:guard/rule-id decision)]
                                  (str " [" rid "]")))})
        (handler args)))))

(m/=> wrap-handler-guard [:=> [:cat Handler ToolName] Handler])


;; =============================================================================
;; Piggyback Draining
;; =============================================================================

(defonce ^:private child-pids-cache
  ;; {:tree <identity of the cached project tree> :by-pid {pid #{...}}}
  (atom {:tree nil :by-pid {}}))

(defn memoized-child-pids
  "Descendant project-id set for `project-id`, memoized in `cache` keyed
   on the IDENTITY of `tree` (the cached project tree). A different tree
   object (e.g. after `tree/invalidate-tree-cache!` and a rebuild) drops
   every memoized entry, so invalidation is free. A nil `tree` is never
   memoized: `compute` runs every time. `compute` is (fn [pid] -> seq)."
  [cache tree project-id compute]
  (if (nil? tree)
    (some-> (seq (compute project-id)) set)
    (let [{t :tree by-pid :by-pid} @cache]
      (if (and (identical? t tree) (contains? by-pid project-id))
        (get by-pid project-id)
        (let [pids (some-> (seq (compute project-id)) set)]
          (swap! cache (fn [{t' :tree :as c}]
                         (if (identical? t' tree)
                           (assoc-in c [:by-pid project-id] pids)
                           {:tree tree :by-pid {project-id pids}})))
          pids)))))

(m/=> memoized-child-pids
      [:=> [:cat :any :any [:maybe :string] ifn?]
       [:maybe [:set :string]]])

(defn- resolve-child-project-ids
  "Resolve descendant project-ids using the project hierarchy tree
   (.hive-project.edn), NOT the Datascript slave registry. Tree-based
   resolution survives ling cleanup — shouts from terminated child-project
   lings remain visible to the parent coordinator.

   Runs on every request, so the result is memoized on the identity of the
   cached project tree (see `memoized-child-pids`)."
  [project-id]
  (when project-id
    (try
      (when-let [desc-fn (requiring-resolve 'hive-mcp.project.scope/descendant-scopes)]
        (let [tree-fn (requiring-resolve 'hive-mcp.project.tree/get-cached-tree)
              child-pids (memoized-child-pids child-pids-cache (tree-fn)
                                              project-id desc-fn)]
          (when (seq child-pids)
            (log/debug "Piggyback: including" (count child-pids)
                       "descendant project-ids for" project-id)
            child-pids)))
      (catch Exception e
        (log/debug "Piggyback: descendant project-id resolution failed (non-fatal):" (.getMessage e))
        nil))))

(defn- get-piggyback-messages
  ([agent-id project-id] (get-piggyback-messages agent-id project-id nil))
  ([agent-id project-id session-id]
   (require 'hive-mcp.channel.piggyback)
   (let [child-pids (metrics/timed [:mcp/mw :piggyback :descendants]
                      (resolve-child-project-ids project-id))]
     ((resolve 'hive-mcp.channel.piggyback/get-messages)
      agent-id
      :project-id project-id
      :additional-project-ids child-pids
      :session-id session-id))))

(defn- drain-memory-piggyback
  ([caller-id] (drain-memory-piggyback caller-id nil))
  ([caller-id ctx]
   (require 'hive-mcp.channel.memory-piggyback)
   ((resolve 'hive-mcp.channel.memory-piggyback/drain!) caller-id ctx)))

(defonce ^{:private true :doc "Provider blocks already drained but not yet fitted to a response, per caller."}
  pending-catchup (atom {}))

(defn- catchup-wire-size
  "Pure: chars the delimited wire representation of one provider block costs."
  [tag body]
  (let [text (if (string? body) body (pr-str body))
        tag-name (str/upper-case (name tag))]
    (count (str "\n\n---" tag-name "---\n" text "\n---/" tag-name "---"))))

(m/=> catchup-wire-size [:=> [:cat :any :any] :int])

(defn- fit-catchup-blocks
  "Pure: split provider blocks `pairs` into `[deliver defer]` at `budget` chars
   of wire cost. Blocks go in order; the first one that does not fit, and all
   after it, are deferred (`defer` is nil when everything fits)."
  [pairs budget]
  (loop [pairs (seq pairs) out {} used 0]
    (if-let [[tag body] (first pairs)]
      (let [size (catchup-wire-size tag body)]
        (if (<= (+ used size) budget)
          (recur (next pairs) (assoc out tag body) (+ used size))
          [out (into {} pairs)]))
      [out nil])))

(m/=> fit-catchup-blocks [:=> [:cat [:maybe [:sequential :any]] :int] [:tuple :map [:maybe :map]]])

(defn- call-catchup-provider
  "Boundary: call the `:cu/piggyback-drain` provider. A ctx-aware provider gets
   `request-ctx`; one that still takes the caller alone is called that way."
  [caller-id request-ctx]
  (when-let [drain-fn (ext/get-extension :cu/piggyback-drain)]
    (try (drain-fn caller-id request-ctx)
         (catch clojure.lang.ArityException _
           (drain-fn caller-id)))))

(defn- retain-deferred-catchup!
  "Boundary: keep `defer` blocks buffered for `caller-id`, or clear the buffer.
   A private run with no caller id is never retained: its key is the shared
   \"coordinator\", where another caller would drain its blocks. See
   `private-shared-buffer?`."
  [caller-id defer private-shared?]
  (when-not private-shared?
    (swap! pending-catchup (fn [m]
                             (if (seq defer) (assoc m caller-id defer)
                                 (dissoc m caller-id))))))

(defn- private-shared-buffer?
  "True when this response belongs to a private run with no caller id of its
   own, so any buffer it leaves would sit under the shared \"coordinator\" key
   where the next caller adopts or drains it. Mirrors catchup's N4 guard in
   enqueue-piggyback! (catchup.clj): the caller id collapses to \"coordinator\"
   when the transport sent none, and `:catchup/private-view?` names the
   private run. Never throws: a provider that fails counts as shared, which
   keeps today's behaviour rather than guessing."
  [caller-id request-ctx]
  (and (= "coordinator" caller-id)
       (let [pv-fn (ext/get-extension :catchup/private-view?)]
         (boolean (when pv-fn
                    (try (pv-fn caller-id (:project-id request-ctx))
                         (catch Exception _ false)))))))

(defn- drain-catchup-piggyback
  "Drain the `:cu/piggyback-drain` enrichment channel for this response.

   The provider is an addon, so its arity is not something the host may assume.
   A ctx-aware provider gets `request-ctx` and returns only a budgeted, cue-
   ordered slice, leaving the rest buffered for a later call; a provider that
   still takes the caller alone is called that way and drains one-shot, as
   before. Neither shape is allowed to fail the response.

   Provider-selected blocks are retained locally until their complete delimited
   wire representation fits; a provider that advances on an oversized first
   candidate cannot cause either budget overflow or lost work."
  [caller-id request-ctx]
  (let [budget (:char-budget request-ctx Long/MAX_VALUE)]
    (when (pos? budget)
      (try
        (let [prior (get @pending-catchup caller-id)
              all (or (seq prior)
                      (seq (call-catchup-provider caller-id request-ctx)))
              [deliver defer] (fit-catchup-blocks all budget)]
          (retain-deferred-catchup! caller-id defer
                                    (private-shared-buffer? caller-id request-ctx))
          (when (seq deliver) deliver))
        (catch Exception e
          (log/debug "catchup-piggyback drain failed:" (.getMessage e))
          nil)))))

(def response-piggyback-char-budget
  "Total response allowance for async results, memory, blocks and catchup.
   Hivemind uses its cursor/audience/digest rather than this budget."
  32000)

(defn spend-piggyback-budget
  "Pure accounting for one channel. Returns the permitted allowance and the
   remaining response chars after the actual rendered cost. Channel order is
   the caller's order; unused allowance rolls forward to the next channel."
  [remaining channel-cap rendered-chars]
  (let [allowance (max 0 (min remaining channel-cap))]
    {:allowance allowance
     :remaining (max 0 (- remaining (max 0 rendered-chars)))}))

(m/=> spend-piggyback-budget [:=> [:cat :int :int :int]
                              [:map [:allowance [:int {:min 0}]] [:remaining [:int {:min 0}]]]])

(defn- piggyback-content-chars
  "Total text chars in MCP content, for measuring a channel's actual wire cost."
  [content]
  (reduce + 0 (map (comp count :text) (filter #(= "text" (:type %)) (id/normalize-content content)))))

(m/=> piggyback-content-chars [:=> [:cat :any] [:int {:min 0}]])

;; =============================================================================
;; Grant Gate
;; =============================================================================

(def ^:dynamic *grant-get-slave*
  "1-arg port: registry row for a slave id, the lineage the grant gate walks.
   Resolved late (the swarm registry is wired after the routes load); a
   missing registry reads as no row, so nothing is gated. Rebound by tests."
  grant/registry-get-slave)

(def ^:dynamic *grant-domain*
  "0-arg port: the grant domain (hive-mcp.agent.grant/domain). Rebound by tests."
  grant/domain)

(defn wrap-handler-grant
  "Refuse a call the caller's effective grant does not permit.

   The caller is the verified caller id, else the transport's `:_caller_id`;
   its effective grant is the nearest one recorded along its spawners
   (`hive-mcp.agent.grant/authority`), never along a `parent` a spawn named. A
   coordinator, or a chain that ends at one with no grant, is unrestricted and
   the call proceeds untouched. A ling whose chain cannot be read is refused.
   The refusal names the missing capability and the `hivemind ask` path. The
   caller id is self-asserted until spawn credentials are verified, so this
   stops mistakes, not a hostile child. The check is recorded as
   [:mcp/mw :grant]."
  [handler tool-name]
  (fn [args]
    (let [t0 (System/nanoTime)
          caller (some-> (or (ctx/current-verified-caller-id) (:_caller_id args)) str not-empty)
          no (when caller
               (grant/call-refusal (*grant-domain*) *grant-get-slave* caller tool-name (:command args)
                                   (some? (:claims (ctx/current-identity)))))
          _ (metrics/record! [:mcp/mw :grant] (- (System/nanoTime) t0) :ok)]
      (if no
        (do (log/warn "grant: refused a tool call" {:tool tool-name :command (:command args) :caller caller})
            [{:type "text" :isError true :text no}])
        (handler args)))))

(m/=> wrap-handler-grant [:=> [:cat Handler ToolName] Handler])

(defn wrap-handler-piggybacks
  "Unified piggyback wrapper: drains all 4 channels in a single pass.
   Task cues harvested from the request args steer the MEMORY drain that rides
   this response; they are empty unless task-signal/enabled?. The cues then feed
   `activation/drain-ctx`, which an activation provider may extend with pinned
   entry ids; absent a provider the ctx is the cues alone.

   The HIVEMIND read is keyed two ways: the reader id (caller plus project)
   owns the project cursor, and the caller alone owns the global cursor, so
   a session that touches several repos reads each global shout once.

   Each channel drain is recorded as [:mcp/mw :piggyback <channel>], channel in
   #{:async :memory :blocks :catchup :hivemind}; the descendant-project
   resolution inside the hivemind read as [:mcp/mw :piggyback :descendants]."
  ([handler] (wrap-handler-piggybacks handler nil))
  ([handler tool-name]
   (fn [args]
     (let [task-tokens (task-signal/cues tool-name args)
           content (handler args)
           caller-id (or (:_caller_id args) "coordinator")
           request-ctx {:tool-name tool-name :cues task-tokens :caller-id caller-id}
           async-cap (:allowance (spend-piggyback-budget response-piggyback-char-budget
                                                    async-buf/drain-char-budget 0))
           async-drain (metrics/timed [:mcp/mw :piggyback :async]
                         (async-buf/drain! caller-id (max 0 (- async-cap 160))))
           async-content (if async-drain
                           (id/wrap-delimited-block content "TOOLRESULT" (pr-str async-drain))
                           content)
           remaining-async (:remaining (spend-piggyback-budget response-piggyback-char-budget
                                                async-buf/drain-char-budget
                                                (- (piggyback-content-chars async-content)
                                                   (piggyback-content-chars content))))
           act-ctx (activation/drain-ctx request-ctx)
           memory-cap (:allowance (spend-piggyback-budget remaining-async 12000 0))
           memory-drain (when (> memory-cap 200)
                          (metrics/timed [:mcp/mw :piggyback :memory]
                            (drain-memory-piggyback caller-id
                              (assoc act-ctx :char-budget (- memory-cap 200)))))
           memory-content (if memory-drain
                            (id/wrap-memory-piggyback-content async-content memory-drain)
                            async-content)
           remaining-memory (:remaining (spend-piggyback-budget remaining-async 12000
                                                (- (piggyback-content-chars memory-content)
                                                   (piggyback-content-chars async-content))))
           ;; Blocks are an OPEN set: whatever addons registered under
           ;; :block/*, rendered by tag. The host names none of them, so a new
           ;; block is an addon plus a config entry rather than a commit here.
           blocks-cap (:allowance (spend-piggyback-budget remaining-memory blocks/max-response-chars 0))
           extra-blocks (binding [blocks/*stage-attachments?* true]
                          (metrics/timed [:mcp/mw :piggyback :blocks]
                            (blocks/render request-ctx blocks-cap)))
           ;; Budget all selected blocks, but commit staged blocks only after
           ;; the rest of the response has been built successfully.
           [staged ordinary] ((juxt filter remove) #(-> % meta :attach!) extra-blocks)
           blocks-content (reduce (fn [acc [tag body]] (id/wrap-delimited-block acc tag body))
                                  memory-content ordinary)
           staged-chars (reduce (fn [n [tag body]] (+ n (count body) (* 2 (count tag)) 17)) 0 staged)
           remaining-blocks (:remaining (spend-piggyback-budget remaining-memory
                                               blocks/max-response-chars
                                               (+ staged-chars
                                                  (- (piggyback-content-chars blocks-content)
                                                     (piggyback-content-chars memory-content)))))
           catchup-cap (:allowance (spend-piggyback-budget remaining-blocks 4000 0))
           catchup-blocks (when (> catchup-cap 100)
                            (metrics/timed [:mcp/mw :piggyback :catchup]
                              (drain-catchup-piggyback caller-id
                                ;; STRICT: this response owns a hard ceiling, so the
                                ;; provider costs candidates on the wire and defers an
                                ;; oversized one instead of letting it ride first.
                                (assoc request-ctx
                                       :char-budget (- catchup-cap 100)
                                       :strict? true
                                       :ceiling response-piggyback-char-budget))))
           catchup-content (reduce-kv
                            (fn [acc tag body]
                              (id/wrap-delimited-block acc
                                (str/upper-case (name tag))
                                (if (string? body) body (pr-str body))))
                            blocks-content (or catchup-blocks {}))
           caller (id/extract-caller-identity args)
           scope (id/extract-project-scope args)
           hm-agent-id (ctx-id/make-piggyback-agent-id caller scope)
           hm-project-id (ctx-id/project-scope-string scope)
           hivemind-msgs (metrics/timed [:mcp/mw :piggyback :hivemind]
                           (get-piggyback-messages hm-agent-id hm-project-id
                                                   (ctx-id/caller-id-string caller)))]
       (reduce (fn [content [tag body :as block]]
                 (let [attached (id/wrap-delimited-block content tag body)]
                   (if (blocks/attach! block) attached content)))
               (id/wrap-piggyback catchup-content hivemind-msgs)
               staged)))))

(m/=> wrap-handler-piggybacks [:function [:=> [:cat Handler] Handler] [:=> [:cat Handler ToolName] Handler]])


;; =============================================================================
;; Middleware Chain Composition
;; =============================================================================

(def ^:const ^:private max-verb-chars
  "Longest command verb kept as a label; longer verbs read as \"-\"."
  48)

(defn command-verb
  "The label for a call's command: the first word of `:command` (or
   \"command\"), \"-\" when absent, blank or longer than `max-verb-chars`."
  [args]
  (let [c (or (get args :command) (get args "command"))
        s (cond (keyword? c) (name c) (string? c) c :else nil)
        w (when s (let [t (str/triml s) i (.indexOf ^String t " ")]
                    (if (neg? i) t (subs t 0 i))))]
    (if (and w (pos? (count w)) (<= (count w) max-verb-chars)) w "-")))

(m/=> command-verb [:=> [:cat [:maybe :map]] :string])

(defn wrap-handler-metrics
  "Record each call as [:mcp/tool tool-name verb] (verb per `command-verb`),
   outcome :error when the chain throws (rethrown). Recording never fails the call."
  [handler tool-name]
  (let [tool (or tool-name "-")]
    (fn [args]
      (metrics/timed [:mcp/tool tool (command-verb args)]
        (handler args)))))

(m/=> wrap-handler-metrics [:=> [:cat Handler ToolName] Handler])

(def tool-observe-ext-key
  "Extension key of the post-call tool observer: (fn [observation]), result ignored."
  :tool/observe)

(def tool-observe-ext-ns
  "Namespace of the observer family: every extension registered under a key in
   this namespace (e.g. `:tool.observe/carto-flow`) is handed each observation,
   next to the legacy single key `tool-observe-ext-key`. One key per observer,
   so a later registration cannot evict an earlier one."
  "tool.observe")

(def ToolOutcome
  "How a call ended: {:outcome :ok :result r} or {:outcome :error :error t}."
  [:map [:outcome [:enum :ok :error]]])

(def ToolObservation
  "The observation every tool observer receives for one finished call. Open:
   `guard-raw-context` contributes :input, :agent-id, :cwd and the optional
   :caller-id / :verified-caller-id; the outcome contributes :result or :error.
   :started-at is taken before the handler runs, so :at - :started-at is the
   call's duration in ms."
  [:map
   [:tool ToolName]
   [:command [:maybe :string]]
   [:started-at :int]
   [:at :int]
   [:outcome [:enum :ok :error]]
   [:result {:optional true} :any]
   [:error {:optional true} :any]
   [:caller-id {:optional true} :string]
   [:verified-caller-id {:optional true} :string]])

(defn tool-observation
  "The observation handed to every tool observer for one finished call:
   `guard-raw-context` (tool, input, cwd, identity sources) plus :command (the
   whole command string, nil when absent), :started-at (epoch ms, taken before
   the handler ran), :at (epoch ms, when the call finished, so the duration is
   `(- at started-at)`) and `outcome` ({:outcome :ok :result r} or
   {:outcome :error :error throwable}).

   The 4-arity has no start time and reports :started-at = :at (a zero
   duration); callers that measure the call use the 5-arity.
   Shape: `ToolObservation`."
  ([tool-name args at outcome]
   (tool-observation tool-name args at at outcome))
  ([tool-name args started-at at outcome]
   (merge (guard-raw-context tool-name args)
          {:command (some-> (or (get args :command) (get args "command")) name)
           :started-at started-at
           :at at}
          outcome)))

(m/=> tool-observation
      [:function
       [:=> [:cat ToolName [:maybe :map] :int ToolOutcome] ToolObservation]
       [:=> [:cat ToolName [:maybe :map] :int :int ToolOutcome] ToolObservation]])

(defn- tool-observers
  "Every registered tool observer as [key fn]: the legacy single key
   `tool-observe-ext-key` first, then each extension under the
   `tool-observe-ext-ns` namespace, in key order."
  []
  (let [legacy (ext/get-extension tool-observe-ext-key)]
    (cond-> []
      legacy (conj [tool-observe-ext-key legacy])
      true   (into (ext/extensions-in-namespace tool-observe-ext-ns)))))

(defn emit-observation!
  "Hand `observation` (see `ToolObservation`) to every tool observer: the
   legacy `:tool/observe` extension plus every extension registered under a
   `tool.observe/...` key (e.g. `:tool.observe/carto-flow`). Each observer runs
   in its own try/catch, so one that throws is logged and the rest still run;
   nothing here can throw into the tool call. Returns the number of observers
   called. Observers are looked up per call, so a registration made after boot
   is picked up without a restart."
  [observation]
  (let [observers (try (tool-observers)
                       (catch Throwable e
                         (log/debug "tool observer lookup failed; none called"
                                    {:error (.getMessage e)})
                         []))]
    (doseq [[k observe] observers]
      (try
        (observe observation)
        (catch Throwable e
          (log/debug "tool observer threw; ignored"
                     {:observer k :tool (:tool observation) :error (.getMessage e)}))))
    (count observers)))

(m/=> emit-observation! [:=> [:cat :map] :int])

(defn wrap-handler-observe
  "Report each finished call to every tool observer (`emit-observation!`), then
   return the result or rethrow, unchanged. `:started-at` is taken before the
   handler runs and `:at` after it finishes. Soft seam: with no observer
   registered nothing is reported. An observer that throws is logged and
   ignored, and never stops the others. Sits inside retry, so a retried attempt
   is reported once per attempt."
  [handler tool-name]
  (fn [args]
    (if (empty? (try (tool-observers) (catch Throwable _ nil)))
      (handler args)
      (let [started-at (System/currentTimeMillis)
            report (fn [outcome]
                     (emit-observation!
                      (tool-observation tool-name args started-at
                                        (System/currentTimeMillis) outcome)))]
        (try
          (let [result (handler args)]
            (report {:outcome :ok :result result})
            result)
          (catch Throwable e
            (report {:outcome :error :error e})
            (throw e)))))))

(m/=> wrap-handler-observe [:=> [:cat Handler ToolName] Handler])

(defn wrap-handler-warmup
  "A tool call that arrives while the server is STILL BOOTING waits for
   readiness inside its own budget, or answers the typed `warming-up` payload.

   A hive-mcp restart spends 20-26 s inside Integrant init. A ling resumed
   into that window used to lose the call to the caller's own deadline, and
   the timeout killed the ling. Here the call either waits until the gate
   opens, or answers `{:content [{:type \"text\" :isError true :text <json>}]}`
   whose JSON names `:error \"warming-up\"` and `:retry-in-s N`, which
   the agent backend's bridge retries instead of dying.

   The wait budget is the call's own `timeout_ms` when it is smaller than the
   server's warm-up budget (`warmup/budget-for`), so a call is never held
   past the deadline it was given.

   With the gate open (every call in a healthy server, and every call in a
   test or a REPL that never closed it) this wrapper is ONE boolean read: the
   handler runs directly, exactly as before. It sits just inside metrics and
   outside every other layer, so a warming call neither queues as async work
   nor is judged by gates that would run nothing."
  [handler]
  (fn [args]
    (if-let [p (warmup/await-or-answer (warmup/budget-for args))]
      {:content (warmup/warming-up-content {:elapsed-ms (:elapsed-ms p)
                                            :retry-in-s (:retry-in-s p)})}
      (handler args))))

(m/=> wrap-handler-warmup [:=> [:cat Handler] Handler])

(defn build-middleware-chain
  "Compose the 11-layer middleware chain around a raw tool handler.
   Testable in isolation — no tool definition machinery needed.

   The metrics layer is OUTERMOST: it times the whole call, every other layer
   included, as [:mcp/tool tool-name verb].

   The grant gate sits just outside the guard: a call the caller's grant does
   not permit is refused before any rule is judged or any future is queued.

   The guard sits INSIDE context (so it judges keywordized args with identity
   already resolved) and OUTSIDE async (so a denied call is never spawned as a
   future)."
  [handler tool-name default-async-commands]
  (-> handler
      (wrap-handler-nats-notify tool-name)
      (wrap-handler-observe tool-name)
      wrap-handler-retry
      (wrap-handler-async tool-name)
      (cond-> (seq default-async-commands)
        (wrap-handler-default-async-for-commands default-async-commands))
      (wrap-handler-guard tool-name)
      (wrap-handler-grant tool-name)
      wrap-handler-normalize
      wrap-handler-compress
      (wrap-handler-piggybacks tool-name)
      wrap-handler-context
      wrap-handler-response
      wrap-handler-warmup
      (wrap-handler-metrics tool-name)))

(m/=> build-middleware-chain [:=> [:cat Handler ToolName [:maybe [:or [:set :any] [:sequential :any]]]] Handler])
