(ns hive-mcp.context.request
  "Thread-local execution context for agent tool calls. Minimal dependencies to avoid cycles."
  (:require [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:dynamic *request-ctx*
  "Dynamic var holding request context during tool execution."
  nil)

(def ^:dynamic *request-cache*
  "Per-request memoization cache. Bound to a fresh atom per MCP request.
   Automatically cleared when the binding unwinds (request completes).
   Use `request-memoize` to cache expensive computations within a request.

   Lifecycle:
   - Created by `wrap-handler-context` (outermost middleware layer)
   - Preserved by `with-request-context` if already bound
   - Shared across all middleware wrappers + handler in the same request
   - GC'd when the dynamic binding scope exits

   What to cache:
   - extract-project-id (require + resolve + .hive-project.edn read, called 4x/request)
   - extract-caller-id (called 3x/request, cheap but free to cache)
   - Any expensive handler-internal computation that repeats within one request

   What NOT to cache:
   - Side-effectful drains (piggyback, memory, async) — these consume on read"
  nil)

(def ^:dynamic ^:deprecated *current-agent-id*
  "DEPRECATED: Use *request-ctx* instead."
  nil)

(defmacro with-request-context
  "Execute body with the given request context bound.
   Preserves *request-cache* if already bound (e.g. by wrap-handler-context),
   otherwise creates a fresh cache atom for this scope."
  [ctx & body]
  #_{:clj-kondo/ignore [:deprecated-var]}
  `(let [cache# (or *request-cache* (atom {}))]
     (binding [*request-ctx* ~ctx
               *current-agent-id* (:agent-id ~ctx)
               *request-cache* cache#]
       ~@body)))

(defn current-agent-id
  "Get the current agent-id from execution context."
  []
  (or (:agent-id *request-ctx*)
      #_{:clj-kondo/ignore [:deprecated-var]}
      *current-agent-id*))

(defn current-project-id
  "Get the current project-id from execution context."
  []
  (:project-id *request-ctx*))

(defn current-directory
  "Get the current working directory from execution context."
  []
  (:directory *request-ctx*))

(defn- blank-dir?
  "True when `s` names no directory: nil, or a blank string."
  [s]
  (or (nil? s) (and (string? s) (.isBlank ^String s))))

(defn- caller-directory-slots
  "The HCR chain as ordered [source value] pairs, highest priority first."
  [args]
  [[:explicit    (:directory args)]
   [:caller-cwd  (:_caller_cwd args)]
   [:request-ctx (current-directory)]
   [:server-cwd  (System/getProperty "user.dir")]])

(defn- first-filled-slot
  "The first [source value] pair of the chain whose value is not blank."
  [args]
  (first (remove (comp blank-dir? second) (caller-directory-slots args))))

(defn resolve-caller-directory
  "HCR directory resolution chain used by project-scope-aware handlers.

   Priority:
   1. Explicit :directory arg (user override)
   2. :_caller_cwd (injected by bb-mcp — per-session cwd = user cwd)
   3. Request-ctx :directory (wrap-handler-context)
   4. Server's user.dir (last-resort fallback — shared JVM; may be wrong)

   Returns nil only if every source is blank. Centralizes the fallback
   chain so all scope-sensitive handlers (catchup, wrap, spawn, project-id
   derivation) stay DRY."
  ([] (resolve-caller-directory nil))
  ([args]
   (second (first-filled-slot args))))

(defn caller-directory-source
  "Diagnostic: which slot in the HCR chain supplied the directory.
   Useful for log lines so ops can see whether scope is coming from
   explicit arg, bb-mcp injection, request ctx, or server fallback.
   Always the slot whose value `resolve-caller-directory` returns;
   :server-cwd when every slot is blank."
  [args]
  (or (first (first-filled-slot args)) :server-cwd))

(defn current-session-id
  "Get the current session-id from execution context."
  []
  (:session-id *request-ctx*))

(defn current-identity
  "The verified identity of the request in flight, bound at the request
   boundary by hive-mcp.agent.identity: {:caller-id :claimant :verified?
   :claims}. nil when nothing was resolved (outside a request)."
  []
  (:identity *request-ctx*))

(defn current-verified-caller-id
  "The caller id of the request in flight when its spawn credential verified,
   else nil. A credential that failed verification is never identity."
  []
  (let [{:keys [verified? caller-id]} (current-identity)]
    (when (and verified? (string? caller-id) (not (.isBlank ^String caller-id)))
      caller-id)))

(defn current-caller-id
  "The MCP caller of the request in flight, or nil: the verified caller id
   when the request's credential verified, else the transport's `_caller_id`
   as asserted. The grant gate and enclave lineage read this, so they use the
   verified id whenever one is present."
  []
  (or (current-verified-caller-id)
      (:caller-id *request-ctx*)))

(defn current-owner-id
  "The owner for a durable receipt: the transport session id, never read from
   args. `session-agent-id` with a nil agent id returns the caller id, which
   is exactly the per-session value wanted. A model that passes :agent_id
   cannot nominate who owns a receipt (Delta 1 of 20261128022332-45c11773).

   Nil when no credential verified and no transport id present: the caller
   cannot later look up a receipt, so the wrap runs without one."
  []
  (session-agent-id nil (current-caller-id)))

(m/=> current-owner-id
      [:=> [:cat] [:maybe :string]])

(def coordinator-role
  "The agent id every coordinator session shares: a role, not an identity."
  "coordinator")

(defn session-agent-id
  "The id a request speaks as, from its `agent-id` and its `caller-id`.

   A specific agent id wins. A blank one, or the bare coordinator role,
   resolves to the caller id when the transport supplied one, so each
   coordinator session answers as its own `coordinator:<session>`. With no
   caller id the agent id is returned as given, nil when blank."
  [agent-id caller-id]
  (let [present (fn [s] (when (and (string? s) (not (.isBlank ^String s))) s))
        agent   (present agent-id)
        caller  (present caller-id)]
    (if (and caller (or (nil? agent) (= coordinator-role agent)))
      caller
      agent)))

(defn current-session-agent-id
  "`session-agent-id` of the request in flight. `args` may carry an explicit
   `:agent_id` and the transport's `:_caller_id`; each falls back to the bound
   request context."
  ([] (current-session-agent-id nil))
  ([args]
   (session-agent-id (or (:agent_id args) (current-agent-id))
                     (or (:_caller_id args) (current-caller-id)))))

(defn attribution
  "Who a write is attributed to. Pure.

   Inputs: `verified-id` (the caller id whose spawn credential verified),
   `caller-id` (the transport-stamped `_caller_id`) and `legacy-id` (what the
   writer used before: an agent id from args, context or env).

   -> {:id :verified? :source}, source one of :verified :caller :legacy.
   The verified id wins, then the caller id, then the legacy id. When either
   id is present the legacy id is never the source, so a model-supplied
   `agent_id` cannot change who a write is attributed to. :id is nil only
   when every input is blank."
  [{:keys [verified-id caller-id legacy-id]}]
  (let [present (fn [s] (when (and (string? s) (not (.isBlank ^String s))) s))]
    (if-let [v (present verified-id)]
      {:id v :verified? true :source :verified}
      (if-let [c (present caller-id)]
        {:id c :verified? false :source :caller}
        {:id (present legacy-id) :verified? false :source :legacy}))))

(defn current-attribution
  "`attribution` of the request in flight, with `legacy-id` as the fallback
   a writer used before. Outside a request it is the legacy id."
  [legacy-id]
  (attribution {:verified-id (current-verified-caller-id)
                :caller-id   (:caller-id *request-ctx*)
                :legacy-id   legacy-id}))

(def verified-tag
  "Marks a memory entry whose writer's spawn credential verified."
  "agent-verified")

(defn attribution-tags
  "Tags an `attribution` adds to a memory entry, beside the existing
   `agent:<id>` tag, which is left as it was so queries on it keep working.
   Pure. `agent-session:<id>` when the id came from the transport or a
   credential, plus `verified-tag` when it verified. The legacy path adds
   nothing."
  [{:keys [id verified? source]}]
  (cond-> []
    (and id (not= :legacy source)) (conj (str "agent-session:" id))
    verified?                      (conj verified-tag)))

(defn attribution-created-by
  "The KG edge `created-by` an `attribution` writes: `agent:<id>` when the id
   came from the transport or a credential, else `legacy` unchanged (the value
   the writer used before, which may be nil or a system label). Pure."
  [{:keys [id source]} legacy]
  (if (and id (not= :legacy source))
    (str "agent:" id)
    legacy))

(defn current-timestamp
  "Get the request timestamp from execution context."
  []
  (:timestamp *request-ctx*))

(defn current-depth
  "Get the current nesting depth from execution context."
  []
  (:depth *request-ctx*))

(defn request-ctx
  "Get the full request context map."
  []
  *request-ctx*)

(defn make-request-ctx
  "Create a new request context map from the given options."
  [{:keys [agent-id caller-id project-id directory session-id timestamp depth]
    :or {timestamp (java.util.Date.)
         depth 1}}]
  {:agent-id   agent-id
   :caller-id  caller-id
   :project-id project-id
   :directory  directory
   :session-id session-id
   :timestamp  timestamp
   :depth      depth})

(defn increment-depth
  "Return a new context with depth incremented."
  [ctx]
  (update ctx :depth (fnil inc 0)))

;; ── Request-Level Memoization ────────────────────────────────────

(defn request-memoize
  "Memoize a computation within the current request scope.

   When *request-cache* is bound (inside a tool request), returns cached value
   for cache-key or computes via compute-fn, stores, and returns it.

   When *request-cache* is nil (outside request context, e.g. in tests or REPL),
   falls through to compute-fn without caching.

   cache-key:  any hashable key — use a vector for composite keys,
               e.g. [:project-id \"/home/user/project\"]
   compute-fn: zero-arg function producing the value

   Thread-safety: Each request gets its own atom, so no cross-request contention.
   The atom uses compare-and-swap internally, which is safe for concurrent reads
   within a single request (e.g. async piggyback futures)."
  [cache-key compute-fn]
  (if-let [cache *request-cache*]
    (let [sentinel ::not-found
          cached (get @cache cache-key sentinel)]
      (if (identical? cached sentinel)
        (let [v (compute-fn)]
          (swap! cache assoc cache-key v)
          v)
        cached))
    (compute-fn)))

(defn request-cache-stats
  "Return stats about the current request cache for debugging.
   Returns nil when outside request context."
  []
  (when-let [cache *request-cache*]
    (let [entries @cache]
      {:entry-count (count entries)
       :keys (keys entries)})))

;; ── Contracts ──────────────────────────────────────────────────────────────
;; Context slots are filled by the transport, so reads are permissive: an id
;; is a string when present, a directory may be any value a caller passed
;; (a File is accepted and returned as-is by the HCR chain).

(def RequestCtxOpts
  "Options `make-request-ctx` reads; every key optional."
  [:map
   [:agent-id {:optional true} [:maybe :string]]
   [:caller-id {:optional true} [:maybe :string]]
   [:project-id {:optional true} [:maybe :string]]
   [:directory {:optional true} [:maybe :string]]
   [:session-id {:optional true} [:maybe :string]]
   [:timestamp {:optional true} [:maybe inst?]]
   [:depth {:optional true} [:maybe :int]]])

(def RequestCtx
  "Shape `make-request-ctx` builds and `with-request-context` binds. An
   explicit nil :timestamp or :depth in the options is kept (`:or` only fills
   absent keys)."
  [:map
   [:agent-id [:maybe :string]]
   [:caller-id [:maybe :string]]
   [:project-id [:maybe :string]]
   [:directory [:maybe :string]]
   [:session-id [:maybe :string]]
   [:timestamp [:maybe inst?]]
   [:depth [:maybe :int]]])

(def Attribution
  "Who a write is attributed to; see `attribution`."
  [:map
   [:id [:maybe :string]]
   [:verified? :boolean]
   [:source [:enum :verified :caller :legacy]]])

(def ^:private DirSource
  [:enum :explicit :caller-cwd :request-ctx :server-cwd])

(m/=> current-agent-id [:=> [:cat] [:maybe :string]])
(m/=> current-project-id [:=> [:cat] [:maybe :string]])
(m/=> resolve-caller-directory [:function
                                [:=> [:cat] :any]
                                [:=> [:cat [:maybe :map]] :any]])
(m/=> caller-directory-source [:=> [:cat [:maybe :map]] DirSource])
(m/=> current-session-id [:=> [:cat] [:maybe :string]])
(m/=> current-identity [:=> [:cat] [:maybe :map]])
(m/=> current-verified-caller-id [:=> [:cat] [:maybe :string]])
(m/=> current-caller-id [:=> [:cat] [:maybe :string]])
(m/=> current-session-agent-id [:function
                                [:=> [:cat] [:maybe :string]]
                                [:=> [:cat [:maybe :map]] [:maybe :string]]])
(m/=> attribution [:=> [:cat [:maybe [:map
                                      [:verified-id {:optional true} :any]
                                      [:caller-id {:optional true} :any]
                                      [:legacy-id {:optional true} :any]]]]
                   Attribution])
(m/=> current-attribution [:=> [:cat :any] Attribution])
(m/=> attribution-tags [:=> [:cat [:maybe :map]] [:vector :string]])
(m/=> attribution-created-by [:=> [:cat [:maybe :map] :any] :any])
(m/=> current-timestamp [:=> [:cat] [:maybe inst?]])
(m/=> current-depth [:=> [:cat] [:maybe :int]])
(m/=> request-ctx [:=> [:cat] [:maybe :map]])
(m/=> make-request-ctx [:=> [:cat [:maybe RequestCtxOpts]] RequestCtx])
(m/=> increment-depth [:=> [:cat [:maybe [:map [:depth {:optional true} [:maybe :int]]]]]
                       [:map [:depth :int]]])
(m/=> request-memoize [:=> [:cat :any ifn?] :any])
(m/=> request-cache-stats [:=> [:cat] [:maybe [:map
                                              [:entry-count [:int {:min 0}]]
                                              [:keys [:maybe [:sequential :any]]]]]])

(m/=> current-directory [:=> [:cat] [:maybe :string]])
(m/=> session-agent-id [:=> [:cat [:maybe :string] [:maybe :string]] [:maybe :string]])