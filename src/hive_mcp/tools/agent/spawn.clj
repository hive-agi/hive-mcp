(ns hive-mcp.tools.agent.spawn
  "Agent spawn handler for creating new ling agents.

   Includes defense-in-depth guard: child lings (spawned agents) are
   denied from spawning further agents to prevent recursive self-call
   chains (Ling→agent.spawn→Ling→agent.spawn→∞)."
  (:require [hive-mcp.tools.core :refer [mcp-error mcp-json]]
            [hive-mcp.tools.agent.helpers :as helpers]
            [hive-mcp.agent.protocol :as proto]
            [hive-mcp.agent.ling :as ling]
            [hive-mcp.agent.ling.lifecycle :as lifecycle]
            [hive-mcp.transport.spawn :as spawn-chain]
            [hive-mcp.agent.type-registry :as agent-type-registry]
            [hive-mcp.extensions.effort :as effort]
            [hive-mcp.agent.spawn-mode-registry :as spawn-registry]
            [hive-spi.agent.spawn-route.registry :as spawn-route]
            [hive-mcp.config.tier-route :as tier-route]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.knowledge-graph.scope :as kg-scope]
            [hive-spi.swarm.guards :as guards]
            [hive-mcp.schema.tools :as schema]
            [taoensso.timbre :as log]
            [clojure.string :as str]
            [hive-mcp.channel.audience :as audience]
            [hive-mcp.agent.ling.headless-registry :as headless-registry]
            [hive-mcp.emacs-ext.client :as emacs-client]
            [hive-mcp.agent.grant :as grant]
            [malli.core :as m]
            [hive-mcp.tools.result-bridge :as rb]
            [hive-mcp.context.request :as request-ctx]
            [hive-mcp.agent.ling.spawn :as spawn-impl]
            [hive-mcp.extensions.spawn-admission :as admission]
            [hive-mcp.system.heap-admission :as heap-admission]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.tools.kanban.card-brief :as card-brief]
            [hive-spi.kanban.registry :as kanban-port]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.tools.kanban.transitions :as kt]
            [hive-mcp.plan.status :as plan-status]
            [hive-mcp.await.domain :as await-domain]
            [hive-mcp.await.lineage :as lineage]
            [hive-mcp.await.registry :as await-registry]
            [hive-mcp.await.wake-gate :as wake-gate]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.vectordb.kanban-facade :as kanban-facade]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- resolve-project-scope
  "Resolve effective project-id for a spawned agent via hierarchy."
  [project_id cwd parent]
  (or project_id
      (when cwd
        (let [inferred (kg-scope/infer-scope-from-path cwd)]
          (when (and inferred (not= inferred "global"))
            inferred)))
      (when parent
        (when-let [parent-data (queries/get-slave parent)]
          (:slave/project-id parent-data)))
      (when cwd
        (last (str/split cwd #"/")))))

;;; =============================================================================
;;; Spawn Guard (Defense-in-Depth — Layer 3)
;;; =============================================================================

(defn- build-spawn-denied-message
  "Build dynamic spawn denial message with current depth info."
  []
  (str "SPAWN DENIED: Child lings cannot spawn agents.\n\n"
       "You are running as a child ling (HIVE_MCP_ROLE=child-ling, depth="
       (guards/ling-depth) ").\n"
       "Agent spawning is restricted to the coordinator to prevent recursive\n"
       "self-call chains (Ling→spawn→Ling→spawn→∞).\n\n"
       "If you need parallel work, use hivemind_shout to request the coordinator\n"
       "to spawn agents on your behalf."))

(defn- heap-refusal
  "Layer 4: the spawn refusal for a hard-pressure `reading`
   (`hive-mcp.system.heap-admission/hard-pressure`). Nothing is queued and
   the brief is dropped, so it says so, with the measured figures and when to
   retry."
  [{:keys [level basis heap-pct now-pct post-gc-pct pool watermarks]}]
  (let [hard-pct (some-> (:hard watermarks) double (* 100.0) Math/round int)
        retry-s  heap-admission/retry-after-s]
    {:success            false
     :refused            true
     :reason             "heap-pressure"
     :level              (some-> level clojure.core/name)
     :basis              (clojure.core/name (or basis :instant))
     :heap_post_gc_pct   post-gc-pct
     :heap_now_pct       now-pct
     :hard_watermark_pct hard-pct
     :retry_after_s      retry-s
     :brief_kept         false
     :message
     (str "Spawn refused: heap pressure. "
          (if (= :post-gc basis)
            (str "The JVM heap is " heap-pct "% full after its last old-gen collection"
                 (when pool (str " (" pool ")")) ", at or above the hard watermark of "
                 hard-pct "% (" now-pct "% in use right now, counting uncollected garbage). ")
            (str "The JVM heap is " heap-pct "% in use, at or above the hard watermark of "
                 hard-pct "%; no post-GC reading is available here, so this figure "
                 "counts uncollected garbage. "))
          "Nothing was queued and the brief was NOT kept: resend the full task text. "
          "Retry after " retry-s "s. If the post-GC figure stays at or above "
          hard-pct "%, the live set is too large for -Xmx: raise -Xmx or stop idle lings.")}))

;;; =============================================================================
;;; Spawn Handler
;;; =============================================================================

(defn caller-parent
  "The parent a spawn by `caller-id` is attributed to when no `parent` is
   named. A coordinator-lane caller counts only when it names a SESSION
   (`coordinator:<session>`), so the spawn's shouts reach that one window; a
   lane spelled without a session (`coordinator`, `coordinator-hive`) leaves
   the spawn root-level, the lane the audience layer routes to every
   coordinator reader. Blank or nil is root-level. The reading is
   `hive-mcp.agent.ling.spawn/caller-lineage`, shared with the spawn plan."
  [caller-id]
  (spawn-impl/caller-lineage caller-id))

(defn request-caller
  "The caller id of the request in flight, or nil: the verified caller id of
   the request first, then the transport-stamped `:_caller_id`, then the
   request context's asserted caller. Never an argument the agent wrote, so a
   model-supplied `agent_id` can change nothing here.

   Shared by `spawner` and `effective-parent` so a spawn's recorded parent and
   its recorded spawner are read through the SAME trust chain and cannot
   disagree."
  [{:keys [_caller_id]}]
  (let [present (fn [s] (when-not (str/blank? (str s)) (str s)))]
    (or (present (request-ctx/current-verified-caller-id))
        (present _caller_id)
        (present (request-ctx/current-caller-id)))))

(defn effective-parent
  "The parent a spawn is attributed to. An explicit non-blank `parent` wins.
   Otherwise the caller is the parent, read by `request-caller` and reduced by
   `caller-parent`: the verified caller id of the request in flight, else the
   transport-stamped `:_caller_id`, else the request context's asserted caller.

   Reading the request context is what makes a nested spawn ownable. A ling
   that spawns from its own loop reaches this handler in-JVM, so no transport
   stamps `_caller_id`; the runner binds the ling's own trusted id there (see
   `hive-mcp.agent.executor/execute-tool`). Without it the child was recorded
   with no parent at all.

   This is routing (whose window the spawn's shouts reach), not trust: an
   explicit `parent` may name any agent, so nothing that grants membership or
   capabilities reads it while the caller is known. See `spawner`."
  [{:keys [parent] :as params}]
  (let [explicit (when-not (str/blank? (str parent)) parent)]
    (or explicit (caller-parent (request-caller params)))))

(defn spawner
  "Who actually asked for this spawn: the request's caller, never the
   `parent` param. Read by `request-caller` and reduced by `caller-parent`.
   The empty string when the caller is unknown or root-level.

   It is recorded as :slave/spawned-by, and enclave membership (hive-cloak's
   lineage) and the child's grant (`spawn-grant`) follow it instead of
   :slave/parent, so naming another session as `parent` inherits nothing."
  [params]
  (or (caller-parent (request-caller params)) ""))

(defn- normalize-tier
  "Normalize the optional economy role. cheap delegates model selection to the
   configured ling default; frontier permits an explicit model."
  [v]
  (when (some? v)
    (let [tier (if (keyword? v) v (keyword (str v)))]
      (if (contains? #{:cheap :frontier} tier)
        tier
        (throw (ex-info "tier must be cheap or frontier"
                        {:param "tier" :value v}))))))

(defn sandbox-decision
  "Pure reading of the optional `sandbox` spawn param: nil (host default),
   true, false, or :refused. Fails CLOSED: only a boolean or the strings
   \"true\"/\"false\" are accepted. Anything else, a backend name such as
   \"darkmatter\" or a map naming one, is :refused rather than read as false,
   which would run the ling with no sandbox at all, or as true, which would
   silently swap the requested backend for bwrap. Per-spawn backends are card
   20261006212408-519d3e2b."
  [v]
  (cond
    (nil? v)      nil
    (boolean? v)  v
    (= "true" v)  true
    (= "false" v) false
    :else         :refused))

(defn normalize-sandbox
  "`sandbox-decision` of V, throwing on :refused so the spawn is refused."
  [v]
  (let [d (sandbox-decision v)]
    (if (= :refused d)
      (throw (ex-info (str "sandbox must be true or false; got " (pr-str v)
                           ". A per-spawn sandbox backend (e.g. darkmatter) is not"
                           " supported yet, so the spawn is refused rather than run"
                           " unsandboxed.")
                      {:param "sandbox" :value v}))
      d)))

(defn- normalize-token-budget
  "Normalize a positive context-reconstruction budget from MCP JSON."
  [v]
  (when (some? v)
    (let [n (if (string? v) (parse-long v) v)]
      (if (and (integer? n) (pos? n))
        (long n)
        (throw (ex-info "token_budget must be a positive integer"
                        {:param "token_budget" :value v}))))))

(def ^:private coerce-loop-params
  "Raw MCP llm_retries/resume/chat_run_id -> valid SpawnLoopParams, or ex-info."
  (schema/param-coercer "llm_retries/resume/chat_run_id" schema/SpawnLoopParams))

(defn- resume->backend
  "Pure: a valid ResumeParam as the kebab map the headless backend reads."
  [{:keys [run_id at prompt]}]
  (cond-> {:run-id run_id}
    at     (assoc :at at)
    prompt (assoc :prompt prompt)))

(defn turn-budget-normalizer
  "The turn-budget port: hive-agent's turn_budget normalizer, soft-resolved so
   core requires no addon statically and grows no namespace under the frozen
   hive-agent extraction. nil when hive-agent is not on the classpath."
  []
  (swallow/attempt (some-> (requiring-resolve 'hive-agent.swarm.wave-params/normalize-turn-budget) deref)))

(defn turn-budget-opt
  "Pure: the lease spec for a raw turn_budget V through NORMALIZE (the port).
   nil V -> nil (the backend's defaults). A V with no NORMALIZE (hive-agent
   absent) throws ex-info naming turn_budget, so a lease is never dropped
   silently."
  [normalize v]
  (when (some? v)
    (if normalize
      (normalize v)
      (throw (ex-info "turn_budget needs the hive-agent addon, which is not loaded"
                      {:param "turn_budget" :value v})))))

(defn time-budget-opt
  "Pure: a raw time_budget_ms V as the run's wall-clock budget in ms. An
   integer or a string of one; positive -> that long. nil, zero or negative
   -> nil (no deadline, as hive-agent.loop.time-budget reads them). Anything
   else throws ex-info naming time_budget_ms."
  [v]
  (when (some? v)
    (let [n (cond
              (integer? v) v
              (string? v)  (parse-long (str/trim v))
              :else        nil)]
      (when-not (integer? n)
        (throw (ex-info "time_budget_ms must be an integer number of milliseconds"
                        {:param "time_budget_ms" :value v})))
      (when (pos? n) (long n)))))

(defn loop-opts
  "Validate the loop params of a spawn request once, by SpawnLoopParams, and
   return them as ling opts: {:llm-retries n :resume {...} :chat-run-id s
   :turn-budget {...} :time-budget-ms n :effort kw}, absent keys omitted. A
   malformed value throws ex-info with the humanized errors.

   :effort is the canonical reasoning-effort level, validated against the
   headless backend's own vocabulary (see `hive-mcp.extensions.effort`): an unknown
   level throws :reasoning/invalid-effort, never silently dropped. It rides
   the ling ctx to the headless backend the way :turn-budget does.

   :time-budget-ms is the run's wall-clock budget (see time-budget-opt); it
   rides the ling ctx to the headless backend the way :turn-budget does.

   :turn-budget is the lease spec (hive-agent.swarm.wave-params/normalize-turn-budget,
   reached through the turn-budget port, see turn-budget-normalizer):
   kebab keys, :judge a keyword. It rides the ling ctx to the headless
   backend, which reads it as hive-agent.loop.spawn/build-spawn-config's
   :turn-budget.

   NORMALIZE is that port, a fn raw-turn_budget -> lease spec; the 1-arity
   resolves it from the hive-agent addon."
  ([params] (loop-opts params (turn-budget-normalizer)))
  ([params normalize]
   (let [{:keys [llm_retries resume chat_run_id]}
         (coerce-loop-params (select-keys params [:llm_retries :resume :chat_run_id]))
         turn-budget (turn-budget-opt normalize (:turn_budget params))
         time-budget (time-budget-opt (:time_budget_ms params))
         effort-level (effort/validate (effort/order) (:effort params))]
     (cond-> {}
       llm_retries (assoc :llm-retries llm_retries)
       resume      (assoc :resume (resume->backend resume))
       chat_run_id (assoc :chat-run-id chat_run_id)
       turn-budget (assoc :turn-budget turn-budget)
       time-budget (assoc :time-budget-ms time-budget)
       effort-level (assoc :effort effort-level)))))

(defn normalize-resume
  "The MCP `resume` object as the kebab map the headless backend reads:
   {:run-id str :at {:seq n}|{:turn t}|absent :prompt str?}. nil in, nil out."
  [v]
  (:resume (loop-opts {:resume v})))

(defn effort-refusal
  "Pure: an error message when OPTS carry an :effort that the resolved spawn
   MODE cannot carry, else nil. CAPABILITIES is the set MODE's headless
   backend declared at registration, nil when MODE is no registered headless
   backend (a terminal mode such as claude or vterm), which has no reasoning
   effort control."
  [mode opts capabilities]
  (when (and (some? (:effort opts)) (nil? capabilities))
    (str "effort needs a headless backend; this spawn resolved to " (pr-str mode)
         ", which has no reasoning effort control and would drop it. Retry with "
         "spawn_mode=\"headless\" or omit effort.")))

(m/=> effort-refusal [:=> [:cat :any [:maybe :map] [:maybe set?]] [:maybe :string]])

(defn chat-point-refusal
  "Pure: an error message when OPTS carry chat-point params that the
   resolved spawn MODE would silently drop, else nil. CAPABILITIES is the
   set MODE's backend declared at registration; only :chat-points reads them."
  [mode opts capabilities]
  (when-let [given (seq (filter #(contains? opts %) [:resume :chat-run-id]))]
    (when-not (contains? capabilities :chat-points)
      (str (str/join " and " (map {:resume "resume" :chat-run-id "chat_run_id"} given))
           " needs a chat-point capable headless backend; this spawn resolved to "
           (pr-str mode) ", which would drop them."))))

(defn provider-preflight-refusal
  "An error map when the resolved spawn MODE would call PROVIDER with a
   credential that cannot work (secret missing, key rejected, credit
   exhausted), else nil. Only a registered headless backend calls the provider
   through hive's configured key; a terminal mode runs its own CLI and is not
   checked.

   The check itself belongs to the agent backend: it is asked through the
   hive-spi spawn-route slot (`hive-spi.agent.spawn-route.registry/preflight`),
   which resolves the installed router on every call. Core names no vendor and
   reads no provider registry; with no router installed the Noop refuses
   nothing, so a host with no agent backend spawns as before."
  [mode provider]
  (when (and provider (contains? (headless-registry/registered-headless) mode))
    (spawn-route/preflight (some-> provider str))))

(defn backend-provider-refusal
  "A refusal map when the resolved MODE is a headless backend that declares
   the providers it serves and PROVIDER is not one of them, else nil. A
   terminal mode (claude, vterm) runs its own CLI and is not judged."
  [mode provider]
  (when (and provider (contains? (headless-registry/registered-headless) mode))
    (headless-registry/provider-refusal mode (keyword (clojure.core/name provider)))))

(m/=> backend-provider-refusal [:=> [:cat :any :any] [:maybe :map]])

(defn credential-message
  "One sentence for a credential refusal ERR of PROVIDER: the router's own
   message (the agent backend answers 'provider X has no key (secret
   :x-api-key); set it or pick another model'), then its fix when the message
   does not carry it."
  [provider err]
  (let [msg (or (:message err) (str "provider " (clojure.core/name provider) " cannot serve this spawn"))
        fix (:fix err)]
    (if (and fix (not (str/includes? msg fix))) (str msg ". Fix: " fix) msg)))

(m/=> credential-message [:=> [:cat :any :map] :string])

(def ^:dynamic *editor-reachable?*
  "0-arg port: true when an Emacs daemon answers. Read per spawn."
  (fn [] (boolean (emacs-client/emacs-running?))))

(defn vessel-need
  "What MODE needs from an editor vessel, or nil when it needs none: the
   vessel kind and the headless alternative that needs no editor. hive infra
   works regardless of the editor; claude/vterm are vessel modes."
  [mode]
  (when (spawn-registry/requires-emacs? mode)
    {:needs "emacs-daemon"
     :mode (clojure.core/name mode)
     :alternative "headless"
     :note (str "spawn_mode " (clojure.core/name mode) " runs in an Emacs buffer and needs a "
                "running Emacs daemon; spawn_mode=\"headless\" needs no editor")}))

(m/=> vessel-need [:=> [:cat :any] [:maybe :map]])

(defn editor-preflight-refusal
  "Message refusing MODE when it needs Emacs and REACHABLE? answers false, else nil.
   REACHABLE? is only called for Emacs-bound modes."
  [mode reachable?]
  (when (and (spawn-registry/requires-emacs? mode) (not (reachable?)))
    (str "spawn_mode " (clojure.core/name mode) " needs a running Emacs daemon, "
         "and none answered. Start Emacs (emacs --daemon) or retry with "
         "spawn_mode=\"headless\", which needs no Emacs.")))

(defn resolve-spawn-mode
  "The spawn mode of a request and how it was chosen. An explicit `requested`
   mode stays strict: it is returned as is, with no fallback, so the preflight
   refuses an unusable one by name. With none, the :spawn chain
   (config.edn [:transports :spawn :chain], shipped [:headless :tmux :vterm])
   picks the first mode that can serve: one needing Emacs is skipped, with its
   reason, while Emacs is down. REACHABLE? is the Emacs port.
   Answers {:mode kw :resolved-by :explicit|:primary|:fallback :skipped [..]}.
   Throws ex-info naming every skipped mode when none can serve."
  [requested reachable?]
  (if requested
    {:mode (keyword requested) :resolved-by :explicit :skipped []}
    (let [out (spawn-chain/resolve-mode! (spawn-chain/default-env reachable?))]
      (if-let [entry (find out :ok)]
        (let [{:keys [via resolved-by skipped]} (val entry)]
          {:mode via :resolved-by resolved-by :skipped skipped})
        (throw (ex-info (str "no spawn mode can serve: "
                             (str/join "; " (map (fn [{:keys [adapter reason error]}]
                                                   (str (clojure.core/name adapter) " "
                                                        (clojure.core/name reason)
                                                        (when-let [msg (:message error)]
                                                          (str " (" msg ")"))))
                                                 (:skipped out))))
                        {:skipped (:skipped out)}))))))

(defn spawn-brief
  "The initial task a spawn carries: `task`, else `prompt`. Blank counts as
   absent. Throws ex-info when both are given and differ."
  [{:keys [task prompt]}]
  (let [t (when-not (str/blank? task) task)
        p (when-not (str/blank? prompt) prompt)]
    (if (and t p (not= t p))
      (throw (ex-info "task and prompt disagree: pass one initial brief"
                      {:param "prompt"}))
      (or t p))))

;;; =============================================================================
;;; Card as brief
;;; =============================================================================

(def ^:dynamic *card-edges*
  "1-arg port: the KG edges touching card ID, both directions, each a map
   with :kg-edge/from :kg-edge/to :kg-edge/relation. Rebound by tests."
  (fn [id]
    (when-let [from (requiring-resolve 'hive-mcp.knowledge-graph.edges/get-edges-from)]
      (concat (from id)
              ((requiring-resolve 'hive-mcp.knowledge-graph.edges/get-edges-to) id)))))

(def ^:dynamic *card-plans*
  "2-arg port: the plan memories tagged plan-task:<CARD-ID> (the tag
   plan-to-kanban writes on the plan for every card it creates), read in
   PROJECT-ID, the card's own project. Rebound by tests."
  (fn [card-id project-id]
    ((requiring-resolve 'hive-mcp.vectordb.facade/query-entries)
     :type "plan" :project-id project-id
     :tags [(str plan-status/task-prefix card-id)] :limit 20)))

(def ^:dynamic *brief-deadline-ms*
  "The one deadline, in ms, every read of a card brief shares: the card, its
   KG links and its plan. A link or plan read still running at the deadline
   is left out and the brief says so. Rebound by tests."
  3000)

(defn- plan-entry?
  [entry]
  (= "plan" (some-> (:type entry) clojure.core/name)))

(defn card-links
  "Pure: the ids a card links in EDGES: the other end of each edge touching
   CARD-ID, in edge order, distinct. Ids only. No edge makes a memory the
   card's plan: the plan is the one that names the card in its own
   plan-task tag (see `card-plan`)."
  [card-id edges]
  (let [other (fn [{:kg-edge/keys [from to]}] (if (= from card-id) to from))]
    {:linked (->> edges (map other) (remove #(or (nil? %) (= card-id %))) distinct vec)}))

(m/=> card-links [:=> [:cat :any [:maybe [:sequential :map]]]
                  [:map [:linked [:vector :any]]]])

(defn- card-plan
  "The plan whose rules a card brief carries: among PLANS, an entry of type
   plan tagged plan-task:<CARD-ID> and, when PROJECT-ID is known, in that
   project. When two qualify the greatest id wins (ids lead with their
   creation time, so the newest plan), whatever order the store answered
   them in. nil when none does."
  [card-id project-id plans]
  (let [tag (str plan-status/task-prefix card-id)]
    (->> plans
         (filter #(and (map? %) (plan-entry? %)
                       (some (fn [t] (= tag (str t))) (:tags %))
                       (or (nil? project-id) (nil? (:project-id %))
                           (= project-id (:project-id %)))))
         (sort-by (comp str :id) #(compare %2 %1))
         first)))

(defn- kanban-card?
  "True when TASK, as the kanban port answered it, is a kanban card: tagged
   `kanban` when it carries tags, else with a non-blank title. A memory id
   that is not a card (a decision, a plan, a note) is neither."
  [task]
  (boolean (if (seq (:tags task))
             (some #(= "kanban" (str %)) (:tags task))
             (not (str/blank? (str (:title task)))))))

(defn card-refusal
  "The refusal a spawn on card CARD-ID answers when it has no card brief, as
   data: never a nil brief. REASON is card-unreadable (the default: no such
   entry, the store failed or did not answer in time) or not-a-card (the id
   names a memory entry that is not a kanban card)."
  ([card-id why] (card-refusal card-id why "card-unreadable"))
  ([card-id why reason]
   {:success  false
    :refused  true
    :reason   reason
    :card     card-id
    :message  (if (= "not-a-card" reason)
                (str "Spawn refused: " card-id " is not a kanban card (" why "), "
                     "so the ling would start with no brief. Pass the id of a kanban card "
                     "(`project kanban get task_id=" card-id "` shows what this id is), or pass task.")
                (str "Spawn refused: kanban card " card-id " cannot be read (" why "), "
                     "so the ling would start with no brief. Check the id with "
                     "`project kanban get task_id=" card-id "`, or pass task."))}))

(def ^:private CardRefusal
  [:map [:success [:= false]] [:refused [:= true]] [:reason :string]
   [:card :any] [:message :string]])

(m/=> card-refusal [:function
                    [:=> [:cat :any :string] CardRefusal]
                    [:=> [:cat :any :string [:enum "card-unreadable" "not-a-card"]] CardRefusal]])

(defn- start-read
  "THUNK on another thread, its throw read as nil."
  [thunk]
  (future (swallow/attempt (thunk))))

(defn- await-read
  "The value of READ (a `start-read` future) when it answers before DEADLINE
   (a System/nanoTime instant), else ::late, and READ is cancelled."
  [deadline read]
  (let [left (max 0 (quot (- deadline (System/nanoTime)) 1000000))
        v    (deref read left ::late)]
    (when (= ::late v) (future-cancel read))
    v))

(defn default-card-brief
  "Core's :spawn/card-brief: {:brief text} for card CARD-ID read through the
   kanban port, rendered by hive-mcp.tools.kanban.card-brief/render with the
   ids it links in the KG and, when the card's own plan (the plan tagged
   plan-task:<CARD-ID> in the card's project) has one, that plan's 'Rules for
   every card' section.

   Every read shares one deadline, `*brief-deadline-ms*`. {:refused map} when
   the card cannot be read in time, does not exist, or the id is not a kanban
   card; nothing is spawned, claimed or stamped then. A link or plan read
   that fails only drops the links or the rules; one still running at the
   deadline is left out, and the brief names what was left out."
  [card-id _params]
  (let [budget   (long *brief-deadline-ms*)
        deadline (+ (System/nanoTime) (* 1000000 budget))
        card     (await-read deadline (start-read #(kanban-port/get-task card-id)))]
    (cond
      (= ::late card)
      {:refused (card-refusal card-id (str "the kanban store did not answer within " budget " ms"))}

      (not (and (map? card) (:id card) (not (contains? card :error))))
      {:refused (card-refusal card-id "no such card, or the kanban store is unreachable")}

      (not (kanban-card? card))
      {:refused (card-refusal card-id "it is a memory entry of another kind" "not-a-card")}

      :else
      (let [project (kt/extract-project-id-from-tags card)
            edges-r (start-read #(vec (*card-edges* card-id)))
            plans-r (start-read #(vec (*card-plans* card-id project)))
            edges   (await-read deadline edges-r)
            plans   (await-read deadline plans-r)
            plan    (when (sequential? plans) (card-plan card-id project plans))
            omitted (cond-> []
                      (= ::late edges) (conj "linked memories")
                      (= ::late plans) (conj "plan rules"))]
        {:brief (card-brief/render
                 card
                 (cond-> {:linked  (:linked (card-links card-id (if (sequential? edges) edges [])))
                          :plan-id (:id plan)
                          :rules   (card-brief/rules-section (:content plan))}
                   (seq omitted) (assoc :omitted omitted)))}))))

(m/=> default-card-brief [:=> [:cat :any :any]
                          [:or [:map [:brief :string]] [:map [:refused :map]]]])

(defn card-brief
  "The card brief of a spawn on CARD-ID: the :spawn/card-brief extension when
   registered, else `default-card-brief`. {:brief s} or {:refused map}; an
   extension that throws or answers anything else is a refusal."
  [card-id params]
  (let [f   (or (ext/get-extension :spawn/card-brief) default-card-brief)
        out (try (f card-id params) (catch Throwable t {:error (ex-message t)}))]
    (cond
      (and (map? out) (string? (:brief out)) (not (str/blank? (:brief out)))) out
      (and (map? out) (map? (:refused out))) out
      :else {:refused (card-refusal card-id (str "the card brief provider answered "
                                                 (pr-str (if (map? out) (or (:error out) out) out))))})))

(m/=> card-brief [:=> [:cat :any :any] [:or [:map [:brief :string]] [:map [:refused :map]]]])


(defn card-of-record-line
  "The line a task given WITH a card gains: the card stays the brief of record."
  [card-id]
  (str "Card " card-id " is the brief of record."))

(m/=> card-of-record-line [:=> [:cat :any] :string])

(defn resolve-brief
  "The brief a spawn carries and where it came from.
   - task or prompt (`spawn-brief`) with no card: that text, :source :task.
   - task or prompt WITH kanban_task_id: the text plus one line naming the
     card as the brief of record, :source :task.
   - neither, with kanban_task_id and no resume: the card brief, :source :card,
     or {:refused map} when the card cannot be read.
   - neither, with a resume: the resume line (the run carries its brief).
   - nothing: {:brief nil}.
   RESUME? is whether the request resumes a chat-point run."
  [params resume?]
  (let [t    (spawn-brief params)
        card (let [c (:kanban_task_id params)] (when-not (str/blank? (str c)) (str c)))]
    (cond
      (and t card) {:brief (str t "\n\n" (card-of-record-line card)) :source :task}
      t            {:brief t :source :task}
      resume?      {:brief "Continue the resumed run from where it stopped." :source :resume}
      card         (let [{:keys [brief refused]} (card-brief card params)]
                     (if refused {:refused refused} {:brief brief :source :card}))
      :else        {:brief nil})))

(m/=> resolve-brief [:=> [:cat [:maybe :map] :any]
                     [:or [:map [:brief [:maybe :string]] [:source {:optional true} :keyword]]
                      [:map [:refused :map]]]])

(defn- resume-with-task
  "Pure: the loop opts of a spawn whose task reaches the run it resumes. The
   backend reads a new order for a resumed run from the resume's own :prompt
   only, so BRIEF (its SOURCE is :task) becomes that prompt when the resume
   carries none. A resume prompt that differs from TASK, the caller's own
   text, is kept, and :unsent-task? says the task is not in the conversation.
   {:loop-params map :unsent-task? bool}."
  [loop-params {:keys [brief source task]}]
  (let [prompt (get-in loop-params [:resume :prompt])]
    (cond
      (not (and (:resume loop-params) (= :task source)))
      {:loop-params loop-params :unsent-task? false}

      (str/blank? prompt)
      {:loop-params (assoc-in loop-params [:resume :prompt] brief) :unsent-task? false}

      :else
      {:loop-params loop-params :unsent-task? (not= prompt task)})))

(def ^:dynamic *grant-domain*
  "0-arg port: the grant domain fns (hive-mcp.agent.grant/domain), or nil
   when the hive-agent addon is not loaded. Rebound by tests."
  grant/domain)

(def ^:dynamic *get-slave*
  "1-arg port: registry row for a slave id. Rebound by tests."
  (fn [id] (queries/get-slave id)))

(defn spawn-grant
  "The grant decision for a spawn ASKED-BY its `spawner` that names `parent`
   and asks for `requested` (the raw `grant` param, nil = share), over this
   namespace's ports: see `hive-mcp.agent.grant/spawn-decision`.
   {:grant wire-or-nil :depth n} or {:refused msg}.

   A restricted ling naming a coordinator as `parent` used to get an
   unrestricted child; `parent` now decides only when no caller is known (an
   internal spawn, or a coordinator lane with no session). The 2-arity is that
   case. With no grant on the lineage and none requested, nothing changes:
   {:grant nil}."
  ([parent requested] (spawn-grant nil parent requested))
  ([asked-by parent requested]
   (grant/spawn-decision *get-slave* *grant-domain* asked-by parent requested)))

(def ^:dynamic *ling-parked?*
  "1-arg port: does a run of that ling id wait in the await registry? Rebound by
   tests."
  (fn [ling-name]
    (when-let [reg (await-registry/current-registry)]
      (boolean (some #(and (await-domain/live? %) (= ling-name (get-in % [:owner :ling-id])))
                     (await-registry/awaiters reg))))))

(defn- at-work?
  "Does the ling `ling-name` run, or wait for a wake of its own? A row that carries
   no :slave/spawned-at is that of a ling its backend never started."
  [ling-name]
  (let [row (*get-slave* ling-name)]
    (boolean (or (and (:slave/spawned-at row)
                      (claim/holder-live? ling-name {:get-slave (constantly row)}))
                 (*ling-parked?* ling-name)))))

(defn- card-holder
  "The owner that card `task-id` names, or nil."
  [task-id]
  (some-> (kanban-facade/get-entry-by-id task-id) kt/entry-content claim/claim-of :owner))

(defn- take-over-card!
  "The answer of a transfer of card `task-id` to `ling-name`, or nil when it is
   not one to take over. It is when a wake starts `ling-name` right now and the
   card is held by the run that it continues, or by an earlier attempt of the same
   wake. An earlier attempt whose ling is at work (`at-work?`) keeps the card, and
   the answer is a refusal."
  [task-id ling-name]
  (when (wake-gate/starting? ling-name)
    (let [holder (card-holder task-id)
          retry? (lineage/retries? ling-name holder)]
      (cond
        (and retry? (at-work? holder))
        {:error :kanban/claim-refused :holder holder
         :message (claim/refusal-message task-id {:holder holder})}

        (or retry? (lineage/succeeds? ling-name holder))
        ((requiring-resolve 'hive-mcp.tools.kanban.handover/dispatch-transfer!)
         {:task-id task-id :expected-owner holder :new-owner ling-name})))))

(defn kanban-claim-refusal
  "Claim card `kanban-task-id` for the spawner before the ling starts, and
   answer the refusal text when another live owner holds it, else nil. The
   claim owner is the spawn's `parent` lineage: the explicit parent when
   given, else the caller (`effective-parent`), so the coordinator that spawns
   holds the card and its ling works under that claim. The real caller travels
   beside it as `:_caller_id`, so the agent that took the card is on record as
   a holder even when `parent` names another agent. `steal_claim` true
   takes the card over. A card held by the parked run that a wake continues with
   this spawn goes to the new ling, dead or alive as that run may look
   (`take-over-card!`). A claim the card-triple
   guard refuses (requires not met) refuses the spawn with the guard's reason. No
   card, no owner, or a claim that cannot be checked (store down, unknown card)
   never blocks a spawn."
  [{:keys [kanban_task_id steal_claim name] :as params}]
  (when-not (str/blank? (str kanban_task_id))
    (when-let [owner (effective-parent params)]
      (let [res (try (or (take-over-card! kanban_task_id name)
                         ((requiring-resolve 'hive-mcp.tools.kanban.events/dispatch-claim!)
                          {:task-id kanban_task_id :owner owner
                           :_caller_id (request-caller params)
                           :steal-claim? (contains? #{true "true"} steal_claim)}))
                     (catch Throwable e
                       (log/debug "kanban claim on spawn failed (non-fatal):" (ex-message e))
                       nil))]
        (when (#{:kanban/claim-refused :kanban/triple-refused :kanban/handover-refused} (:error res))
          (:message res))))))

(m/=> kanban-claim-refusal [:=> [:cat [:maybe :map]] [:maybe :string]])

(defn- shout-tier-transition!
  "Notify port of tier routing: one hivemind shout per chain transition."
  [{:keys [event tier route skipped]}]
  (when-let [shout! (requiring-resolve 'hive-mcp.hivemind.core/shout!)]
    (shout! "coordinator" :progress
            {:task "tier-route"
             :message (str "tier " (clojure.core/name tier)
                           (if (= event :fell-through)
                             (str " fell through to its last route " route ": "
                                  (str/join ", " (map #(str (:route %) " " (clojure.core/name (:reason %)))
                                                      skipped)))
                             (str " recovered: now on " route)))})))

(def ^:dynamic *tier-chooser*
  "Port: (fn [tier]) -> tier-route Choice for a spawn's economy tier.
   Rebound by tests."
  (fn [tier] (tier-route/choose! tier {:notify shout-tier-transition!})))

(defn tier-model
  "The model a spawn of WORKER-TIER runs, and the tier routing behind it.
   cheap always takes its chain's route (a requested model is ignored);
   frontier keeps a requested model, else takes its chain's route; no tier
   keeps the request. CHOOSE is the `*tier-chooser*` port. Answers
   {:model m :tier-route choice-or-nil}; throws when the chain has no usable
   route."
  [worker-tier model choose]
  (if (or (nil? worker-tier) (and (= :frontier worker-tier) (not (str/blank? model))))
    {:model model :tier-route nil}
    (let [choice (choose worker-tier)]
      (when-not (:route choice)
        (throw (ex-info (str "tier " (clojure.core/name worker-tier)
                             " has no usable route: "
                             (str/join "; " (map #(str (:route %) " " (clojure.core/name (:reason %)))
                                                 (:skipped choice))))
                        {:tier worker-tier :skipped (:skipped choice)})))
      {:model (:route choice) :tier-route choice})))

(m/=> tier-model
  [:=> [:cat [:maybe :keyword] [:maybe :string] ifn?]
   [:map [:model [:maybe :string]] [:tier-route [:maybe :map]]]])

(defn- route-request
  "The route the spawn-route slot answers for REQUEST, or a thrown ex-info
   carrying the slot's refusal map under :spawn/refusal. REQUEST names
   :provider and :model as the caller typed them, plus :agent-type and
   :spawn-mode. Core interprets no vendor: it hands the raw strings to the
   installed ISpawnRouter and forwards whatever it answers. With no router
   installed the Noop passes the request through untouched, so a host with no
   agent backend spawns exactly as before."
  [request]
  (let [res (spawn-route/route-spawn request)]
    (if (:ok res)
      (:ok res)
      (throw (ex-info (or (:message res) "spawn route refused")
                      {:spawn/refusal res})))))

(defn- spawn-request-context
  "Collect the request-derived values of a spawn, in their original read order."
  [{:keys [type name cwd presets model provider tier token_budget project_id] :as params}]
  (let [agent-type (keyword type)
        parent (effective-parent params)
        {child-grant :grant grant-refusal :refused child-depth :depth}
        (spawn-grant (spawner params) parent (:grant params))]
    (when-let [refusal (or grant-refusal (grant/name-refusal name))]
      (throw (ex-info refusal {:grant/refused true})))
    (let [worker-tier (normalize-tier tier)
          token-budget (normalize-token-budget token_budget)
          loop-params (loop-opts params)
          {brief :brief brief-source :source card-refused :refused}
          (resolve-brief params (some? (:resume loop-params)))
          _ (when card-refused
              (throw (ex-info (:message card-refused) {:spawn/refusal card-refused})))
          {:keys [loop-params unsent-task?]}
          (resume-with-task loop-params {:brief brief :source brief-source
                                         :task (spawn-brief params)})
          {tier-model-id :model tier-choice :tier-route}
          (tier-model worker-tier model *tier-chooser*)
          routed (route-request {:provider (if tier-choice nil provider)
                                 :model tier-model-id
                                 :agent-type agent-type
                                 :spawn-mode (:spawn_mode params)})
          seed-model (:model routed)
          seed-provider (:provider routed)
          substrate (:substrate routed)
          requested-model (when (and (:requested-model? routed)
                                     (not (str/blank? tier-model-id)))
                            tier-model-id)
          available-models (:available-models? routed)
          agent-id (or name (helpers/generate-agent-id agent-type))
          effective-project-id (resolve-project-scope project_id cwd parent)]
      {:params params :agent-type agent-type :parent parent
       :requested-model requested-model :available-models available-models
       :substrate substrate
       :child-grant child-grant :child-depth child-depth :worker-tier worker-tier
       :token-budget token-budget :loop-params loop-params :brief brief
       :effort (:effort loop-params)
       :brief-source brief-source :unsent-task? unsent-task?
       :tier-route tier-choice
       :seed-model seed-model :seed-provider seed-provider :agent-id agent-id
       :presets presets :cwd cwd :project-id effective-project-id})))

(defn- normalize-preset-names
  [presets]
  (cond
    (nil? presets) []
    (string? presets) [presets]
    (sequential? presets) (vec presets)
    :else [presets]))

(defn- normalize-agent-definitions
  [agents]
  (when (map? agents)
    (reduce-kv
     (fn [m agent-name agent-spec]
       (assoc m (clojure.core/name agent-name)
              (if (map? agent-spec)
                (reduce-kv (fn [m2 k v] (assoc m2 (keyword k) v)) {} agent-spec)
                agent-spec)))
     {} agents)))

(defn- normalize-verbosity
  [verbose]
  (if (string? verbose) (= "true" verbose) (boolean verbose)))

(defn accepted-modes
  "Every spawn_mode a request may name: the MCP modes plus every backend name
   a spawn reports (each registered headless backend), so a backend read off
   a spawn answer can be passed back (feedback 2026-12-15 item 8)."
  []
  (vec (sort (into (set (spawn-registry/mcp-enum))
                   (map clojure.core/name)
                   (headless-registry/registered-headless)))))

(m/=> accepted-modes [:=> [:cat] [:vector :string]])

(defn accepted-mode?
  "True when MODE (keyword) is a spawn mode or a registered backend name."
  [mode]
  (or (spawn-registry/valid-mode? mode)
      (contains? (headless-registry/registered-headless) mode)))

(m/=> accepted-mode? [:=> [:cat :keyword] :boolean])

(defn- choose-spawn-mode
  "Resolve and validate the requested spawn mode, retaining chain logging.
   Answers the resolve-spawn-mode map {:mode :resolved-by :skipped}."
  [requested]
  (let [chosen-mode (resolve-spawn-mode requested *editor-reachable?*)
        effective-spawn-mode (:mode chosen-mode)]
    (when (seq (:skipped chosen-mode))
      (log/info "Spawn mode chosen through the :spawn chain"
                (select-keys chosen-mode [:mode :resolved-by :skipped])))
    (when-not (accepted-mode? effective-spawn-mode)
      (throw (ex-info (str "spawn_mode must be one of: " (pr-str (accepted-modes)))
                      {:spawn-mode requested})))
    chosen-mode))

(defn provider-backend
  "The concrete headless backend MODE runs on for a spawn whose route names
   PROVIDER, and the rule that decided it: {:backend kw :rule str}. Only an
   ABSTRACT :headless mode is resolved here, by the providers each backend
   declares (headless-registry/backend-for-provider); any other mode is
   returned as named. Throws a :spawn/refusal when no registered backend
   declares the provider."
  [mode provider]
  (if (and (= :headless mode) provider)
    (let [{:keys [backend rule]} (headless-registry/backend-for-provider (keyword provider))]
      (when-not backend
        (throw (ex-info rule {:spawn/refusal {:error :spawn/provider-not-served
                                              :provider provider
                                              :message (str rule "; pick another model")}})))
      {:backend backend :rule rule})
    {:backend mode :rule nil}))

(m/=> provider-backend [:=> [:cat :any :any]
                       [:map [:backend :any] [:rule [:maybe :string]]]])

(defn- ling-runtime-options
  [opts {:keys [params loop-params token-budget]}]
  (let [{:keys [max_budget_usd kg_compress verbose sliding_window_size]} params]
    (cond-> opts
      max_budget_usd (assoc :max-budget-usd max_budget_usd)
      (some? kg_compress) (assoc :kg-compress? kg_compress)
      (some? verbose) (assoc :verbose? (normalize-verbosity verbose))
      (seq loop-params) (merge loop-params)
      token-budget (assoc :token-budget token-budget)
      sliding_window_size (assoc :sliding-window-size sliding_window_size))))

(defn- ling-construction-options
  [{:keys [params seed-model seed-provider substrate requested-model available-models] :as context}
   {:keys [mode presets agents]}]
  (let [{:keys [cwd project-id]} context
        base (cond-> {:cwd cwd
                      :presets presets
                      :project-id project-id
                      :spawn-mode mode
                      :model seed-model
                      :provider seed-provider}
               substrate (assoc :substrate substrate)
               requested-model (assoc :requested-model requested-model)
               (seq available-models) (assoc :available-models available-models)
               agents (assoc :agents agents)
               (some? (:sandbox params))
               (assoc :sandbox (normalize-sandbox (:sandbox params))))]
    (ling-runtime-options base context)))

(defn resume-task-id
  "The task id a resumed run serves, in the host's dispatch shape
   task-<NOW>-<first 8 of AGENT-ID>, or nil when the spawn is no resume or has
   no brief. A resume given no task still starts on the resume brief, but its
   caller was never told an id to collect it by; the backend adopts a :task-id
   given in the spawn opts as the run's task id, so the id minted here is the
   one the spawn answer hands back to `agent collect`. Pure: the caller
   supplies the clock."
  [resume brief agent-id now]
  (when (and (some? resume) (not (str/blank? (str brief))))
    (let [id (str agent-id)]
      (str "task-" now "-" (subs id 0 (min 8 (count id)))))))

(m/=> resume-task-id [:=> [:cat :any :any :any :int] [:maybe :string]])

(defn- prepare-ling!
  "Promote the collected request into a ling and its construction options."
  [{:keys [params agent-id loop-params] :as context}]
  (let [{:keys [presets spawn_mode agents]} params
        presets-vec (normalize-preset-names presets)
        chosen (choose-spawn-mode spawn_mode)
        {mode :backend backend-rule :rule} (provider-backend (:mode chosen)
                                                             (:seed-provider context))
        normalized-agents (normalize-agent-definitions agents)
        construction {:mode mode :presets presets-vec :agents normalized-agents}
        ling-agent (ling/->ling agent-id (ling-construction-options context construction))
        run-id (spawn-impl/card-chat-run-id
                (:kanban_task_id params) (:chat-run-id ling-agent)
                (headless-registry/headless-capabilities (:spawn-mode ling-agent))
                spawn-impl/new-chat-run-id)
        ling-agent (cond-> ling-agent run-id (assoc :chat-run-id run-id))
        task-id (resume-task-id (:resume loop-params) (:brief context) agent-id
                                (System/currentTimeMillis))]
    (cond-> (assoc context :ling-agent ling-agent :mode (:spawn-mode ling-agent)
                   :presets-vec presets-vec
                   :requested-mode (some-> spawn_mode clojure.core/name)
                   :mode-choice (assoc (select-keys chosen [:resolved-by :skipped])
                                       :backend-rule backend-rule))
      run-id (assoc :run-id run-id)
      task-id (assoc :task-id task-id))))

(defn- ensure-ling-preflight!
  [{:keys [mode loop-params]}]
  (when-let [refusal (chat-point-refusal mode loop-params
                                         (headless-registry/headless-capabilities mode))]
    (throw (ex-info refusal {:spawn-mode mode})))
  (when-let [refusal (effort-refusal mode loop-params
                                     (headless-registry/headless-capabilities mode))]
    (throw (ex-info refusal {:spawn-mode mode :error :reasoning/effort-unsupported
                             :effort (:effort loop-params)})))
  (when-let [refusal (editor-preflight-refusal mode *editor-reachable?*)]
    (throw (ex-info refusal {:spawn-mode mode :fallback "headless"}))))

(defn- seed-spawn-options
  [{:keys [params parent child-depth child-grant brief mode task-id
           seed-model seed-provider substrate requested-model available-models]}]
  (let [{:keys [kanban_task_id max_budget_usd]} params]
    (cond-> {:task brief
             :parent parent
             :depth child-depth
             :spawned-by (spawner params)
             :kanban-task-id kanban_task_id
             :spawn-mode mode
             :model seed-model
             :provider seed-provider
             :spawn/request params}
      substrate (assoc :substrate substrate)
      requested-model (assoc :requested-model requested-model)
      (seq available-models) (assoc :available-models available-models)
      max_budget_usd (assoc :max-budget-usd max_budget_usd)
      task-id (assoc :task-id task-id)
      child-grant (assoc :grant child-grant)
      ;; decided here, so the row can say so when its spawner's row is gone
      (nil? child-grant) (assoc :unrestricted? true))))

(defn- route-spawn!
  "Route exactly once, then preflight the provider that will actually run."
  [{:keys [params ling-agent] :as context}]
  (let [routed-opts (spawn-impl/route-spawn-opts (seed-spawn-options context) ling-agent)
        routed-provider (:provider routed-opts)]
    (when-let [err (backend-provider-refusal (:spawn-mode ling-agent) routed-provider)]
      (throw (ex-info (:message err) {:spawn/refusal err})))
    (admission/admit! (admission/route-of ling-agent routed-opts))
    (when-let [err (provider-preflight-refusal (:spawn-mode ling-agent) routed-provider)]
      ;; an MCP error (isError), as before; the message is the router's own
      ;; sentence ('provider X has no key (secret :x-api-key); ...') plus its fix
      (throw (ex-info (credential-message routed-provider err)
                      (assoc err :provider (clojure.core/name routed-provider)))))
    (when-let [refusal (kanban-claim-refusal params)]
      (throw (ex-info refusal {:kanban/claim-refused (:kanban_task_id params)})))
    (assoc context :routed-opts routed-opts :choice (:router/choice routed-opts)
           :routed-model (:model routed-opts) :routed-provider routed-provider)))

(defn- prepare-spawn!
  [{:keys [agent-type] :as context}]
  (case agent-type
    :ling (let [prepared (prepare-ling! context)]
            (ensure-ling-preflight! prepared)
            (route-spawn! prepared))))

(defn admission-verdict
  "The model-matrix admission verdict for a planned spawn ROUTE, as data.
   ROUTE is what a real spawn hands admission (`admission/route-of` over the
   ling and its routed opts), and the verdict comes from the same
   `admission/admission-refusal` a real spawn calls at `route-spawn!`, through
   the `admission/ext-key` extension hive-guard registers its model matrix
   under (card 20261215161830-1fb55723), so dry_run judges exactly what a real
   spawn is judged by. With none registered the verdict is
   {:admitted? true :checked? false}, never a silent pass reported as
   checked."
  [route]
  (if-let [admit (ext/get-extension admission/ext-key)]
    (if-let [refusal (admission/admission-refusal route admit)]
      {:admitted? false :checked? true :refusal refusal}
      {:admitted? true :checked? true})
    {:admitted? true :checked? false
     :note (str "no " admission/ext-key " check is registered (card 20261215161830-1fb55723)")}))

(m/=> admission-verdict [:=> [:cat :map] :map])

(defn- model-rule
  "Which rule decided the model of a planned spawn."
  [{:keys [params tier-route worker-tier]}]
  (cond
    tier-route (str "tier " (clojure.core/name worker-tier) " route chain (config tier-route) chose "
                    (:route tier-route))
    (not (str/blank? (str (:model params)))) "the request's model, resolved by the spawn-route slot"
    :else (str "no model named: the spawn-route slot's default request "
               "(config.edn [:agent-defaults :ling], else the backend's default vendor)")))

(defn- provider-rule
  [{:keys [params choice]}]
  (cond
    choice (str "router pool " (:pool choice) " (" (some-> (:strategy choice) clojure.core/name) ")")
    (:provider params) "the request's provider, resolved by the spawn-route slot"
    :else "the vendor the model names, resolved by the spawn-route slot"))

(defn- preflight-verdicts
  "Every preflight a real spawn of the prepared CONTEXT would run, as data,
   without throwing and without side effects (no card claim, no process)."
  [{:keys [mode loop-params routed-provider]}]
  (let [caps (headless-registry/headless-capabilities mode)
        msgs (keep identity
                   [(chat-point-refusal mode loop-params caps)
                    (effort-refusal mode loop-params caps)
                    (editor-preflight-refusal mode *editor-reachable?*)])
        backend-err (backend-provider-refusal mode routed-provider)
        cred-err (provider-preflight-refusal mode routed-provider)
        refusals (cond-> (mapv (fn [m] {:message m}) msgs)
                   backend-err (conj backend-err)
                   cred-err (conj (assoc cred-err :message (credential-message routed-provider cred-err))))]
    {:ok? (empty? refusals) :refusals refusals}))

(defn- brief-warning
  "What the answer of a spawn, planned or real, warns about its brief; nil when
   the ling reads it. The backend decides which of two texts a resumed run
   reads, by what that run recorded, so the words name both cases."
  [{:keys [brief unsent-task?]}]
  (cond
    unsent-task? (str "task and resume.prompt are different texts and the ling reads only one: "
                      "resume.prompt, or task when the resumed run recorded no message. "
                      "Pass one of the two.")
    (nil? brief) (str "Spawned with no task: the ling has no brief "
                      "and will idle until `agent dispatch` sends one.")))

(defn- task-attached?
  "Whether the ling starts with the brief this spawn was given."
  [{:keys [brief unsent-task?]}]
  (and (some? brief) (not unsent-task?)))

(defn- dry-run-plan
  "The answer of a dry_run spawn: what a real spawn would run and why, plus
   the preflight and admission verdicts. Nothing is spawned or claimed."
  [{:keys [ling-agent] :as context}]
  (let [routed-opts (spawn-impl/route-spawn-opts (seed-spawn-options context) ling-agent)
        ctx (assoc context :routed-opts routed-opts :choice (:router/choice routed-opts)
                   :routed-model (:model routed-opts) :routed-provider (:provider routed-opts))
        {:keys [mode routed-provider routed-model effort worker-tier requested-mode mode-choice]} ctx
        preflight (preflight-verdicts ctx)
        admission (admission-verdict (admission/route-of ling-agent routed-opts))]
    (mcp-json
     (cond-> {:dry_run true :spawned false
              :would-spawn (and (:ok? preflight) (:admitted? admission))
              :requested-mode (or requested-mode "default")
              :backend mode
              :provider routed-provider :model routed-model
              :effort (or effort "backend default")
              :tier worker-tier
              :because {:backend (or (:backend-rule mode-choice)
                                     (case (:resolved-by mode-choice)
                                       :explicit "the request's spawn_mode"
                                       :primary "config.edn [:transports :spawn :chain], first mode"
                                       :fallback "config.edn [:transports :spawn :chain], first mode that can serve"
                                       "config.edn [:ling :default-spawn-mode]"))
                        :provider (provider-rule ctx)
                        :model (model-rule ctx)
                        :effort (if effort "the request's effort" "none requested: the backend's default")}
              :preflight preflight
              :admission admission
              :task-attached (task-attached? context)}
       (brief-warning context) (assoc :warning (brief-warning context))
       (seq (:skipped mode-choice)) (assoc :mode-skipped (:skipped mode-choice))
       (vessel-need mode) (assoc :vessel (vessel-need mode))))))

(defn dry-run?
  "True when spawn PARAMS ask for a plan only."
  [params]
  (contains? #{true "true"} (or (:dry_run params) (get params :dry-run))))

(m/=> dry-run? [:=> [:cat [:maybe :map]] :boolean])

(defn- spawn-at-boundary!
  [{:keys [ling-agent routed-opts params] :as context}]
  (when (wake-gate/called-off? (:name params))
    (throw (ex-info (str "The wait of the parked run was cancelled: " (:name params) " is not started.")
                    {:wake/called-off (:name params)})))
  (assoc context :slave-id (proto/spawn! ling-agent (dissoc routed-opts :spawn/request))))

(defn- log-spawned-ling!
  [{:keys [agent-id slave-id parent mode routed-provider routed-model choice
           seed-model seed-provider worker-tier token-budget params presets-vec
           project-id effort] :as context}]
  (log/info "Spawned ling" {:requested-id agent-id :slave-id slave-id :parent parent
                            :spawn-mode mode :provider routed-provider :model routed-model
                            :routed? (some? choice) :requested-model seed-model
                            :requested-provider seed-provider :tier worker-tier
                            :token-budget token-budget :task-attached (task-attached? context)
                            :cwd (:cwd params) :presets presets-vec :project-id project-id}))

(defn- pname [p] (cond (keyword? p) (clojure.core/name p) (some? p) (str p)))

(defn route-why
  "Pure: one sentence saying why a spawn runs PROVIDER:MODEL. TIER-ROUTE is
   the tier chain's choice (nil without a tier), CHOICE the router overlay's
   (nil when it had no opinion), REQUESTED the model the caller named."
  [{:keys [requested worker-tier tier-route choice provider model]}]
  (let [resolved (str (pname provider) ":" model)
        tier-txt (when worker-tier (str "tier " (clojure.core/name worker-tier)))]
    (cond
      choice
      (str (or tier-txt "the request") ": the router's " (pname (:pool choice))
           " pool (" (pname (:strategy choice)) ", work class " (pname (:work-class choice))
           ") chose " resolved)

      tier-route
      (str tier-txt ": "
           (case (:source tier-route)
             :config       (str "the configured chain " (pr-str (:path tier-route)))
             :ling-default (str "the ling default " (pr-str (:path tier-route)))
             :shipped      "the shipped chain (no [:ling :tiers] configured)"
             "its chain")
           " runs " resolved
           (when (seq (:skipped tier-route))
             (str ", after skipping " (str/join ", " (map :route (:skipped tier-route))))))

      (not (str/blank? requested))
      (str "requested model " requested " resolves to " resolved)

      :else
      (str "no model named: the backend default runs " resolved))))

(m/=> route-why [:=> [:cat :map] :string])

(defn- spawn-response
  [{:keys [slave-id parent mode routed-provider routed-model worker-tier choice
           seed-model seed-provider token-budget params presets-vec project-id
           child-grant run-id task-id brief-source tier-route effort
           requested-mode mode-choice] :as context}]
  (mcp-json
   (cond-> {:success true :agent-id slave-id :type :ling :parent parent
            :spawn-mode mode
            :requested-mode (or requested-mode "default")
            :backend mode
            :mode-resolved-by (:resolved-by mode-choice)
            :provider routed-provider :model routed-model
            :tier worker-tier :routed? (some? choice)
            ;; One name each: what the caller asked for, what runs, and why.
            :requested-model (let [m (:model params)] (when-not (str/blank? m) m))
            :requested-provider (pname (:provider params))
            :resolved (str (pname routed-provider) ":" routed-model)
            :why (route-why {:requested (:model params) :worker-tier worker-tier
                             :tier-route tier-route :choice choice
                             :provider routed-provider :model routed-model})
            :token-budget token-budget
            :task-attached (task-attached? context) :cwd (:cwd params) :presets presets-vec
            :project-id project-id}
     choice (assoc :router-choice (select-keys choice [:pool :strategy :work-class]))
     (seq (:skipped mode-choice)) (assoc :mode-skipped (:skipped mode-choice))
     (:backend-rule mode-choice) (assoc :backend-rule (:backend-rule mode-choice))
     (spawn-registry/requires-emacs? mode) (assoc :vessel (vessel-need mode))
     effort (assoc :effort effort)
     child-grant (assoc :grant child-grant)
     run-id (assoc :run-id run-id)
     task-id (assoc :task-id task-id)
     (:kanban_task_id params) (assoc :kanban-task-id (:kanban_task_id params))
     (= :card brief-source) (assoc :brief-source brief-source)
     tier-route (assoc :tier-route (cond-> (select-keys tier-route [:source :path :fell-through?])
                                     (seq (:skipped tier-route))
                                     (assoc :skipped (mapv #(select-keys % [:route :reason]) (:skipped tier-route)))))
     (brief-warning context) (assoc :warning (brief-warning context)))))

(defn- handle-spawn-request!
  [params]
  (let [agent-type (keyword (:type params))]
    (try
      (if (dry-run? params)
        (-> params spawn-request-context prepare-ling! dry-run-plan)
        (-> params spawn-request-context prepare-spawn! spawn-at-boundary!
            (doto log-spawned-ling!) spawn-response))
      (catch Exception e
        (if-let [refusal (:spawn/refusal (ex-data e))]
          (do (log/warn "Spawn refused" (dissoc refusal :message))
              (mcp-json refusal))
          (do (log/error "Failed to spawn agent" {:type agent-type :error (ex-message e)})
              (mcp-error (str "Failed to spawn " (clojure.core/name agent-type) ": "
                              (ex-message e)))))))))

(defn handle-spawn
  "Spawn a new ling agent.

   Defense-in-depth: denies spawn when called from a child ling process
   (HIVE_MCP_ROLE=child-ling). This prevents recursive agent spawning.

   The spawn's parent is `effective-parent`: the `parent` param when given,
   else the calling agent — so grandchild routing needs no priming.

   The initial brief is `spawn-brief`: `task`, else `prompt`. The response
   reports `:task-attached` and carries a `:warning` when the ling starts
   with no brief.

   The full request map rides on opts under :spawn/request for the
   :spawn/opts-overlay extension seam, and is stripped before planning."
  [params]
  (if (guards/child-ling?)
    (do
      (log/warn "Spawn denied: child ling attempted agent spawn"
                {:role (guards/get-role) :depth (guards/ling-depth)})
      (mcp-error (build-spawn-denied-message)))
    (if-let [refusal (some-> (heap-admission/hard-pressure
                              (or (ext/get-extension :agent/heap-probe)
                                  heap-admission/heap-probe))
                             heap-refusal)]
      (do
        (log/warn "Spawn refused: heap pressure" (dissoc refusal :message))
        (mcp-json refusal))
      (let [agent-type (keyword (:type params))]
        (if-not (and (agent-type-registry/valid-type? agent-type)
                     (agent-type-registry/spawnable? agent-type))
          (mcp-error (str "type must be one of: "
                          (pr-str (agent-type-registry/mcp-enum))))
          (handle-spawn-request! params))))))

;;; =============================================================================
;;; Contracts
;;; =============================================================================

(def SpawnParams
  "agent spawn params: an open map. Every key is validated (or defaulted) by
   the body, which answers an MCP error for a bad one, so all are optional."
  [:maybe [:map
           [:type {:optional true} [:maybe [:or :string :keyword]]]
           [:name {:optional true} [:maybe :string]]
           [:cwd {:optional true} [:maybe :string]]
           [:task {:optional true} [:maybe :string]]
           [:prompt {:optional true} [:maybe :string]]
           [:parent {:optional true} [:maybe :string]]
           [:_caller_id {:optional true} :any]]])

(def ResumeBackend
  "A valid resume request as the kebab map the headless backend reads."
  [:map
   [:run-id [:string {:min 1}]]
   [:at {:optional true} [:or [:map [:seq nat-int?]] [:map [:turn nat-int?]]]]
   [:prompt {:optional true} :string]])

(def LoopOpts
  "Ling loop opts read from a spawn request; absent keys omitted."
  [:map
   [:llm-retries {:optional true} nat-int?]
   [:resume {:optional true} ResumeBackend]
   [:chat-run-id {:optional true} [:string {:min 1}]]
   [:turn-budget {:optional true} :map]
   [:time-budget-ms {:optional true} pos-int?]
   [:effort {:optional true} [:maybe :keyword]]])

(def SpawnMode
  "A spawn mode keyword (open: addons register more), or nil."
  [:maybe :keyword])

(def GrantDecision
  "spawn-grant's answer: a grant (nil = share) or a refusal message."
  [:or
   [:map [:grant [:maybe :map]] [:depth {:optional true} :int]]
   [:map [:refused :string] [:depth {:optional true} :int]]])

(m/=> effective-parent [:=> [:cat SpawnParams] [:maybe :string]])

(m/=> caller-parent [:=> [:cat :any] [:maybe :string]])

;; Never nil: the empty string records "root-level", so a lineage reader can
;; tell a spawn whose spawner is known to be nobody from a row written before
;; :slave/spawned-by existed.
(m/=> spawner [:=> [:cat SpawnParams] :string])

(m/=> request-caller [:=> [:cat SpawnParams] [:maybe :string]])

(m/=> sandbox-decision [:=> [:cat :any] [:maybe [:or :boolean [:= :refused]]]])

(m/=> normalize-sandbox [:=> [:cat :any] [:maybe :boolean]])

(m/=> turn-budget-normalizer [:=> [:cat] [:maybe helpers/Port]])

(m/=> turn-budget-opt [:=> [:cat [:maybe helpers/Port] :any] [:maybe :map]])

(m/=> time-budget-opt [:=> [:cat :any] [:maybe pos-int?]])

(m/=> loop-opts
      [:function
       [:=> [:cat [:maybe :map]] LoopOpts]
       [:=> [:cat [:maybe :map] [:maybe helpers/Port]] LoopOpts]])

(m/=> normalize-resume [:=> [:cat :any] [:maybe ResumeBackend]])

(m/=> chat-point-refusal
      [:=> [:cat SpawnMode [:maybe :map] [:maybe [:set :keyword]]] [:maybe :string]])

(m/=> provider-preflight-refusal
      [:=> [:cat SpawnMode [:maybe :keyword]]
       [:maybe [:map [:error :keyword] [:message :string] [:fix :string]]]])

(m/=> editor-preflight-refusal [:=> [:cat SpawnMode helpers/Port] [:maybe :string]])

(m/=> resolve-spawn-mode
      [:=> [:cat [:maybe [:or :string :keyword]] helpers/Port]
       [:map [:mode :keyword] [:resolved-by [:enum :explicit :primary :fallback]]
        [:skipped [:vector :map]]]])

(m/=> spawn-brief [:=> [:cat SpawnParams] [:maybe :string]])

(m/=> spawn-grant
      [:function
       [:=> [:cat [:maybe :string] :any] GrantDecision]
       [:=> [:cat [:maybe :string] [:maybe :string] :any] GrantDecision]])

(m/=> handle-spawn [:=> [:cat SpawnParams] rb/McpResponse])
