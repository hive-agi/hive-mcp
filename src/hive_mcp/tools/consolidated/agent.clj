(ns hive-mcp.tools.consolidated.agent
  "Consolidated Agent CLI tool — thin facade over agent.* modules."
  (:require [hive-mcp.tools.cli :refer [make-cli-handler]]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.tools.agent.status :as status]
            [hive-mcp.tools.agent.dispatch :as dispatch]
            [hive-mcp.tools.agent.dag :as dag]
            [hive-mcp.tools.agent.lifecycle :as lifecycle]
            [hive-mcp.await.registry :as await-registry]
            [hive-mcp.agent.type-registry :as agent-type-registry]
            [hive-mcp.schema.tools :as schema]
            [taoensso.timbre :as log]
            [hive-mcp.dispatch.verbs :as verbs]
            [hive-mcp.batch.cli-adapter :as bca]
            [hive-mcp.tools.swarm.batch :as swarm-batch]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.tools.core :refer [mcp-error mcp-json]]
            [malli.core :as m]
            [hive-mcp.agent.ling.spawn :as ling-spawn]
            [hive-mcp.extensions.effort :as effort]
            [hive-spi.agent.spawn-route.registry :as spawn-route]
            [clojure.data.json :as json]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private deprecated-aliases
  {:list :status})

(def ^:private effort-property
  "The spawn `effort` inputSchema property: a string whose enum is the levels
   `hive-mcp.extensions.effort` answers at load, or an unenumerated string
   when none are registered."
  (cond-> {:type "string"
           :description (str "[spawn] Reasoning effort level for the ling's model requests "
                             "(the canonical levels the headless backend names). "
                             "An unknown level is refused at spawn, never silently dropped. "
                             "Reaches the backend's spawn ctx as :effort; a backend that "
                             "cannot carry it reports that it ignores it.")}
    (effort/enum) (assoc :enum (effort/enum))))

(defn- wrap-deprecated
  [alias-kw canonical-kw handler-fn]
  (fn [params]
    (log/warn (str "DEPRECATED: command '" (name alias-kw)
                   "' is deprecated, use '" (name canonical-kw) "' instead."))
    (handler-fn params)))

(def ^:private batch-spawn-handler
  "Batch spawn multiple agents in one call. Backed by the swarm `Batchable`
   runner (`hive-mcp.tools.swarm.batch/run-batch`) through
   `bca/cli-batch-handler`, which answers the same `{:results :summary}`
   envelope `make-batch-handler` did. Every op is forced to the `agent spawn`
   command, and the outer call's params are merged under each op."
  (bca/cli-batch-handler {:run-fn swarm-batch/run-batch
                          :cmd-kw :spawn
                          :tool-name "agent spawn"
                          :shared-params? true}))

(defn spawn-gate-refusal
  "The refusal the :agent/spawn-gate extension answers for VERB (:spawn or
   :batch-spawn) and PARAMS, or nil to proceed. The gate is the hive-agent
   addon's (unknown params, a 429-throttled subscription); core keeps no spawn
   policy of its own, so with no gate contributed every spawn proceeds."
  [verb params]
  (when-let [gate (ext/get-extension :agent/spawn-gate)]
    (gate verb params)))

(m/=> spawn-gate-refusal
      [:=> [:cat [:enum :spawn :batch-spawn] [:maybe :map]] [:maybe :string]])

(defn- payload-of
  "The JSON object in RESPONSE's text, or nil for an error or other text."
  [response]
  (when (and (not (:isError response)) (string? (:text response)))
    (let [payload (try (json/read-str (:text response)) (catch Exception _ nil))]
      (when (map? payload) payload))))

(m/=> payload-of [:=> [:cat :map] [:maybe :map]])

(defn with-preset-report
  "RESPONSE with REPORT (hive-mcp.presets.resolve/spawn-report: the preset
   names that resolved to nothing and the places searched) merged into its
   JSON payload. RESPONSE unchanged when REPORT is nil, when it is an error,
   or when its text is not a JSON object."
  [response report]
  (if-let [payload (when report (payload-of response))]
    (assoc response :text (json/write-str
                           (merge payload {"presets-missing" (:presets-missing report)
                                           "preset-dirs-searched" (:preset-dirs-searched report)})))
    response))

(m/=> with-preset-report [:=> [:cat :map [:maybe :map]] :map])

(defn- run-by-hand
  "The run that a spawn with PARAMS continues by hand at its tip, or nil: no
   resume, a malformed one, a fork (`resume.at`) or a dry run."
  [{:keys [resume] :as params}]
  (when (and resume (not (spawn/dry-run? params)))
    (let [{:keys [run-id at]} (try (spawn/normalize-resume resume)
                                   (catch Exception _refused-by-the-spawn nil))]
      (when-not at (not-empty run-id)))))

(m/=> run-by-hand [:=> [:cat :map] [:maybe :string]])

(defn end-parked-wait!
  "After a spawn that RESUMED a run by hand: end the wait that run was parked
   on (`await.registry/supersede!`) in the await registry REG, so its awaiter
   cannot start a second successor, and name the ended awaiters in RESPONSE as
   :superseded-awaiters. RESPONSE unchanged for a fork (`resume.at`), a dry
   run, a refused spawn, or a run nobody waits for."
  ([params response] (end-parked-wait! (await-registry/current-registry) params response))
  ([reg params response]
   (let [run-id  (when reg (run-by-hand params))
         payload (when run-id (payload-of response))
         ling    (when (true? (get payload "success")) (get payload "agent-id"))
         ended   (when ling (await-registry/supersede! reg run-id ling))]
     (if (seq ended)
       (assoc response :text (json/write-str (assoc payload "superseded-awaiters" ended)))
       response))))

(m/=> end-parked-wait! [:function
                        [:=> [:cat :map :map] :map]
                        [:=> [:cat [:maybe :map] :map :map] :map]])

(defn spawn-in-place-of-wake!
  "The answer of SPAWN! (0-arg, an MCP response) to a spawn with PARAMS. When they
   resume a run by hand, that run is reserved in the await registry REG (nil: none
   is up) from before the spawn until its answer: its wake waits, and is over when
   a ling started (`end-parked-wait!`). A run that a wake or another resume by hand
   is starting right now is refused, and SPAWN! is not called."
  [reg params spawn!]
  (let [run-id  (when reg (run-by-hand params))
        refused (when run-id (:refused (await-registry/reserve! reg run-id (:name params))))]
    (if refused
      (mcp-error (str refused " Nothing was spawned."))
      (try
        (end-parked-wait! reg params (spawn!))
        (finally
          (when run-id (await-registry/unreserve! reg run-id)))))))

(m/=> spawn-in-place-of-wake! [:=> [:cat [:maybe :map] :map ifn?] :map])

(defn handle-gated-spawn
  "`agent spawn`: refused with the gate's message, nothing spawned, when
   `spawn-gate-refusal` answers one; otherwise spawn/handle-spawn, in place of
   the wake of the run it resumes (`spawn-in-place-of-wake!`). A
   headless spawn that named a preset found nowhere answers
   :presets-missing and :preset-dirs-searched beside its usual keys."
  [params]
  (if-let [refusal (spawn-gate-refusal :spawn params)]
    (mcp-error refusal)
    (spawn-in-place-of-wake!
     (await-registry/current-registry) params
     (fn []
       (let [report (atom nil)
             response (binding [ling-spawn/*preset-report* report]
                        (spawn/handle-spawn params))]
         (with-preset-report response @report))))))

(m/=> handle-gated-spawn [:=> [:cat :map] hive-mcp.tools.core/McpResponse])

(defn batch-spawn-dry-run
  "`agent batch-spawn dry_run:true`: every operation is planned by the same
   path as `agent spawn dry_run:true` (backend, provider, model, effort, the
   rule behind each, preflight and admission verdicts), the outer params
   merged under each op, and nothing starts. An op's own dry_run:true inside a
   real batch is already honoured by spawn/handle-spawn."
  [{:keys [operations] :as params}]
  (let [shared (dissoc params :operations :parallel :command :dry_run :dry-run)
        plans (vec (map-indexed
                    (fn [i op]
                      (let [res (spawn/handle-spawn (assoc (merge shared (dissoc op :id :tool :depends_on :wave :command))
                                                           :dry_run true))
                            body (try (json/read-str (:text res) :key-fn keyword)
                                      (catch Exception _ {:error (:text res)}))]
                        (cond-> (assoc body :op (or (:id op) i))
                          (:isError res) (assoc :refused true))))
                    operations))]
    (mcp-json {:dry_run true :executed false :planned plans
               :would-spawn (every? :would-spawn plans)})))

(m/=> batch-spawn-dry-run [:=> [:cat :map] hive-mcp.tools.core/McpResponse])

(defn handle-gated-batch-spawn
  "`agent batch-spawn`: the gate judges the whole call, every operation
   included, before any of them spawns. dry_run:true plans every op and
   starts nothing (`batch-spawn-dry-run`)."
  [params]
  (if-let [refusal (spawn-gate-refusal :batch-spawn params)]
    (mcp-error refusal)
    (if (and (seq (:operations params)) (spawn/dry-run? params))
      (batch-spawn-dry-run params)
      (batch-spawn-handler params))))

(m/=> handle-gated-batch-spawn [:=> [:cat :map] hive-mcp.tools.core/McpResponse])

(def canonical-handlers
  "The `agent` verbs, stored as VARS so a reload of any agent.* module reaches
   this table (20260817195749-0d407e9c).

   The `:dag` value stays a LITERAL map with var-quoted leaves rather than
   becoming a var itself. Both spellings dispatch correctly now that the walker
   derefs, but a literal map is still `map?` to every OTHER reader of this tree
   — and this table is read by more than the walker.

   A verb root (hive-mcp.dispatch.verbs): `kill`, `kill-batch`, and `broadcast`
   have no core entry. The hive-agent addon contributes them under root `agent`;
   until it does they answer an error naming it.

   `spawn` and `batch-spawn` pass the :agent/spawn-gate extension first
   (`spawn-gate-refusal`)."
  ^{::verbs/root        "agent"
    ::verbs/provided-by {:kill "hive.agent" :kill-batch "hive.agent"
                         :broadcast "hive.agent"}}
  {:spawn       #'handle-gated-spawn
   :status      #'status/handle-status
   :digest      #'status/handle-digest
   :interrupt   #'lifecycle/handle-interrupt
   :batch-spawn #'handle-gated-batch-spawn
   :dispatch    #'dispatch/handle-dispatch
   :claims      #'lifecycle/handle-claims
   :collect     #'lifecycle/handle-collect
   :cleanup     #'lifecycle/handle-cleanup
   :dag         {:start    #'dag/handle-dag-start
                 :stop     #'dag/handle-dag-stop
                 :status   #'dag/handle-dag-status
                 :_handler #'dag/handle-dag-status}})

(def handlers
  (merge canonical-handlers
         (reduce-kv (fn [m alias-kw canonical-kw]
                      (assoc m alias-kw
                             (wrap-deprecated alias-kw canonical-kw
                                              (get canonical-handlers canonical-kw))))
                    {} deprecated-aliases)))

(def handle-agent
  (make-cli-handler #'handlers))

;; Re-exports for direct handler access (used by tests and internal callers)
(def handle-spawn #'spawn/handle-spawn)
(def handle-status #'status/handle-status)
(def handle-dispatch #'dispatch/handle-dispatch)
(def handle-claims #'lifecycle/handle-claims)
(def handle-collect #'lifecycle/handle-collect)
(def handle-broadcast #'lifecycle/handle-broadcast)
(def handle-cleanup #'lifecycle/handle-cleanup)
(def handle-list (get handlers :list))

(def ^:private neutral-model-description
  "The model help text shown when the installed spawn router documents none.
   Core names no vendor and no model family."
  "Model override for the ling, resolved by the agent backend from the model name (and any provider:model prefix). Omit to let the backend choose its default.")

(def ^:private neutral-provider-description
  "The provider help text shown when the installed spawn router documents none.
   Core names no vendor."
  "Explicit LLM provider, resolved by the agent backend. Usually unnecessary: the backend routes a provider from the model name.")

(defn param-docs
  "The model and provider help text the agent tool shows, asked of the
   installed spawn router through the hive-spi spawn-route slot
   (`hive-spi.agent.spawn-route.registry/param-docs`). With no router
   installed, or one that documents nothing, the neutral sentences stand, so
   core carries no vendor or model-family name in these descriptions. The
   slot resolves its adapter on every call, so a router installed by an addon
   documents these parameters without a core change."
  []
  (let [docs (spawn-route/param-docs)]
    {:model    (or (:model docs) neutral-model-description)
     :provider (or (:provider docs) neutral-provider-description)}))

(defn docs-tool-def
  "TOOL-DEF with its `model` and `provider` descriptions read through
   `param-docs` NOW. Pure apart from the slot read `param-docs` makes."
  [tool-def]
  (let [docs (param-docs)]
    (-> tool-def
        (assoc-in [:inputSchema :properties "model" :description] (:model docs))
        (assoc-in [:inputSchema :properties "provider" :description] (:provider docs)))))

(defn refreshable-tool-def
  "TOOL-DEF whose model and provider descriptions are re-read through
   `param-docs` on every read through `dispatch/current`, instead of being
   frozen to whatever the spawn-route slot answered when this namespace
   loaded.

   The slot is filled by an addon, which installs its router during its own
   initialize! — after this tool definition was built. Without the port the
   advertised `model` and `provider` descriptions stayed the neutral
   sentences for the life of the process, so the spawn tool never described
   the real routes to a new user. With it every surface refresh (tools/list,
   the server spec, the delegation registry) reads the current descriptions;
   an unchanged answer returns the same map, so `dispatch/current`'s walk
   stops at it."
  [tool-def]
  (let [last* (volatile! (docs-tool-def tool-def))]
    (with-meta @last*
      {:hive-mcp.dispatch.handler/refresh
       (fn []
         (let [td (docs-tool-def tool-def)]
           (if (= td @last*) @last* (do (vreset! last* td) td))))})))

(m/=> docs-tool-def [:=> [:cat :map] :map])

(m/=> refreshable-tool-def [:=> [:cat :map] :map])

(m/=> param-docs [:=> [:cat] [:map [:model :string] [:provider :string]]])

(def base-tool-def
  {:name "agent"
   :consolidated true
   :description "Unified agent operations: spawn (create ling), status (query agents), digest (compact per-agent progress roster — turn, last event, idle time — the PULL view now that shouts reach only the spawner; pass agent_id for just your own children, verbose for rendered text), kill (terminate), kill-batch (terminate multiple agents in one call; an id lands in :killed only once its run loop has exited, an id whose loop is still finishing its turn lands in :aborting and stays registered, so kill it again), batch-spawn (spawn multiple agents at once via operations array), dispatch (send task — also the way to STEER a running agent), interrupt (ends the ling's whole run, like kill but without unregistering it: it does NOT cancel one query or tool call and leave the ling alive to steer. A loop still inside a tool call reads :aborting; once the run has ended the ling no longer takes a dispatch. To steer a live ling use dispatch; to cancel one stuck call there is no verb, so interrupt then respawn), claims (file ownership), list (deprecated alias for status), collect (get task result; task_id, or agent_id alone for its latest task), broadcast (prompt only caller's children by default; scope=project or all explicitly expands recipients, response lists recipient-ids), cleanup (remove orphan agents after Emacs restart). Type: 'ling' (agentic worker). Nested: dag (start/stop/status DAGWave scheduler). Use command='help' to list all."
   :inputSchema {:type "object"
                 :properties {"command" {:type "string"
                                         :enum ["spawn" "status" "digest" "batch-spawn" "dispatch" "interrupt" "claims" "list" "collect" "broadcast" "cleanup" "dag start" "dag stop" "dag status" "help"]
                                         :description "Agent operation to perform"}
                              ;; spawn params
                              "type" {:type "string"
                                      :enum (agent-type-registry/mcp-enum)
                                      :description "Agent type to spawn (required for spawn)"}
                              "name" {:type "string"
                                      :description "Agent name/ID (auto-generated if not provided)"}
                              "cwd" {:type "string"
                                     :description "Working directory (required for spawn)"}
                              "presets" {:type "array"
                                         :items {:type "string"}
                                         :description "Preset names for ling (ling only)"}
                              "model" {:type "string"
                                       :description (:model (param-docs))}
                              "tier" {:type "string"
                                      :enum ["cheap" "frontier"]
                                      :description "[spawn] Economy role. cheap delegates model selection to configured ling defaults; frontier permits explicit model selection. Omit to preserve legacy direct-spawn behavior."}
                              "effort" effort-property
                              "token_budget" {:type "integer"
                                               :description "[spawn] Context-reconstruction token ceiling for this ling."}
                              "turn_budget" {:type "object"
                                             :properties {"initial"        {:type "integer" :description "First grant of turns (default 50)."}
                                                          "hard_cap"       {:type "integer" :description "Ceiling for policy/llm grants (default 4x initial). The vitals judge grows the lease past it, up to ceiling, while the run reads live."}
                                                          "ceiling"        {:type "integer" :description "Absolute turn limit even for a live run under the vitals judge (default 20x initial)."}
                                                          "max_extensions" {:type "integer" :description "How many grants may be recorded (default 3)."}
                                                          "judge"          {:type "string" :enum ["vitals" "policy" "llm" "hivemind"]
                                                                            :description "Who decides. vitals (default): read the run's vitals; grant a live one, send a stuck or unclear one to the parent hivemind (TURN BUDGET REQUEST ask; silence is a deny). policy: rule chain, denies unasked extensions. llm: a second agent reads the transcript tail. hivemind: always ask the parent coordinator."}
                                                          "judge_to"       {:type "array" :items {:type "string"}
                                                                            :description "Coordinator ids to ask, in order, instead of the parent (one id as a plain string is accepted too); an asked hivemind may defer to another (at most 4 hops)."}
                                                          "wrap_up"        {:type "boolean" :description "One tool-less report turn when finally exhausted (default true)."}
                                                          "judge_model"    {:type "string" :description "Model the llm judge uses (default: the router's default)."}}
                                             :description "[spawn] Turn lease for the ling (hive-agent headless backend). Also read: warn_pct, escalation_ladder, escalate_after, ask_timeout_ms. snake or kebab keys. Omitted = the backend default (50 turns, vitals judge). A vitals or hivemind judge routes request_turns to the parent (or judge_to) as an ask answered by `ss reply`."}
                              "time_budget_ms" {:type "integer"
                                                :description "[spawn] Wall-clock budget in ms for the ling's run (hive-agent headless backend), counted from the run's start. Once it passes, the run gets one tool-less wrap-up turn and ends with termination time-budget (announced truncated, collectable). Must be a positive integer; omitted, 0 or negative = no deadline."}
                              "provider" {:type "string"
                                          :description (:provider (param-docs))}
                              "task" {:type "string"
                                      :description "Initial task to dispatch on spawn (prompt is accepted as an alias). Without one the ling idles; the response then carries task-attached false and a warning."}
                              "dry_run" {:type "boolean"
                                         :description "[spawn, batch-spawn] Plan only: start no process and answer the backend, provider, model and effort the spawn would run, the config path or rule that decided each (because), the preflight verdict (provider served by the backend, provider credential, editor vessel, effort/chat-point support) and the model-matrix admission verdict."}
                              "spawn_mode" {:type "string"
                                            :enum (spawn/accepted-modes)
                                            :description "Spawn mode for lings: claude | vterm | headless, or any backend name a spawn answer reports under `backend` (e.g. the agent backend, claude-process), which can be passed back as is. The answer reports `requested-mode` and `backend` separately. Default when omitted: operator config.edn [:ling :default-spawn-mode], shipped 'headless' (OS subprocess, no Emacs required); 'claude'/'vterm' run the Claude Code TUI in an Emacs buffer and need a running Emacs daemon: spawn asks the daemon to answer first and refuses up front (naming the headless fallback) when it does not. For 'claude'/'vterm', success:true means Emacs was asked to open the session; the task is typed in only after the session reports ready, in the background, so confirm the ling started with `agent status` before relying on it. Headless mode captures stdout to ring buffer and supports stdin dispatch. NOTE: 'headless' is ABSTRACT — the concrete backend (:hive-agent, …) is resolved at spawn time via the headless-registry: operator override in ~/.config/hive-mcp/config.edn [:headless :default-backend] wins, otherwise priority-ranked addon-contributed backends are tried in registration order. The response's :spawn-mode reflects the resolved backend, not the requested 'headless' alias. To force a specific backend, pass spawn_mode directly (e.g. 'hive-agent') instead of 'headless'."}
                              "agents" {:type "object"
                                        :description "[spawn] Subagent definitions for SDK-style sessions. Map of agent-name to agent definition object. Each definition: {description: string, prompt: string, tools?: string[], model?: 'sonnet'|'opus'|'haiku'|'inherit'}. Only effective when the resolved headless backend supports subagent definitions. Ignored by other headless backends (e.g. :hive-agent)."}

                              "max_budget_usd" {:type "number"
                                                :description "[spawn] Maximum USD spend for this agent. When set, registers a budget guardrail hook that denies+interrupts tool calls when cumulative cost exceeds the limit. E.g. 2.0 = $2 max."}
                              "kg_compress" {:type "boolean", :description "[spawn] Enable per-turn KG-compression (default: FALSE since 2026-09-14, on measurement). Rewrites the whole message history into a KG-derived summary every turn. Measured on a 15-symbol documentation sweep, n=20 per arm, same setpoint and seeds: raw history passed 6/20, per-turn KG 0/20 (sign test p=0.031) while spending 2.4x the input tokens (+67k, 95% CI [+45k, +89k]). Weak models also plan-paralyze under it (qwen/qwen3.6-plus, z-ai/glm-5.1 loop on identical tool calls). Prefer context_strategy=epoch, which tied raw at n=20, if you want compression at all."}
                              "sliding_window_size" {:type "integer"
                                                     :description "[spawn] Number of recent raw conversation turns to keep in context alongside KG-compressed summaries. Default 5. Only effective when kg_compress=true. Larger = more coherent short-term recall, lower compression ratio. Planned: not yet implemented — reconstructor extension pending (kanban 20260415160150-4fd21a2a)."}
                              "verbose" {:type "boolean"
                                         :description "[spawn] When true, bb-ling lings shout the full per-turn LLM exchange (last request message + response, truncated) to hivemind piggyback. Default false — exchange is always persisted to the agent's transcript store (Datalevin) and queryable post-hoc via the `transcript` MCP tool (list/search)."}
                              "llm_retries" {:type "integer"
                                             :description "[spawn] Max bb-ling loop-level retries on transient LLM failures (rate-limit/overload/timeout). Default 3, exponential backoff."}
                              "resume" (assoc (schema/json-schema schema/ResumeParam)
                                              :description "[spawn] Chat-point headless backend (spawn_mode hive-agent, or headless resolving to it) only; refused elsewhere. Start from a recorded chat point instead of a blank history. {run_id} RESUMES the run at its tip (a fresh turn lease for the same work); {run_id, at:{seq|turn}} FORKS a new branch from that earlier point; prompt adds a message there, and a task given without it is that message. The child records its own run whose parent is that point. Unknown keys are rejected.")
                              "chat_run_id" {:type "string"
                                             :description "[spawn] Chat-point headless backend only; refused elsewhere. Explicit chat-point run id to record this ling's history under (default: generated). Reported back by collect as chat_point.run_id, which is what resume.run_id takes."}
                              "sandbox" {:type "boolean"
                                         :description "[spawn] Headless lings: run the ling's tools inside the host sandbox (bwrap). bash/grep/clojure_eval (cljw) run with no network, no host home, a clean environment and limits on time, memory and CPU; file tools stay below cwd; hive tools do what can be held to cwd: edit Clojure through carto, commit, push, land, memory, kanban, hivemind, web. Omitted = the host default ([:services :agent :sandbox] in config.edn), which is ON where bwrap works. So name a cwd, a worktree of its own for a ling that commits: a ling without one gets an empty folder, and the home directory is refused. false opts out, for a ling that needs the host: a JVM test suite, network from a command, spawning lings, several repositories."}
                              "grant" {:type "object"
                                       :description "[spawn] Limit the child to a SUBSET of your own grant. Omit to share your grant unchanged. Keys (each optional; an omitted key is shared): tools (array of \"tool\" or \"tool:command\", or \"all\"), memory_read, memory_write, seal_kids, enclaves (arrays of names, or \"all\"), may_spawn (boolean), max_depth (lineage depth ceiling, coordinator = 0), budget_usd (number). A request wider than your grant is refused with a denial naming what was wider. The effective grant is returned in the response and in agent status."}
                              ;; common params
                              "agent_id" {:type "string"
                                          :description "Agent ID for status/kill/dispatch/claims/interrupt. For interrupt it names the ling whose whole run is ended (not just its current query)."}
                              "agent_ids" {:type "array"
                                           :items {:type "string"}
                                           :description "Array of agent IDs for kill-batch"}
                              ;; batch-spawn params
                              "operations" {:type "array"
                                            :items {:type "object"}
                                            :description "Array of spawn parameter objects for batch-spawn. Each object: {type, name, cwd, presets, model, effort, task, spawn_mode, parent, kanban_task_id, llm_retries, resume, chat_run_id, token_budget, turn_budget, time_budget_ms}"}
                              "parallel" {:type "boolean"
                                          :description "Run batch operations in parallel (default: false)"}
                              "project_id" {:type "string"
                                            :description "Project ID filter for status"}
                              ;; dispatch params
                              "prompt" {:type "string"
                                        :description "Task prompt for dispatch or broadcast. On spawn, an alias of task (they must agree when both are given)."}
                              "files" {:type "array"
                                       :items {:type "string"}
                                       :description "Files for dispatch"}
                              "priority" {:type "string"
                                          :enum ["low" "normal" "high"]
                                          :description "Task priority for dispatch"}
                              ;; compressed context params (dispatch)
                              "ctx_refs" {:type "object"
                                          :description "[dispatch] Map of category->ctx-id for compressed context. When provided, creates RefContext (token-efficient vs text). E.g. {\"axioms\": \"ctx-123\", \"decisions\": \"ctx-456\"}"}
                              "kg_node_ids" {:type "array"
                                             :items {:type "string"}
                                             :description "[dispatch] Node IDs for context resolution seeds. Combined with ctx_refs for structural context reconstruction."}
                              "scope" {:type "string"
                                       :description "[dispatch] Project scope for context resolution (auto-derived from agent if omitted). [broadcast] children (default): lings spawned by this caller; session: caller session; project: lings in project_id; all: global (explicit opt-in)."}
                              "parent" {:type "string"
                                        :description "Parent agent ID for spawn"}
                              "kanban_task_id" {:type "string"
                                                :description "Kanban task ID to link to ling. On session_complete, linked task auto-moves to done. Spawn claims the card for the spawner (parent); a card another live coordinator/agent claims is refused, naming the holder and since."}
                              "steal_claim" {:type "boolean"
                                             :description "[spawn] Take over the kanban_task_id card even when another live owner claims it."}
                              ;; kill params
                              "force" {:type "boolean"
                                       :description "Force kill even if critical ops in progress"}
                              "directory" {:type "string"
                                           :description "Caller's working directory (for cross-project ownership check)"}
                              "force_cross_project" {:type "boolean"
                                                     :description "HIL override: Allow killing agents from different projects (default: false). Required when target agent belongs to different project than caller."}
                              ;; collect params
                              "task_id" {:type "string"
                                         :description "Task ID for collect operation (omit with agent_id to collect that agent's latest task)"}
                              "timeout_ms" {:type "integer"
                                            :description "Timeout in ms for collect (default: 300000)"}
                              ;; dag params
                              "plan_id" {:type "string"
                                         :description "Plan memory entry ID for dag start (required for 'dag start'). The run is bounded to the plan's own cards (the ones `kanban plan-to-kanban` linked to it); a plan with no linked cards is refused unless task_ids or board_wide is given."}
                              "max_slots" {:type "integer"
                                           :description "Max concurrent lings for dag scheduler (default: 5)"}
                              "task_ids" {:type "array"
                                          :items {:type "string"}
                                          :description "[dag start] Explicit kanban card ids to bound the run to, instead of the plan's linked cards."}
                              "board_wide" {:type "boolean"
                                            :description "[dag start] Take every todo on the board as a candidate instead of only the plan's cards (default false). Human-only cards (PEDRO DECISION titles, human-only/needs-human/decision tags) are never dispatched either way."}}
                 :required ["command"]}
   :handler #'handle-agent})

(def tool-def
  "The `agent` tool def the surface advertises. The model and provider
   descriptions are re-read through `param-docs` on every read through
   `dispatch/current` (`refreshable-tool-def`), so a spawn router an addon
   installs AFTER this namespace loaded still reaches the advertised
   descriptions."
  (refreshable-tool-def base-tool-def))

(def tools [tool-def])
