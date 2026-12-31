(ns hive-mcp.hivemind.tools
  "Hivemind MCP tool definitions and inline handlers."

  (:require [hive-mcp.hivemind.state :as state]
            [hive-mcp.hivemind.messaging :as messaging]
            [hive-mcp.hivemind.status :as status]
            [hive-mcp.hivemind.event-registry :as event-registry]
            [hive-mcp.context.request :as ctx]
            [hive-spi.swarm.protocol :as proto]
            [hive-mcp.swarm.datascript.registry :as registry]
            [hive-mcp.project.scope :as project-scope]
            [clojure.data.json :as json]
            [clojure.set :as set]
            [taoensso.timbre :as log]
            [hive-dsl.bounded-atom :refer [bkeys]]
            [clojure.string :as str]
            [hive-mcp.channel.piggyback :as piggyback]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private payload-keys
  "Payload params a caller may nest under `data` by mistake."
  [:task :message])

(defn- present-text
  "`v` when it is a non-blank string, else nil."
  [v]
  (when (and (string? v) (not (str/blank? v))) v))

(defn lift-nested-payload
  "Normalize a shout's payload params. `task` and `message` are top-level
   params; a caller that nests them under `data` (keyword or string key) has
   them lifted out. A non-blank top-level value always wins, and the nested
   copy is removed from `data` either way so it cannot override it.
   -> {:task :message :data :lifted [\"task\"? \"message\"?]}"
  [{:keys [task message data]}]
  (let [m? (map? data)
        nested (fn [k] (when m? (present-text (or (get data k) (get data (name k))))))
        lifts (filterv (fn [[k top]] (and (nil? (present-text top)) (nested k)))
                       [[:task task] [:message message]])
        lifted-keys (set (map first lifts))
        value (fn [k top] (if (contains? lifted-keys k) (nested k) top))
        strip (fn [d k] (if (or (contains? lifted-keys k)
                                (and (present-text (get {:task task :message message} k))
                                     (nested k)))
                          (dissoc d k (name k))
                          d))]
    {:task (value :task task)
     :message (value :message message)
     :data (if m? (reduce strip data payload-keys) data)
     :lifted (mapv (comp name first) lifts)}))

(m/=> lift-nested-payload
      [:=> [:cat [:map [:task {:optional true} :any] [:message {:optional true} :any] [:data {:optional true} :any]]]
       [:map [:task :any] [:message :any] [:data :any] [:lifted [:vector :string]]]])

(def empty-payload-error
  "What a ling reads when its shout carried nothing to send."
  "Shout NOT sent: empty payload. Pass `message` (and optionally `task`) as TOP-LEVEL params, not only as keys under `data`.")

(defn ask-refusal
  "Pure: the refusal an ask gets before any popup opens, or nil when it can be
   asked. An ask with no question text shows the human only option buttons, so
   it is refused and the reply names the param the caller probably meant."
  [{:keys [question message help] :as _args}]
  (when-not (present-text question)
    {:type "text"
     :isError true
     :text (json/write-str
            {:error "question is required: an ask without question text shows the human nothing to answer"
             :hint (cond
                     (present-text message)
                     "hivemind ask takes `question`, not `message` (`message` is for shout). Nothing was asked."
                     (or (true? help) (= "true" help))
                     "ask has no `help` param. Params: question (required), context, expects, options, cc, timeout_ms. Nothing was asked."
                     :else
                     "Pass `question` (one line) and optionally context, expects, options, cc, timeout_ms. Nothing was asked.")})}))

(m/=> ask-refusal [:=> [:cat [:maybe :map]] [:maybe :map]])

(def ^:private default-status-message-limit
  "Messages kept per agent in a hivemind status answer unless the caller asks
   for more. A whole-roster read with every ring in full passed 116k chars."
  5)

(defn shape-status
  "Pure: bound a `get-status` answer for the wire. `summary?` drops every
   agent's messages (keeping :message-count); otherwise each agent keeps its
   last `message-limit` messages (default 5). :message-count always carries the
   true count."
  [status {:keys [summary? message-limit]}]
  (let [n (if (and (integer? message-limit) (<= 0 message-limit))
            message-limit
            default-status-message-limit)]
    (update status :agents
            (fn [agents]
              (into {}
                    (map (fn [[id agent]]
                           (let [msgs (vec (:messages agent))]
                             [id (-> agent
                                     (assoc :message-count (count msgs))
                                     (assoc :messages (if summary? [] (vec (take-last n msgs)))))]))
                         agents))))))

(m/=> shape-status [:=> [:cat :map :map] :map])

(defn answer-ask!
  "Answer the pending ask `ask_id` as the caller of the request in flight,
   read from the request context. Returns true when the ask was pending."
  [{:keys [ask_id answer decision]}]
  (messaging/respond-ask! ask_id (or answer decision) :by (ctx/current-caller-id)))

(m/=> answer-ask! [:=> [:cat :map] :any])

(def tools
  [{:name "hivemind_shout"
    :description "Send a message into the swarm.

ADDRESS IT. `to` names one peer and the message reaches that agent and nobody
else - not the coordinator, not your spawner. That is the cheap path and the
right default for anything that concerns one peer:
- Ask a peer: (hivemind_shout :progress {:to \"ling-b\" :message \"is :order/total a string on purpose?\"})

REPLY IN THE THREAD. A row that arrived with a `:ctx` was addressed to you
privately, and `:a` is who sent it. Answer that peer, in that conversation:
- (hivemind_shout :progress {:to <the row's :a> :context_id <the row's :ctx> :message \"..\"})
Answering without `to` sends your reply to your spawner instead, so the peer
who asked never sees it. Answering without `context_id` starts a second
conversation about the same subject, and neither half can be read whole.

WITHOUT `to` the message goes to whoever spawned you, which is the right address
for your own status:
- Task progress: (hivemind_shout :progress {:task \"..\" :percent 50})
- Completion: (hivemind_shout :completed {:task \"..\" :result \"..\"})
- Errors: (hivemind_shout :error {:task \"..\" :error \"..\"})
- Blocked: (hivemind_shout :blocked {:task \"..\" :reason \"need input\"})

BROADCAST IS AN EXCEPTION, not a delivery mode. It copies your sentence into
every reader's context, so it needs `broadcast_reason`, one of: halt,
membership, shared-discovery, coordinator-directive. Without an admissible
reason the broadcast is REFUSED and the message is delivered by its ordinary
route instead; the reply tells you so. An admissible reason is not a standing
permission either: broadcasts are metered per project, and past the budget you
get broadcast_refused=budget-exhausted and the ordinary route. Address the
peers who need it instead.

IMPORTANT: Lings MUST pass agent_id explicitly (use your $CLAUDE_SWARM_SLAVE_ID).
The env var fallback reads from MCP server process, NOT your ling process!"
    :inputSchema {:type "object"
                  :properties {"agent_id" {:type "string"
                                           :description "REQUIRED for lings: Pass your $CLAUDE_SWARM_SLAVE_ID. Without this, status sync will fail."}
                               "event_type" (event-registry/event-type-schema "Type of event")
                               "task" {:type "string"
                                       :description "Current task description"}
                               "message" {:type "string"
                                          :description "Status message"}
                               "to" {:type "string"
                                     :description "Address ONE peer by agent id. The message reaches that agent and nobody else. Prefer this over broadcasting for anything that concerns a single peer."}
                               "context_id" {:type "string"
                                             :description "The A2A conversation this message belongs to. Replying to a row you received: pass that row's :ctx. Starting an exchange: omit it, and the reply carries the new id."}
                               "broadcast" {:type "boolean"
                                            :description "Ask to reach every reader. Requires broadcast_reason, is refused without an admissible one, and is refused on volume once the project's broadcast budget is spent."}
                               "broadcast_reason" {:type "string"
                                                   :enum ["halt" "membership" "shared-discovery" "coordinator-directive"]
                                                   :description "Why every reader needs this. halt: peers must stop. membership: the roster changed. shared-discovery: a finding that invalidates a shared assumption. coordinator-directive: the coordinator addressing its swarm."}
                               "directory" {:type "string"
                                            :description "Working directory for project-id derivation. Pass your cwd to scope shouts to your project."}
                               "project_id" {:type "string"
                                             :description "Explicit project-id override. Wins over directory-derivation; bypass scope/last-path-segment heuristic when caller already knows the project."}
                               "data" {:type "object"
                                       :description "Additional event data"}}
                  :required ["event_type"]}
    :handler (fn [{:keys [agent_id event_type task message directory project_id data
                          to context_id broadcast broadcast_reason _caller_id] :as _args}]
               (let [ctx-agent (ctx/current-agent-id)
                     env-agent (System/getenv "CLAUDE_SWARM_SLAVE_ID")
                     ;; BUG FIX: _caller_id is injected by bb-mcp from the CHILD
                     ;; process's CLAUDE_SWARM_SLAVE_ID. For headless lings this is
                     ;; the correct ling identity. env-agent reads from the SERVER
                     ;; process env, which is wrong for child lings.
                     effective-id (or (ctx/session-agent-id agent_id _caller_id)
                                      ctx-agent
                                      env-agent
                                      "unknown-agent")
                     _ (when (and (not agent_id) (not _caller_id) (not ctx-agent))
                         (log/warn "[hivemind_shout] No agent_id in args or context, using fallback:" (or env-agent "unknown-agent")))

                     fallback-used? (and (not agent_id) (not _caller_id) (not ctx-agent))]
                 ;; NOTE: Only pass directory if caller explicitly provided it.
                 ;; Do NOT fall back to ctx/current-directory - that resolves to the
                 ;; MCP server's cwd, not the ling's cwd. shout! has its own slave-cwd
                 ;; lookup from DataScript which correctly uses the ling's registered cwd.
                 ;; :deliberate? - this is the one path where the AGENT chose to
                 ;; speak, as opposed to runtime telemetry shouted on its behalf.
                 ;; The piggyback digest folds :progress bursts to one row per
                 ;; agent and never folds a deliberate one (measured 2026-09-07:
                 ;; a wave member's own shout vanished into its turn telemetry).
                 ;; The VERDICT is returned rather than a bare success: a sender
                 ;; that asked to broadcast has to learn it was refused, and a
                 ;; sender that opened a conversation needs the id to continue
                 ;; under. Reporting only :success would hide both.
                 (let [{:keys [task message data lifted]}
                       (lift-nested-payload {:task task :message message :data data})
                       verdict (if (messaging/empty-shout? (merge (when (map? data) data)
                                                                  {:task task :message message}))
                                 {:delivered false :reason :empty-payload}
                                 (messaging/shout-with-verdict!
                                  effective-id (keyword event_type)
                                  (merge {:task task :message message :deliberate? true}
                                         (when to {:to to})
                                         (when context_id {:context-id context_id})
                                         (when broadcast {:broadcast? true})
                                         (when broadcast_reason {:broadcast-reason broadcast_reason})
                                         (when directory {:directory directory})
                                         (when project_id {:project-id project_id})
                                         data)))]
                   {:type "text"
                    :text (json/write-str
                           (cond-> {:success (boolean (:delivered verdict))
                                    :agent_id effective-id
                                    :routing (some-> (:routing verdict) name)}
                             (:context-id verdict) (assoc :context_id (:context-id verdict))
                             (:to verdict) (assoc :to (:to verdict))
                             (:ref verdict) (assoc :payload_ref (:ref verdict))
                             (seq lifted)
                             (assoc :lifted_from_data lifted
                                    :lifted_note (str "Lifted " (str/join ", " lifted)
                                                      " out of `data`; pass them as top-level params."))
                             (= :empty-payload (:reason verdict))
                             (assoc :error "empty-payload" :hint empty-payload-error)
                             (:to-unresolved verdict)
                             (assoc :to_unresolved (:to-unresolved verdict)
                                    :to_warning (str "No agent named " (:to-unresolved verdict)
                                                     " is registered. A directed message reaches its named"
                                                     " recipient and nobody else, so this one may reach NOBODY."
                                                     " Check the id, or drop `to` to reach your spawner."))
                             (:broadcast-refused verdict)
                             (assoc :broadcast_refused (name (:broadcast-refused verdict))
                                    :note (str "Broadcast refused ("
                                               (name (:broadcast-refused verdict))
                                               "); delivered by its ordinary route instead. "
                                               "Name a peer with `to`, or give an admissible `broadcast_reason`."))
                             fallback-used?
                             (assoc :warning (str "agent_id not provided - using fallback: " effective-id
                                                  ". Lings should always pass agent_id explicitly for status sync."))))})))}

   {:name "hivemind_ask"
    :description "Ask the human coordinator a question and wait for the answer.

USE THIS when you need a human:
- Before destructive operations (expects: confirm)
- When multiple valid approaches exist (options, expects: choice)
- When requirements are ambiguous and you need them explained (expects: text)

Give the human what they need to answer in `context`: what you found, what
you tried, what each option costs. The question itself stays one line.

The answer is TEXT. With expects=text (the default without options) the human
types a free-form reply. With options the human may pick one or type
something else, so read the answer, do not only match it against the options.

`cc` names other agents waiting on the same answer; each is told it, so ask
once instead of once per agent.

BLOCKS until the human answers (up to timeout).

Examples:
- hivemind_ask('Delete these 50 files?', expects='confirm')
- hivemind_ask('Which schema should the migration target?',
               context='v1 has 3 consumers; v2 has none yet but is the plan',
               cc=['ling-b'])

IMPORTANT: Lings MUST pass agent_id explicitly (use your $CLAUDE_SWARM_SLAVE_ID).
The env var fallback reads from MCP server process, NOT your ling process!"
    :inputSchema {:type "object"
                  :properties {"agent_id" {:type "string"
                                           :description "REQUIRED for lings: Pass your $CLAUDE_SWARM_SLAVE_ID. Without this, coordination may fail."}
                               "question" {:type "string"
                                           :description "What you need answered, in one line"}
                               "context" {:type "string"
                                          :description "What the human should read before answering: findings, trade-offs, what you tried"}
                               "expects" {:type "string"
                                          :enum ["confirm" "choice" "text"]
                                          :description "The answer you want: confirm (yes/no), choice (one of options, typed text still accepted) or text (free-form). Default: choice with options, text without"}
                               "options" {:type "array"
                                          :items {:type "string"}
                                          :description "Suggested answers (omit for free-form text)"}
                               "cc" {:type "array"
                                     :items {:type "string"}
                                     :description "Other agent ids that are told the answer"}
                               "timeout_ms" {:type "integer"
                                             :description "Timeout in ms (default 300000 = 5 min)"}
                               "directory" {:type "string"
                                            :description "Working directory for project-id derivation. Pass your cwd for proper scoping."}
                               "project_id" {:type "string"
                                             :description "Explicit project-id override. Wins over directory-derivation."}}
                  :required ["question"]}
    :handler (fn [{:keys [agent_id _caller_id question context expects options cc
                          timeout_ms directory project_id] :as args}]
               (if-let [refusal (ask-refusal args)]
                 refusal
                 (let [effective-id (or (ctx/session-agent-id agent_id _caller_id)
                                        (ctx/current-agent-id)
                                        (System/getenv "CLAUDE_SWARM_SLAVE_ID")
                                        "unknown-agent")
                       effective-dir (or directory
                                         (ctx/current-directory))
                       effective-project-id (or project_id
                                                (when effective-dir (project-scope/get-current-project-id effective-dir)))
                       result (messaging/ask! effective-id question options
                                              :timeout-ms (or timeout_ms 300000)
                                              :project-id effective-project-id
                                              :context context
                                              :expects expects
                                              :cc cc)]
                   {:type "text"
                    :text (json/write-str
                           (if (:timeout result)
                             {:timeout true :message "No response within timeout"}
                             {:answer (:answer result (:decision result))
                              :decision (:decision result)
                              :by (:by result)
                              :human-surface? (true? (:human-surface? result))
                              :directory effective-dir
                              :project-id effective-project-id}))})))}

   {:name "hivemind_status"
    :description "Get current hivemind coordinator status.

Returns:
- Active agents and their status
- Pending questions awaiting human decision
- Channel connection status

When directory is provided, filters to only show agents belonging to that project.
This prevents cross-project pollution in multi-project hivemind sessions."
    :inputSchema {:type "object"
                  :properties {"directory" {:type "string"
                                            :description "Working directory to scope results to a specific project. Pass your cwd to see only agents from your project."}
                               "project_id" {:type "string"
                                             :description "Explicit project-id override. Wins over directory-derivation; use when caller already knows the project (e.g. cross-project audits)."}
                               "summary" {:type "boolean"
                                          :description "Drop every agent's message ring (message-count stays). Use for a roster census."}
                               "message_limit" {:type "integer"
                                                :description "Messages kept per agent (default 5, newest). 0 keeps none."}}
                  :required []}
    :handler (fn [{:keys [directory project_id summary message_limit]}]
               (let [effective-dir (or directory (ctx/current-directory))
                     project-id (or project_id
                                    (when effective-dir (project-scope/get-current-project-id effective-dir)))]
                 {:type "text"
                  :text (json/write-str
                         (shape-status (status/get-status project-id)
                                       {:summary? (or (true? summary) (= "true" summary))
                                        :message-limit message_limit}))}))}

   {:name "hivemind_respond"
    :description "Answer a pending ask from an agent.

The answer is any text: one of the ask's options, yes/no, or a typed reply.
The asking agent resumes with it, and every agent the ask copied (cc) is told
the same answer. The first answer wins; a second one is refused."
    :inputSchema {:type "object"
                  :properties {"ask_id" {:type "string"
                                         :description "ID of the ask to respond to"}
                               "answer" {:type "string"
                                         :description "The answer: an option, yes/no, or free text"}
                               "decision" {:type "string"
                                           :description "Alias of answer, kept for existing callers"}}
                  :required ["ask_id"]}
    :handler (fn [{:keys [answer decision] :as args}]
               {:type "text"
                :text (json/write-str
                       (cond
                         (str/blank? (or answer decision)) {:error "answer is required"}
                         (answer-ask! args) {:success true}
                         :else {:error "No pending ask with that ID"}))})}

   {:name "hivemind_messages"
    :description "Get recent messages from a specific agent.

Returns up to 10 recent shout messages with their payloads.
Use this to retrieve message content that agents have broadcast.

When directory is provided, the available-agents list is filtered to that project.
The specific agent lookup is still allowed even if agent is from another project."
    :inputSchema {:type "object"
                  :properties {"agent_id" {:type "string"
                                           :description "Agent identifier to get messages from"}
                               "context_id" {:type "string"
                                             :description "Redeem a conversation id. Returns every message of that A2A conversation, oldest first, without marking anything read. This is how a coordinator reads the peer exchange its peer-traffic summary named. When given, agent_id is not needed."}
                               "limit" {:type "integer"
                                        :description "Max messages to return for a context_id read (default 100)."}
                               "directory" {:type "string"
                                            :description "Working directory to scope available-agents list to a specific project. Pass your cwd to see only agents from your project."}
                               "project_id" {:type "string"
                                             :description "Explicit project-id override. Wins over directory-derivation."}}
                  :required []}
    :handler (fn [args]
               (let [agent_id (or (:agent_id args)
                                  (:agent-id args)
                                  (get args "agent_id")
                                  (get args "agent-id"))
                     context_id (or (:context_id args)
                                    (:context-id args)
                                    (get args "context_id")
                                    (get args "context-id"))
                     limit (or (:limit args) (get args "limit") 100)]
                 (cond
                   ;; Redeeming a conversation id. The peer-traffic summary a
                   ;; coordinator receives names a contextId; that row is only
                   ;; worth its characters if the id can be cashed in, so this
                   ;; branch is what makes the summary actionable rather than
                   ;; decorative. Reading is not receiving: no cursor moves.
                   (not (str/blank? (str context_id)))
                   {:type "text"
                    :text (json/write-str
                           (let [msgs (piggyback/fetch-conversation context_id :limit limit)]
                             (if (seq msgs)
                               {:context_id context_id :messages msgs :count (count msgs)}
                               {:context_id context_id :messages [] :count 0
                                :note "No messages under that conversation id. It may have aged out of the buffer, or the id may be from another project."})))}

                   (str/blank? (str agent_id))
                   {:type "text", :text (json/write-str {:error "hivemind_messages needs either agent_id or context_id"})}

                   :else
                   (let [explicit-project-id (or (:project_id args)
                                                 (:project-id args)
                                                 (get args "project_id")
                                                 (get args "project-id"))
                         effective-dir (or (:directory args)
                                           (get args "directory")
                                           (ctx/current-directory))
                         project-id (or explicit-project-id
                                        (when effective-dir (project-scope/get-current-project-id effective-dir)))
                         ds-agents (if project-id
                                     (clojure.core/set (map :slave/id (proto/get-slaves-by-project registry/default-registry project-id)))
                                     (clojure.core/set (map :slave/id (proto/get-all-slaves registry/default-registry))))
                         ;; Iterate raw bounded-atom entries for project filtering
                         msg-agents (if project-id
                                      (->> @(:atom state/agent-registry)
                                           (filter (fn [[_id entry]]
                                                     (some #(= project-id (:project-id %))
                                                           (:messages (:data entry)))))
                                           (map first)
                                           set)
                                      (clojure.core/set (bkeys state/agent-registry)))
                         available-agents (vec (set/union ds-agents msg-agents))]
                     {:type "text"
                      :text (json/write-str
                             (if-let [messages (status/get-agent-messages agent_id)]
                               {:agent_id agent_id
                                :messages messages
                                :project-filter project-id}
                               {:error (str "Agent not found: " agent_id)
                                :available-agents available-agents
                                :project-filter project-id}))}))))}])
(defn register-tools!
  "Register hivemind tools with the MCP server."
  [register-fn]
  (doseq [tool tools]
    (register-fn tool)))

(m/=> register-tools!
      [:=> [:cat [:fn {:error/message "an invocable register fn" :gen/elements [(fn [_] nil)]} ifn?]] :nil])
