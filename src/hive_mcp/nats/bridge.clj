(ns hive-mcp.nats.bridge
  "Universal event backbone bridge — routes hive events through IEventBackbone.

   Subject hierarchy (v1):
     hive.v1.shout.{project}.{agent-id}          : hivemind shouts
     hive.v1.event.{type}                         : system events
     hive.v1.tool.{tool-name}                     : tool notifications
     hive.v1.agent.{completed|failed}.{ling-id}  : headless ling lifecycle
     hive.v1.wave.{run-id}.completed.{task-id}   : wave-scoped ling completion

   Publisher side: called from shout!, effect handlers, headless ling adapters.
   Subscriber side: delegates fanout to IDeliveryChannel registry.

   Design: backbone is protocol-mediated (IEventBackbone). All fanout
   is via IDeliveryChannel registry — no hardcoded transport in publishers
   or subscribers."

  (:require [hive-mcp.protocols.event-backbone :as eb]
            [hive-mcp.protocols.delivery-channel :as dc]
            [hive-mcp.channel.core :as channel-core]
            [hive-mcp.agent.error-summary :as es]
            [taoensso.timbre :as log]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Self-publish loopback gate
;; =============================================================================
;;
;; NATS fanout delivers our own publishes back to us, which used to cascade
;; into a wrap_notify shout storm: publish → loopback receive → buffer →
;; piggyback emit → publish → … (100Hz, OOMs the JVM within minutes).
;;
;; Solution: stamp every outbound payload with this process's `:node-id` and
;; drop inbound payloads carrying the same id at the fanout boundary. Multi-
;; coordinator setups still cross-talk because each instance gets a fresh UUID.

(defonce ^:private node-id (str (random-uuid)))

(defn- stamp-self
  "Attach this process's node-id to an outbound payload."
  [payload]
  (assoc payload :nats/source-node node-id))

(defn- self-publish?
  "True when an inbound payload was emitted by this process."
  [payload]
  (= (:nats/source-node payload) node-id))

(defn source-node-id
  "This process's node id, the value stamped on outbound payloads as
   :nats/source-node."
  []
  node-id)

(m/=> source-node-id [:=> [:cat] :string])

;; =============================================================================
;; Subject Hierarchy — Canonical Subject Definitions
;; =============================================================================

;; Hivemind subjects (M1 — new)
(def ^:private shout-prefix "hive.v1.shout")

;; System event subjects (M1 — new)
(def ^:private event-prefix "hive.v1.event")

;; Tool notification subjects (M1 — new)
(def ^:private tool-prefix "hive.v1.tool")

;; --- Subject token guard ---

(defn- safe-token
  "Coerce a subject-token candidate to a non-empty NATS token; nil/blank -> fallback."
  [x fallback]
  (let [s (some-> x name)]
    (if (or (nil? s) (re-matches #"\s*" s)) fallback s)))

;; --- Shout subjects ---

(defn shout-subject
  "Build subject for a hivemind shout.
   E.g. hive.v1.shout.hive.forja-cl-123"
  [project-id agent-id]
  (str shout-prefix "." (safe-token project-id "global") "." (safe-token agent-id "unknown")))

(defn shout-wildcard
  "Build wildcard subject for all shouts in a project.
   hive.v1.shout.{project}.> or hive.v1.shout.> for all projects."
  ([] (str shout-prefix ".>"))
  ([project-id] (str shout-prefix "." project-id ".>")))

;; --- System event subjects ---

(defn event-subject
  "Build subject for system events.
   E.g. hive.v1.event.agent-spawn"
  [event-type]
  (str event-prefix "." (safe-token event-type "unknown")))

(defn event-wildcard
  "Build wildcard subject for all system events.
   hive.v1.event.>"
  []
  (str event-prefix ".>"))

;; --- Agent (headless ling) subjects ---

(def ^:private agent-prefix "hive.v1.agent")

(defn agent-subject
  "Build subject for a specific agent lifecycle event.
   E.g. hive.v1.agent.completed.ling-abc123"
  [ling-id event-type]
  (str agent-prefix "." (name event-type) "." ling-id))

(defn agent-wildcard
  "Build wildcard subject for all agent events of a type.
   E.g. hive.v1.agent.completed.>"
  [event-type]
  (str agent-prefix "." (name event-type) ".>"))

;; --- Tool notification subjects ---

(defn tool-subject
  "Build subject for tool notifications.
   E.g. hive.v1.tool.memory-add"
  [tool-name]
  (str tool-prefix "." (safe-token tool-name "unknown")))

(defn tool-wildcard
  "Build wildcard subject for all tool notifications.
   hive.v1.tool.>"
  []
  (str tool-prefix ".>"))

;; =============================================================================
;; Publisher Side: Wave-scoped Ling Completions
;; =============================================================================

(defn wave-subject
  "Build subject for a wave-scoped completion event.
   E.g. hive.v1.wave.<run-id>.completed.<task-id>"
  [run-id task-id]
  (str "hive.v1.wave." (safe-token run-id "unknown")
       ".completed." (safe-token task-id "unknown")))

(defn publish-wave-event!
  "Publish a wave-scoped completion event when the payload carries a :run-id.
   Lands in the HIVE_WAVE stream (subjects hive.v1.wave.>) via core publish,
   incrementing the wave-<run-id> counting consumer read by wave-watch.sh.
   No-op when :run-id is absent (backwards compatible)."
  [{:keys [run-id task-id] :as payload}]
  (when run-id
    (let [backbone (eb/get-backbone)
          subject  (wave-subject run-id task-id)]
      (eb/publish! backbone subject payload))))

;; =============================================================================
;; Publisher Side — Hivemind Shouts (M1)
;; =============================================================================

(defn publish-shout!
  "Publish hivemind shout via IEventBackbone. The single publish point for all shout events.
   Subscribers receive via backbone subscriptions, fanout via IDeliveryChannel.

   Payload shape:
   {:agent-id   \"forja-cl-123\"
    :event-type :progress
    :message    \"Working on X\"
    :task       \"Big task\"
    :project-id \"hive\"
    :timestamp  1234567890
    :data       {...}}"
  [{:keys [agent-id project-id] :as payload}]
  (let [backbone (eb/get-backbone)
        subject (shout-subject project-id agent-id)]
    (eb/publish! backbone subject (stamp-self payload))
    (log/debug "[Bridge] Published shout on" subject)))

;; =============================================================================
;; Publisher Side — System Events (M1)
;; =============================================================================

(defn publish-event!
  "Publish system event via IEventBackbone. For agent lifecycle, vessel events, etc.

   Payload shape:
   {:type       :agent-spawn
    :agent-id   \"ling-123\"
    :timestamp  1234567890
    :data       {...}}"
  [{:keys [type] :as payload}]
  (let [backbone (eb/get-backbone)
        subject (event-subject type)]
    (eb/publish! backbone subject (stamp-self payload))
    (log/debug "[Bridge] Published event on" subject)))

;; =============================================================================
;; Publisher Side — Tool Notifications (M1)
;; =============================================================================

(defn publish-tool-notification!
  "Publish tool notification via IEventBackbone. For tool execution events
   (memory-add, kanban-update, wave-dispatch, etc.).

   Payload shape:
   {:tool-name  :memory-add
    :event-type :tool-executed
    :timestamp  1234567890
    :data       {...}}"
  [{:keys [tool-name] :as payload}]
  (let [resolved-tool (let [s (some-> tool-name name)]
                        (if (and s (not= s "")) s "unknown"))
        backbone (eb/get-backbone)
        subject (tool-subject resolved-tool)]
    (eb/publish! backbone subject (stamp-self payload))
    (log/debug "[Bridge] Published tool notification on" subject)))

;; =============================================================================
;; Publisher Side — Agent (Headless Ling) Events
;; =============================================================================

(defn publish-agent-event!
  "Publish headless agent lifecycle event via IEventBackbone.
   Called from headless_adapter when agentic loop completes/fails.

   Payload shape:
   {:event-type :completed|:failed|:progress
    :ling-id    \"ling-abc123\"
    :result     {...}
    :timestamp  1234567890}"
  [{:keys [event-type ling-id] :as payload}]
  (let [backbone (eb/get-backbone)
        subject (agent-subject ling-id event-type)]
    (eb/publish! backbone subject (stamp-self payload))
    (log/debug "[Bridge] Published agent event on" subject)))

;; =============================================================================
;; Error summarization: cap agent error payloads before shouting
;; =============================================================================
;;
;; Throwable case delegates to hive-mcp.agent.error-summary to keep the
;; top-level exception class + ex-message (at most 512 chars), first 5 stack
;; frames and top cause, rendered as a bounded single line. The other cases
;; (string / map / coll / fallback) use a 300-char cap.

(def ^:private ^:const max-summary-len 300)
(def ^:private ^:const throwable-line-budget 512)

(defn- truncate-str
  "Truncate s to max-summary-len, appending ellipsis if trimmed."
  [s]
  (let [s (str s)]
    (if (<= (count s) max-summary-len)
      s
      (str (subs s 0 max-summary-len) "…"))))

(defn- summarize-error
  "Summarize an agent error payload for shouting. Never emits more than
   throwable-line-budget chars for Throwables (stack trace + cause chain
   bounded) or more than about 300 chars otherwise.

   Rules:
   - string             → first 300 chars + '…' (if longer)
   - ex-info/Throwable  → class + ex-message + frame count + top cause
                          via `error-summary/summary->line` (≤512 chars)
   - map                → prefer (:error/type), (:message), (ex-message); drop rest
   - collection > 5     → '<N items, first: <truncated>>'
   - fallback           → truncated (pr-str x)

   Guards against agents echoing whole JSON arrays or raw stack traces as their
   error, which floods piggyback blocks and wastes coordinator context."
  [error]
  (cond
    (nil? error)
    "unknown error"

    (string? error)
    (truncate-str error)

    (instance? Throwable error)
    (es/summary->line (es/summarize-error error)
                      {:budget throwable-line-budget})

    (map? error)
    (let [etype (:error/type error)
          msg (or (:message error) (:error/message error))
          exm (ex-message error)
          picked (cond
                   (and etype msg) (str etype " " msg)
                   etype (str etype)
                   msg msg
                   exm exm
                   :else (pr-str (select-keys error [:error/type :message
                                                     :error/message :type])))]
      (truncate-str picked))

    (and (coll? error) (not (map? error)))
    (let [n (count error)]
      (if (> n 5)
        (truncate-str
         (str "<" n " items, first: " (pr-str (first error)) ">"))
        (truncate-str (pr-str error))))

    :else
    (truncate-str (pr-str error))))

;; =============================================================================
;; Hivemind Auto-Shout — Agent (Headless Ling) Events
;; =============================================================================

(defn- auto-shout-agent-event!
  "Auto-shout headless ling completion/failure to hivemind for visibility.
   Makes agent results appear in ---HIVEMIND--- piggyback blocks.
   Uses requiring-resolve to avoid a circular dep on hivemind.core.

   BUG FIX: Uses bare ling-id (not \"agent:\"-prefixed) so that shout!
   can resolve the slave in DataScript. The slave is registered under
   its plain ling-id by execute-spawn-plan!, so prefixing caused
   get-slave-by-name-or-id to miss the match."
  [ling-id event-type summary-msg]
  (try
    (when-let [shout-fn (requiring-resolve 'hive-mcp.hivemind.core/shout!)]
      (shout-fn ling-id
                event-type
                {:message summary-msg
                 :task (str "headless-agent:" ling-id)}))
    (catch Exception e
      (log/debug "[Bridge] Agent auto-shout failed for" ling-id (.getMessage e)))))

;; =============================================================================
;; Subscriber Side — Agent (Headless Ling) Events
;; =============================================================================

(defn- republish-lifecycle-locally!
  "Re-emit a slave-lifecycle event into the in-process channel.core bus
   so swarm/sync handlers fire (Datascript update, Datahike write-through,
   Olympus emit, queue processing).

   Tagged `:via :nats-bridge` so swarm.event-bridge.publish-slave-event! does
   not bounce it back out to NATS — this message is INBOUND from NATS already."
  [event]
  (try
    (channel-core/publish! (assoc event :via :nats-bridge))
    (catch Exception e
      (log/warn "[Bridge] failed to republish lifecycle event:" (.getMessage e)))))

(defn- agent-error
  "Resolve the error of a failed agent event: top-level :error wins, else the
   :error nested in :result (headless adapters report failures either way)."
  [{:keys [error result]}]
  (or error (:error result)))

(defn- shout-agent-event!
  "Auto-shout an inbound agent event unless this process published it.
   Our own agent events are already audible in-JVM via local shout fanout, so
   shouting the NATS echo would double every ling completion/failure."
  [msg ling-id event-type summary-msg]
  (if (self-publish? msg)
    (log/trace "[Bridge] skipping auto-shout for self-published agent event" ling-id)
    (auto-shout-agent-event! ling-id event-type summary-msg)))

(defn- handle-agent-completed
  "Handle headless agent completion — auto-shout to hivemind piggyback AND
   re-emit slave-lifecycle events into channel.core so swarm/sync handlers
   fire (release claims, mark slave killed, write-through to Datahike).

   The auto-shout is skipped for self-published events; the lifecycle
   republish always runs. Journal write is already done by headless_adapter;
   no duplicate write here."
  [{:keys [ling-id task-id result] :as msg}]
  (log/info "[Bridge] agent completed:" ling-id)
  (shout-agent-event!
   msg ling-id :completed
   (str "Agent " ling-id " completed"
        (when-let [r (:result result)] (str ": " (subs (str r) 0 (min 120 (count (str r))))))))
  ;; Lifecycle: a headless agent completion is BOTH a task-completed and a
  ;; slave-killed (one-shot agent-sdk semantics). Emit both so the swarm/sync
  ;; handlers update task state and remove the slave entity.
  (when task-id
    (republish-lifecycle-locally! {:type :task-completed
                                   :slave-id ling-id
                                   :task-id task-id
                                   :timestamp (System/currentTimeMillis)}))
  (republish-lifecycle-locally! {:type :slave-killed
                                 :slave-id ling-id
                                 :timestamp (System/currentTimeMillis)}))

(defn- handle-agent-failed
  "Handle headless agent failure — auto-shout to hivemind piggyback AND
   re-emit slave-lifecycle events into channel.core so swarm/sync handlers
   fire (release claims, fail task, remove slave).

   The auto-shout is skipped for self-published events; the lifecycle
   republish always runs."
  [{:keys [ling-id task-id] :as msg}]
  (log/info "[Bridge] agent failed:" ling-id)
  (let [error (agent-error msg)]
    (shout-agent-event!
     msg ling-id :error
     (str "Agent " ling-id " failed: " (summarize-error error)))
    (when task-id
      (republish-lifecycle-locally! {:type :task-failed
                                     :slave-id ling-id
                                     :task-id task-id
                                     :error error
                                     :timestamp (System/currentTimeMillis)})))
  (republish-lifecycle-locally! {:type :slave-killed
                                 :slave-id ling-id
                                 :timestamp (System/currentTimeMillis)}))

;; =============================================================================
;; Subscriber Side — Hivemind Shout Fanout (M1, protocol-mediated)
;; =============================================================================

(defn- handle-shout-fanout!
  "Fanout a shout to all registered IDeliveryChannels.
   Single backbone subscription, multiple local deliveries via protocol registry.
   Each delivery is independent and non-fatal.

   Loopback gates (incident 2026-05-11):
     1. `self-publish?` drops shouts we just emitted (NATS re-delivers our own
        publishes back to us; the emitter already fanned them out to every
        in-process channel, marked :via :local-origin — see
        hive-mcp.hivemind.messaging/route-shout!).
     2. `:via :nats-inbound` marker propagates to NatsChannel.deliver! so it
        does NOT re-publish; otherwise the channel ping-pongs to NATS, NATS
        echoes back, fanout fans out, NatsChannel re-publishes — 100Hz
        cascade that wedges the JVM in minutes."
  [payload]
  (if (self-publish? payload)
    (log/trace "[Bridge] dropping self-published shout")
    (dc/fanout! (assoc payload :via :nats-inbound))))

;; =============================================================================
;; Subscriber Side — Tool Notification Fanout (M1)
;; =============================================================================

(defn- handle-tool-notification!
  "Fanout a tool notification to all registered IDeliveryChannels.
   Same pattern as shout fanout — single backbone subscription, protocol registry fanout.
   See `handle-shout-fanout!` for the two-gate loopback rationale."
  [payload]
  (if (self-publish? payload)
    (log/trace "[Bridge] dropping self-published tool notification")
    (dc/fanout! (assoc payload :via :nats-inbound))))

;; =============================================================================
;; Lifecycle
;; =============================================================================

(defn start-subscriptions!
  "Subscribe to all event subjects via IEventBackbone.
   Hivemind shout fanout + tool notification fanout + headless ling lifecycle.
   No-op if backbone is not connected."
  []
  (let [backbone (eb/get-backbone)]
    (when (eb/connected? backbone)
      ;; Use var-deref (#'fn) so REPL :reload updates the live dispatcher
      ;; behavior (incident 2026-05-11: subscriber closures captured pre-fix
      ;; fanout fns and kept the wrap-loop alive after reload).
      ;; Shout fanout subscription (M1 — protocol-mediated)
      (eb/subscribe! backbone (shout-wildcard) #'handle-shout-fanout!)
      ;; Tool notification fanout subscription (M1)
      (eb/subscribe! backbone (tool-wildcard) #'handle-tool-notification!)
      ;; Agent (headless ling) lifecycle subscriptions
      (eb/subscribe! backbone (agent-wildcard :completed) #'handle-agent-completed)
      (eb/subscribe! backbone (agent-wildcard :failed) #'handle-agent-failed)
      (log/info "[Bridge] Subscriptions started (shout + tool + agent fanout)"))))

(defn stop-subscriptions!
  "Unsubscribe from all event subjects via IEventBackbone."
  []
  (let [backbone (eb/get-backbone)]
    (eb/unsubscribe! backbone (shout-wildcard))
    (eb/unsubscribe! backbone (tool-wildcard))
    (eb/unsubscribe! backbone (agent-wildcard :completed))
    (eb/unsubscribe! backbone (agent-wildcard :failed))
    (log/info "[Bridge] Subscriptions stopped")))
;; =============================================================================
;; Function Contracts (m16 coverage batch)
;; =============================================================================

;; Subject builders: tokens are strings, keywords, symbols or nil (blank/nil
;; -> fallback), strings out. NOTE: safe-token calls (name x), so numbers throw
;; ClassCastException — a genuine domain limit, recorded as a bug, not fixed.
;; Publishers: payload maps in, publish return threaded out.

(m/=> shout-subject
      [:=> [:cat [:or :string :keyword :symbol :nil] [:or :string :keyword :symbol :nil]]
       :string])

(m/=> shout-wildcard
      [:function
       [:=> [:cat] :string]
       [:=> [:cat :any] :string]])

(m/=> event-subject
      ;; nil/blank event-type -> hive.v1.event.unknown, like tool-subject: a
      ;; publish-event! payload without :type must not NPE the publisher.
      [:=> [:cat [:or :string :keyword :symbol :nil]]
       :string])

(m/=> event-wildcard
      [:=> [:cat]
       :string])

(m/=> agent-subject
      ;; ling-id is str'd (nil ok); event-type is (name x)'d and nil throws NPE
      ;; (corrected in cov-facets f07).
      [:=> [:cat [:or :string :keyword :symbol :nil] [:or :string :keyword :symbol]]
       :string])

(m/=> agent-wildcard
      ;; (name nil) throws NPE: nil is outside the domain (corrected in cov-facets f07).
      [:=> [:cat [:or :string :keyword :symbol]]
       :string])

(m/=> tool-subject
      [:=> [:cat [:or :string :keyword :symbol :nil]]
       :string])

(m/=> tool-wildcard
      [:=> [:cat]
       :string])

(m/=> wave-subject
      [:=> [:cat [:or :string :keyword :symbol :nil] [:or :string :keyword :symbol :nil]]
       :string])

(m/=> publish-wave-event!
      [:=> [:cat :map]
       :any])

(m/=> publish-shout!
      [:=> [:cat :map]
       :any])

(m/=> publish-event!
      [:=> [:cat :map]
       :any])

(m/=> publish-tool-notification!
      [:=> [:cat :map]
       :any])

(m/=> publish-agent-event!
      [:=> [:cat :map]
       :any])

(m/=> start-subscriptions!
      [:=> [:cat]
       :any])

(m/=> stop-subscriptions!
      [:=> [:cat]
       :any])
