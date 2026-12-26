(ns hive-mcp.hivemind.messaging
  "Hivemind messaging — shout, ask, respond, and piggyback registration.

   M1 (protocol-first): Shouts publish via IEventBackbone (NATS, Redis, etc.).
   Fallback fanout uses IDeliveryChannel registry — no hardcoded transports.
   Local state (atom, DataScript) still updated synchronously for consistency."

  (:require [hive-dsl.bounded-atom :refer [bounded-swap!]]
            [hive-mcp.channel.core :as channel]
            [hive-mcp.channel.piggyback :as piggyback]
            [hive-mcp.hivemind.event-registry :as event-registry]
            [hive-mcp.hivemind.state :as state]
            [hive-mcp.protocols.delivery-channel :as dc]
            [hive-mcp.protocols.event-backbone :as eb]
            [hive-mcp.protocols.vessel :as vessel]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.swarm.datascript.registry :as registry]
            [hive-spi.swarm.protocol :as proto]
            [hive-mcp.project.scope :as project-scope]
            [taoensso.timbre :as log]
            [hive-mcp.channel.a2a :as a2a]
            [hive-mcp.channel.broadcast-policy :as bpolicy]
            [hive-mcp.channel.payload-ref :as pref]
            [hive-mcp.channel.context-store :as ctx-store]
            [hive-mcp.channel.audience :as audience]
            [hive-mcp.channel.broadcast-ledger :as bledger]
            [hive-mcp.swarm.delegate :as delegate]
            [malli.core :as m]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.presence.hooks :as presence-hooks])
  (:import [java.lang Exception]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; Value schemas for the contracts below. The message shapes transcribe the
;; docstrings of registry->messages, shout-with-verdict! and cap-message.

(def EventType
  [:or {:gen/elements [:progress :completed :error :started "progress" :no-such-event]} :keyword :string])

(def AgentId [:string {:gen/elements ["ling-a" "ling-b" "coordinator"]}])

(def RingMessage
  "One message in an agent's ring, as shout!* writes it."
  [:map
   [:event-type {:optional true} :any]
   [:message {:optional true} [:maybe :string]]
   [:task {:optional true} [:maybe :string]]
   [:timestamp {:optional true} [:maybe :int]]
   [:project-id {:optional true} [:maybe :string]]
   [:shout-id {:optional true} [:maybe :string]]
   [:parent-id {:optional true} [:maybe :string]]
   [:broadcast? {:optional true} [:maybe :boolean]]
   [:deliberate? {:optional true} [:maybe :boolean]]
   [:to {:optional true} [:maybe :string]]
   [:context-id {:optional true} [:maybe :string]]
   [:ref {:optional true} [:maybe :string]]])

(def RegistrySnapshot
  "agent-id -> bounded-atom entry holding the agent's message ring."
  [:maybe [:map-of AgentId [:map [:data {:optional true} [:map [:messages {:optional true} [:maybe [:vector RingMessage]]]]]]]])

(def PiggybackRow
  [:map
   [:agent-id :any] [:event-type :any] [:message :string] [:timestamp :any] [:project-id :string]
   [:shout-id {:optional true} :string] [:task {:optional true} :string]
   [:parent-id {:optional true} :string] [:broadcast? {:optional true} [:= true]]
   [:to {:optional true} :string] [:context-id {:optional true} :string]
   [:ref {:optional true} :string] [:deliberate? {:optional true} [:= true]]])

(def ShoutData
  "What a shout carries: usually a map, but any value is accepted and judged
   by empty-shout?."
  [:or {:gen/elements [{:message "hi"} {:task "t" :to "ling-b"} {} nil "" {:directory "/x"}]} :map :any])

(def Verdict
  [:multi {:dispatch :delivered}
   [true [:map [:delivered [:= true]] [:shout-id :string]
          [:routing [:enum :direct :broadcast :spawner]]
          [:context-id {:optional true} :string] [:to {:optional true} :string]
          [:ref {:optional true} :string] [:broadcast-refused {:optional true} :keyword]
          [:to-unresolved {:optional true} :string]]]
   [false [:map {:closed true} [:delivered [:= false]] [:reason [:= :empty-payload]]]]])


(defn registry->messages
  "Project an agent-registry SNAPSHOT (agent-id -> entry) into piggyback rows.
   Pure. nil or {} -> ().

   Projection mirrors buffer-backbone-event! normalization so dual-path dedup
   keys remain shape-aligned (both paths carry :task and :shout-id when set).
   :parent-id / :broadcast? ride along — hive-mcp.channel.audience routes on
   them, and a projection that dropped them would silently broadcast. :to and
   :context-id ride along for the same reason one level up: :to is the DIRECTED
   address, so a projection that dropped it would turn a message meant for one
   peer back into a message for the whole audience.

   :deliberate? rides along because the digest reads it, and this projection is
   the LOCAL path — the one in use whenever the backbone is disconnected, which
   is the fallback and every cold run. It was missing here while the backbone
   path carried it, so the 2026-09-07 fix (a wave member's own shout folded
   into its turn telemetry) held on one of the two paths and not the other.
   Measured again 2026-09-15: two directed turns from the same peer collapsed
   into one row, so the recipient of a conversation lost a turn of it."
  [entries]
  (mapcat (fn [[agent-id entry]]
            (let [{:keys [messages]} (:data entry)]
              (for [{:keys [event-type message task timestamp project-id shout-id
                            parent-id broadcast? deliberate? to context-id ref]} messages]
                (cond-> {:agent-id agent-id
                         :event-type event-type
                         :message (or message task "")
                         :timestamp timestamp
                         :project-id (or project-id "global")}
                  shout-id (assoc :shout-id shout-id)
                  task (assoc :task task)
                  parent-id (assoc :parent-id parent-id)
                  broadcast? (assoc :broadcast? true)
                  to (assoc :to to)
                  context-id (assoc :context-id context-id)
                  ref (assoc :ref ref)
                  deliberate? (assoc :deliberate? true)))))
          entries))

(m/=> registry->messages [:=> [:cat RegistrySnapshot] [:sequential PiggybackRow]])

(defn- all-hivemind-messages
  "Piggyback source over the swarm's local message ring.

   Compat step while the swarm still lives behind hive-mcp.swarm.delegate: the
   agent registry is resolved on EVERY call, never captured at load, so this
   yields no rows when hive-agent is absent and sees a reloaded hive-agent on
   the next read."
  []
  (registry->messages (some-> (state/current-agent-registry) :atom deref)))

;; By VAR, so a reload of all-hivemind-messages is seen by the next read.
(piggyback/register-message-source! #'all-hivemind-messages)

(defn- event-type->slave-status
  "Map hivemind event type to valid DataScript slave status.
   Derives from event-registry — no hardcoded case statement."
  [event-type]
  (event-registry/slave-status event-type))

(defn shout-slave-status
  "Pure: the slave status a shout of `event-type` with `data` sets, or nil
   when the shout is `:status-neutral?` — an announcement ABOUT the agent
   (e.g. an ask timeout it already resumed from) rather than a transition
   OF it.

   Also nil for an event type the registry does not know. The registry's
   lookup defaults an unknown type to :idle, so a typo'd :working or :running
   used to report a mid-task ling as available; an unknown type now leaves
   the slave's status as it was. A nil type counts as unknown; it is checked
   first because the registry's validity check calls `name` on it."
  [event-type data]
  (when (and (not (:status-neutral? data))
             (some? event-type)
             (event-registry/valid-event-type? event-type))
    (event-type->slave-status event-type)))

;; nil for a status-neutral shout, a nil or unknown event type.
(m/=> shout-slave-status [:=> [:cat [:maybe EventType] :any] [:maybe :keyword]])

(def ^:const default-shout-message-cap
  "Fallback cap when config is unloaded or missing :hivemind/:shout-message-cap.
   One bad shout fans out across (per-agent ring × backbone × subscribers), so
   bound it aggressively. Override via config path [:hivemind :shout-message-cap]."
  2048)

(def ^:const ^:private ellipsis "…")

(defn- resolve-shout-cap
  "Pull :shout-message-cap from loaded config, fall back to default.
   Lazy requiring-resolve avoids circular dep at hivemind bootstrap."
  []
  (or (swallow/attempt-ex (when-let [f (requiring-resolve 'hive-mcp.config.core/get-in-config)]
          (f [:hivemind :shout-message-cap])))
      default-shout-message-cap))

(defn cap-message
  "Cap a shout payload string at `cap` characters. Pure helper.

   Behavior:
   - nil             → nil
   - \"\"              → \"\" (empty passes through)
   - (count s) ≤ cap → s  (under-cap passes through verbatim)
   - else            → (subs s 0 (- cap 3)) + \"…\"  (ellipsis suffix)

   Non-strings are `pr-str`'d first so accidental coll/map payloads are still
   bounded. Invariant: (count (cap-message s cap)) ≤ cap for any input when
   cap ≥ 3."
  ([v] (cap-message v (resolve-shout-cap)))
  ([v cap]
   (cond
     (nil? v) nil
     (and (string? v) (zero? (count v))) v
     :else
     (let [s (if (string? v) v (pr-str v))]
       (if (<= (count s) cap)
         s
         (let [head-n (max 0 (- cap 3))]
           (str (subs s 0 head-n) ellipsis)))))))

(m/=> cap-message
      [:function
       [:=> [:cat :any] [:maybe :string]]
       [:=> [:cat :any [:int {:min 3}]] [:maybe :string]]])

(defn- elide-message
  "Bound a shout's message to the configured cap, keeping what does not fit.

   `cap-message` truncates and the tail is gone. This stores the full body in
   the context store and puts its id in the text, so the reader pays for the
   head and can fetch the rest — same cost on the wire, nothing lost. Non-strings
   are pr-str'd first, as cap-message does; nil stays nil.

   -> {:text <what travels> :ref <ctx-id>} | {:text nil}"
  [m]
  (if (nil? m)
    {:text nil}
    (pref/elide! (if (string? m) m (pr-str m))
                 (resolve-shout-cap)
                 (fn [full] (ctx-store/context-put! full :tags #{"shout-payload"})))))

(defn- publish-shout-to-backbone!
  "Publish shout via IEventBackbone. Subscribers handle fanout.
   Uses requiring-resolve for bridge to avoid circular dep."
  [payload]
  (try
    (when-let [publish-fn (requiring-resolve 'hive-mcp.nats.bridge/publish-shout!)]
      (publish-fn payload))
    (catch Exception e
      (log/debug "[Backbone] Shout publish failed (non-fatal):" (.getMessage e)))))

(def ^:const local-origin
  "`:via` marker on a shout fanned out to in-process IDeliveryChannels by the
   process that emitted it. A backbone-republishing channel skips it: the
   emitter publishes to the backbone itself, exactly once."
  :local-origin)

(defn- fanout-shout-locally!
  "Fan a shout out to every in-process IDeliveryChannel, marked as local.
   Protocol-mediated — no hardcoded transport calls."
  [payload]
  (dc/fanout! (assoc payload :via local-origin)))

(defn- route-shout!
  "Deliver a shout to its readers: in-process channels ALWAYS, the backbone
   too when it is connected.

   The local fanout is not a fallback. The bridge drops the backbone's echo
   of our own publishes (self-publish gate), so a process that only
   published while connected never delivered its own shouts to its own
   in-process channels — every same-JVM reader went deaf the moment the
   backbone connected."
  [backbone payload]
  (fanout-shout-locally! payload)
  (when (eb/connected? backbone)
    (publish-shout-to-backbone! payload)))

(defn- blank-payload-value?
  "True iff `v` carries no signal: nil, empty string, or empty coll."
  [v]
  (cond
    (nil? v) true
    (string? v) (zero? (count v))
    (coll? v) (empty? v)
    :else false))

(m/=> blank-payload-value? [:=> [:cat :any] :boolean])

(defn empty-shout?
  "Predicate: would this shout carry a zero-information payload?

   A shout is considered empty when *all* of the following hold:
     1. `:task` is missing/nil/blank-string/empty-coll
     2. `:message` is missing/nil/blank-string/empty-coll
     3. The remainder of `data` (after stripping :task :message :directory
        :project-id) has no entries with meaningful values.

   Such shouts get rendered as `[] ()`-shaped no-ops in piggyback HIVEMIND
   blocks during high-throughput batch ops (kanban hygiene, wave dispatch
   side-effects, FSM phase shouts that race past payload assembly).

   `data` may be anything callers pass through — non-map values are treated
   as opaque (so non-nil, non-blank, non-empty data → not empty)."
  [data]
  (cond
    (nil? data) true
    (not (map? data)) (blank-payload-value? data)
    :else
    (let [residual (dissoc data :task :message :directory :project-id)]
      (and (blank-payload-value? (:task data))
           (blank-payload-value? (:message data))
           (every? blank-payload-value? (vals residual))))))

(m/=> empty-shout? [:=> [:cat :any] :boolean])

(defn resolve-shout-project-id
  "Project a shout is labelled with. Priority: explicit `:project-id` >
   vessel context > the resolved slave's `:slave/project-id` > the
   project of `directory` > \"global\". The slave row sits before the
   directory so a ling's shout carries its own project even when no vessel
   answers and the shout names no directory."
  [explicit vessel-pid slave-pid directory]
  (or explicit
      vessel-pid
      slave-pid
      (when directory (project-scope/get-current-project-id directory))
      "global"))

(m/=> resolve-shout-project-id
      [:=> [:cat [:maybe :string] [:maybe :string] [:maybe :string] [:maybe :string]]
       :string])

(defn status-write-needed
  "The `status` to write onto `slave`, or nil when there is nothing to
   write: no status, or the slave row already carries it."
  [slave status]
  (when (and status (not= status (:slave/status slave)))
    status))

(m/=> status-write-needed [:=> [:cat [:maybe :map] [:maybe :keyword]] [:maybe :keyword]])

(def ^:const ring-size
  "Messages kept per agent in the local piggyback ring."
  10)

(defn ring-append
  "Append `message` to an agent's ring `messages`, bounded at `size` rows.
   Pure.

   The new message is always kept. To make room, telemetry (rows without
   :deliberate?) is evicted first, oldest first; a deliberate row is
   evicted only when the older rows hold no telemetry, again oldest first.
   Order is preserved."
  ([messages message] (ring-append messages message ring-size))
  ([messages message size]
   (let [old (vec messages)
         over (- (count old) (dec size))]
     (if (<= over 0)
       (conj old message)
       (let [delib? #(boolean (:deliberate? %))
             drop-tel (min over (count (remove delib? old)))
             drop-delib (- over drop-tel)
             step (fn [[acc t d] m]
                    (cond
                      (and (not (delib? m)) (pos? t)) [acc (dec t) d]
                      (and (delib? m) (pos? d)) [acc t (dec d)]
                      :else [(conj acc m) t d]))]
         (conj (first (reduce step [[] drop-tel drop-delib] old)) message))))))

(m/=> ring-append
      [:function
       [:=> [:cat [:maybe [:sequential RingMessage]] RingMessage] [:vector RingMessage]]
       [:=> [:cat [:maybe [:sequential RingMessage]] RingMessage pos-int?]
        [:vector RingMessage]]])

(defn- shout-addressing
  "Routing half of the collect stage. Routing is DECIDED, not taken from
   whoever set the flag: a broadcast without an admissible argument is
   downgraded to its ordinary route rather than dropped
   (hive-mcp.channel.broadcast-policy).

   Whether the sender is METERED is decided here, not in the policy: identity
   lives at the call site. A coordinator lane addressing its own swarm is above
   the readers rather than beside them, and its directives drive a wave, so
   metering it would let a busy wave silence its own scheduler. Peers are
   metered, because peers are what the budget exists to keep from repeating an
   admissible reason.

   A `to` nobody answers to is the ONE way directed addressing can lose a
   message outright. Routing is deliberately NOT changed on that evidence: the
   roster is authoritative about slaves and silent about coordinator lanes and
   peers registered elsewhere, so downgrading on it would break valid delivery
   to catch a typo. The verdict reports it instead (:to-unresolved), in the
   same tool result the sender reads."
  [agent-id data project-id now]
  (let [metered? (not (audience/coordinator-reader? agent-id))
        routed   (bpolicy/apply-policy
                  (select-keys data [:broadcast? :broadcast-reason :to])
                  (when metered?
                    {:recent-broadcasts (bledger/spent-recently project-id now)}))
        to       (some-> (:to routed) str)]
    {:metered?          metered?
     :to                to
     :broadcast?        (boolean (:broadcast? routed))
     :broadcast-reason  (:broadcast-reason routed)
     :broadcast-refused (:broadcast-refused routed)
     :to-unresolved?    (boolean
                         (when to
                           (and (nil? (queries/get-slave-by-name-or-id to))
                                (not (audience/coordinator-reader? to)))))
     ;; A2A contextId. A directed message with no context gets one, so the two
     ;; peers have a handle to continue the exchange under. Telemetry and
     ;; broadcasts get none: nothing will ever be threaded to them.
     :context-id        (or (some-> (:context-id data) str)
                            (when to (a2a/new-context-id)))}))

(defn- shout-payload
  "Payload half of the collect stage: bound what one shout costs a reader.
   One bad shout can otherwise pollute the per-agent ring AND every backbone
   subscriber. The message keeps its tail under a context id; the task, being a
   label rather than a body, is still truncated."
  [data]
  (let [elided (elide-message (:message data))]
    {:capped-message (:text elided)
     :payload-ref    (:ref elided)
     :capped-task    (cap-message (:task data))
     :payload-data   (dissoc data :task :message :directory :project-id
                             :parent-id :broadcast? :broadcast-reason
                             :deliberate? :to :context-id :status-neutral?)}))

(defn- collect-shout-context
  "Collect stage of a shout: every ambient read (slave row, IVessel context,
   broadcast ledger, context store) resolved once into a ShoutContext map."
  [agent-id data now]
  (let [slave (queries/get-slave-by-name-or-id agent-id)
        slave-id (or (:slave/id slave) agent-id)
        ;; IVessel resolution: the formal answer to the project-id coupling
        ;; bug (vessel owns context). Priority: explicit > vessel > slave row
        ;; > directory > global.
        vessel-ctx (vessel/resolve-agent-context slave-id)
        project-id (resolve-shout-project-id
                    (:project-id data)
                    (:project-id vessel-ctx)
                    (:slave/project-id slave)
                    (:directory data))]
    (merge
     {:slave       slave
      :slave-id    slave-id
      :project-id  project-id
      ;; Spawner identity — the reader whose context this shout enters when
      ;; nothing more specific addresses it (hive-mcp.channel.audience routes
      ;; on it). Explicit wins so a caller with no DataScript row can still
      ;; address its reader.
      :parent-id   (or (:parent-id data) (:slave/parent slave))
      ;; A shout the agent CHOSE to make, as opposed to runtime telemetry
      ;; emitted on its behalf; the piggyback digest never collapses it.
      :deliberate? (boolean (:deliberate? data))
      :title (or (:title data) (presence-hooks/title-for-agent agent-id))}
     (shout-addressing agent-id data project-id now)
     (shout-payload data))))

(defn shout-routing-extras
  "Pure: the optional routing keys a shout message carries, identical on the
   ring row and the backbone payload. Only set keys appear."
  [{:keys [parent-id broadcast? broadcast-reason to context-id payload-ref deliberate?]}]
  (cond-> {}
    parent-id        (assoc :parent-id parent-id)
    broadcast?       (assoc :broadcast? true)
    broadcast-reason (assoc :broadcast-reason broadcast-reason)
    to               (assoc :to to)
    context-id       (assoc :context-id context-id)
    payload-ref      (assoc :ref payload-ref)
    deliberate?      (assoc :deliberate? true)))

(m/=> shout-routing-extras [:=> [:cat :map] :map])

(defn shout-ring-message
  "Pure: the row appended to the sender's local piggyback ring."
  [{:keys [project-id capped-task capped-message payload-data] :as sctx}
   event-type shout-id now]
  (cond-> (merge {:event-type event-type
                  :timestamp now
                  :project-id project-id
                  :shout-id shout-id
                  :data payload-data}
                 (shout-routing-extras sctx))
    (or (:title sctx) (some-> payload-data :title))
    (assoc :title (or (:title sctx) (:title payload-data)))
    capped-task (assoc :task capped-task)
    capped-message (assoc :message capped-message)))

(m/=> shout-ring-message [:=> [:cat :map :any :string :int] RingMessage])

(defn shout-backbone-payload
  "Pure: the flat, self-contained payload fanned out to channels and the
   backbone. No internal references; :shout-id enables cross-path dedup (the
   ring and the backbone deliver the same shout)."
  [{:keys [project-id capped-task capped-message payload-data] :as sctx}
   agent-id event-type shout-id now]
  (cond-> (merge {:agent-id agent-id
                  :event-type event-type
                  :timestamp now
                  :project-id project-id
                  :shout-id shout-id
                  :message capped-message
                  :task capped-task
                  :data payload-data}
                 (shout-routing-extras sctx))
    (or (:title sctx) (some-> payload-data :title))
    (assoc :title (or (:title sctx) (:title payload-data)))))

(m/=> shout-backbone-payload [:=> [:cat :map :string :any :string :int] :map])

(defn shout-verdict
  "Pure: the routing verdict a delivered shout answers with."
  [{:keys [to broadcast? context-id payload-ref broadcast-refused to-unresolved?]} shout-id]
  (cond-> {:delivered true
           :shout-id  shout-id
           :routing   (cond to :direct broadcast? :broadcast :else :spawner)}
    context-id        (assoc :context-id context-id)
    to                (assoc :to to)
    payload-ref       (assoc :ref payload-ref)
    broadcast-refused (assoc :broadcast-refused broadcast-refused)
    to-unresolved?    (assoc :to-unresolved to)))

(m/=> shout-verdict [:=> [:cat :map :string] [:map [:delivered [:= true]]]])

(defn- charge-broadcast!
  "Charge the budget — only for a broadcast the policy ADMITTED. A refused one
   costs the readers nothing, so charging for it would let a rejected request
   push a later legitimate one over the edge."
  [{:keys [metered? broadcast? project-id]} now]
  (when (and metered? broadcast?)
    (bledger/record-broadcast! project-id now)))

(defn- append-to-ring!
  "Local state, always (bounded-atom for piggyback reads). ONE swap, not a read
   then a put: two shouts from the same sender in flight together (a release
   waking two waiters, both sent as the releaser) would each read the old ring
   and the second put would drop the first message. The ring is resolved per
   call, never captured at load, so a reloaded hive-agent is written to rather
   than a stale atom."
  [agent-id message now]
  (when-let [ring (state/current-agent-registry)]
    (bounded-swap! ring
                   (fn [entries]
                     (let [messages (or (get-in entries [agent-id :data :messages]) [])]
                       (assoc entries agent-id
                              {:data {:messages (ring-append messages message)
                                      :last-seen now}
                               :created-at (or (get-in entries [agent-id :created-at]) now)
                               :last-accessed now}))))))

(defn- write-slave-status!
  "DataScript slave status — unless the shout is status-neutral, or the slave
   already carries that status (every write is a datascript tx that also
   notifies slave-index subscribers; a progress shout stream would otherwise
   rewrite :working on every shout)."
  [{:keys [slave slave-id]} event-type data]
  (when-let [status (status-write-needed slave
                                         (and slave (shout-slave-status event-type data)))]
    (proto/update-slave! registry/default-registry slave-id {:slave/status status})))

(defn- log-shout!
  [agent-id event-type {:keys [project-id to broadcast? to-unresolved?]}]
  (log/info "Hivemind shout:" agent-id event-type "project:" project-id
            (cond to (str "-> " to) broadcast? "-> ALL" :else ""))
  (when to-unresolved?
    (log/warn "Hivemind shout addressed to an unknown recipient:" to
              "- no reader may match it")))

(defn- shout!*
  "Internal shout implementation — assumes payload has been validated
   non-empty by `shout!`. Returns the routing verdict map.

   Pipeline: collect context -> pure message/payload/verdict stages -> ordered
   boundary writes (budget, ring, slave status, fanout, log)."
  [agent-id event-type data]
  (let [now      (System/currentTimeMillis)
        shout-id (str (random-uuid))
        sctx     (collect-shout-context agent-id data now)]
    (charge-broadcast! sctx now)
    (append-to-ring! agent-id (shout-ring-message sctx event-type shout-id now) now)
    (write-slave-status! sctx event-type data)
    ;; Local fanout always, backbone publish when connected.
    (route-shout! (eb/get-backbone)
                  (shout-backbone-payload sctx agent-id event-type shout-id now))
    (log-shout! agent-id event-type sctx)
    (shout-verdict sctx shout-id)))

(defn shout-with-verdict!
  "Send a hivemind message and report HOW it was routed.

   `data` may carry, beyond the payload keys:
     :to               address ONE peer. The message reaches that agent and
                       nobody else — not the coordinator, not the sender's
                       spawner. This is the cheap path and the default choice
                       for anything that concerns one peer.
     :context-id       continue an existing A2A conversation. A directed
                       message without one starts a conversation and the
                       verdict carries the new id.
     :broadcast?       ask to reach every reader.
     :broadcast-reason the argument for it, from
                       hive-mcp.channel.broadcast-policy/admissible-reasons.
                       Without an admissible one the broadcast is REFUSED and
                       the message is delivered by its ordinary route instead;
                       :broadcast-refused on the verdict says why.

   A broadcast passes two gates, not one. An admissible reason is not a
   standing permission to repeat it: a peer sender is metered per project over
   a sliding window (hive-mcp.channel.broadcast-ledger), and past the budget
   the verdict comes back :broadcast-refused :budget-exhausted, downgraded to
   its ordinary route like any other refusal. A :halt is exempt from the
   volume gate; a coordinator lane is not metered at all.

   -> {:delivered true :routing :direct|:broadcast|:spawner :shout-id s
       :context-id s? :to s? :ref s? :broadcast-refused kw?}
   -> {:delivered false :reason :empty-payload} when the shout carries no signal."
  [agent-id event-type data]
  (if (empty-shout? data)
    (do
      (log/debug "Hivemind shout suppressed (empty payload):"
                 agent-id event-type)
      {:delivered false :reason :empty-payload})
    (shout!* agent-id event-type data)))

(m/=> shout-with-verdict! [:=> [:cat AgentId EventType ShoutData] Verdict])

(defn shout!
  "Broadcast a message to the hivemind coordinator.

   M1 Architecture (protocol-first):
   - Local state (atom + DataScript) updated synchronously
   - Always: local fanout via IDeliveryChannel registry (:via :local-origin)
   - If backbone connected: also a single publish for OTHER processes (this
     process drops its own echo at the bridge)
   - Domain events (:ling/completed) are NOT dispatched here — callers
     that need domain side-effects dispatch them explicitly. This avoids
     a feedback loop: shout! → :ling/completed handler → :shout effect → shout!

   Empty-payload guard (kanban-hygiene-2026-04-27):
   - If the shout carries no task/message/data signal (`empty-shout?` true),
     it is suppressed with a debug log and `false` is returned. This prevents
     the `[] ()` no-op shouts observed during bulk-close cascades where
     side-effect chains race past payload assembly. Callers wanting telemetry
     for the no-op transition should pass at minimum a non-blank :message.

   Returns true/false. A caller that needs to know HOW the message was routed
   — whether a broadcast was admitted, what contextId a directed message
   opened — calls `shout-with-verdict!` instead; this stays boolean because
   every existing caller treats it as one."
  [agent-id event-type data]
  (boolean (:delivered (shout-with-verdict! agent-id event-type data))))

(m/=> shout! [:=> [:cat AgentId EventType ShoutData] :boolean])

(defn- asker-parent-id
  "Spawner of `agent-id` per the slave registry, or nil when unknown."
  [agent-id]
  (swallow/attempt-ex (:slave/parent (queries/get-slave-by-name-or-id agent-id))))

;; =============================================================================
;; Ask: moved to hive-agent.swarm.hivemind.ask. These delegate there and hand
;; it the host ports, so the logic lives in the addon and core keeps the API.
;; =============================================================================

(defn- ask-impl [sym]
  (delegate/resolve-var "hive-agent.swarm.hivemind.ask" sym))

(defn- ask-popup
  "The native popup port: hive-notify's backend race, when hive-notify is on
   the classpath and [:hivemind :ask-popup?] is not false. Resolved per call,
   so neither a missing library nor a reload breaks an ask."
  []
  (let [enabled? (try (not (false? ((requiring-resolve 'hive-mcp.config.core/get-in-config)
                                    [:hivemind :ask-popup?])))
                      (catch Exception _ true))]
    (when enabled?
      (swallow/attempt (requiring-resolve 'hive-notify.registry/ask-first!)))))

(defn- ask-ports
  "The host effects an ask needs. Each is read through its var at call time,
   so a test's with-redefs still reaches it."
  []
  {:asks state/pending-asks
   :broadcast! (fn [event] (channel/broadcast! event))
   :shout! (fn [agent-id event-type data] (shout! agent-id event-type data))
   :parent-of asker-parent-id
   :prompt! (ask-popup)})

(defn pending-ask-entry
  {:arglists '([{:keys [agent-id question options response-chan project-id parent-id asked-at
                        context expects cc]}])}
  [& args]
  (apply (ask-impl 'pending-ask-entry) args))

;; Shim over hive-agent.swarm.hivemind.ask; the entry it builds is the addon's.
(m/=> pending-ask-entry [:=> [:cat [:map [:agent-id {:optional true} :any] [:question {:optional true} :any]]] :map])

(defn ask-timeout-shout
  {:arglists '([ask-id entry timeout-ms])}
  [& args]
  (apply (ask-impl 'ask-timeout-shout) args))

(m/=> ask-timeout-shout [:=> [:cat :string :map nat-int?] :map])

(defn ask!
  "Ask the human, blocking until an answer or the timeout. Opts :timeout-ms,
   :project-id, :parent-id, :context (what the human reads first), :expects
   (:confirm | :choice | :text) and :cc (agents also told the answer); see
   hive-agent.swarm.hivemind.ask/ask!."
  {:arglists '([agent-id question options & {:keys [timeout-ms project-id parent-id
                                                    context expects cc]}])}
  [& args]
  (apply (ask-impl 'ask!) (ask-ports) args))

;; Shim: blocks for the human's answer, or answers a timeout map.
(m/=> ask! [:=> [:cat AgentId :string [:maybe [:sequential :string]] [:* :any]] :any])

(defn respond-ask!
  "Answer pending ask `ask-id` with any string: an option, yes/no or typed
   text. The first answer wins; see hive-agent.swarm.hivemind.ask/respond-ask!."
  {:arglists '([ask-id answer & {:keys [by]}])}
  [& args]
  (apply (ask-impl 'respond-ask!) (ask-ports) args))

(m/=> respond-ask! [:=> [:cat :string :string [:* :any]] :any])

