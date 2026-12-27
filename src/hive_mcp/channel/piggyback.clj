(ns hive-mcp.channel.piggyback
  "Piggyback communication — instruction queue and message cursor for hivemind↔ling messaging.

   The instruction queue side of this namespace is now a thin facade over
   `hive-mcp.channel.instruction-store`, which owns the cross-process
   (NATS-backed) delivery logic. The public functions here keep their old
   signatures and single-process behavior unchanged; when a NATS-backed
   store has been installed (via server/init), they transparently route
   pushes through the backbone and pick up remote pushes via a wildcard
   subscription."
  (:require [clojure.spec.alpha :as s]
            [hive-mcp.channel.instruction-store :as istore]
            [hive-spi.swarm.guards :as guards]
            [taoensso.timbre :as log]
            [hive-mcp.channel.audience :as audience]
            [clojure.string :as str]
            [hive-dsl.context.identity :as ctx-id]
            [hive-mcp.channel.row-transforms :as row-transforms]
            [hive-mcp.channel.piggyback.sources :as sources]
            [hive-mcp.channel.lineage :as lineage]
            [malli.core :as m]
            [hive-mcp.resilience.swallow :as swallow]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; Specs for piggyback messages
(s/def ::agent-id string?)
(s/def ::a string?)  ; abbreviated agent-id
(s/def ::e string?)  ; event-type
(s/def ::m string?)  ; message
(s/def ::hivemind-message (s/keys :req-un [::a ::e ::m]))
(s/def ::messages (s/nilable (s/coll-of ::hivemind-message :kind vector?)))

;; Instruction Queue (hivemind → ling) ------------------------------------------
;;
;; The queues atom is the shared backing store for every IInstructionStore
;; implementation. Keeping it defonce'd here preserves compatibility for
;; any legacy callers that used to reach in directly; the store records
;; swap on this same atom.

(defonce ^{:doc "Map of agent-id -> [envelopes...]. Shared with instruction-store."}
  instruction-queues
  (atom {}))

(defonce ^:private default-local-store
  (istore/local-store instruction-queues))

(defn- current-store
  "Return the installed instruction store, or a default local one bound to
   `instruction-queues`. Side-effect-free."
  []
  (or (istore/get-store) default-local-store))

(def Row
  "One rendered hivemind row: author, event type, message, plus optional keys."
  [:map [:a :any] [:e :any] [:m :any]])

(def Rows
  "Rendered rows, oldest first."
  [:vector Row])

(def CursorKey
  "[reader-id project-id] cursor coordinate."
  [:tuple :any :string])

(defn clear-instruction-queues!
  "Clear instruction queues. Guarded — no-op if coordinator running."
  []
  (guards/when-not-coordinator
   "clear-instruction-queues! called"
   (istore/clear! (current-store))
   ;; Ensure the shared atom is empty even if a caller swapped stores
   ;; out from under us.
   (reset! instruction-queues {})))

(m/=> clear-instruction-queues! [:=> [:cat] :any])

(defn push-instruction!
  "Push an instruction to an agent's queue for piggyback delivery.
   Delegates to the active IInstructionStore — NATS-backed when running
   distributed, atom-only otherwise."
  [agent-id instruction]
  (istore/push! (current-store) agent-id instruction)
  ;; Preserve historical return shape (the atom's new value) for any
  ;; caller that relied on it.
  @instruction-queues)

(m/=> push-instruction! [:=> [:cat :any [:maybe :map]] istore/Queues])

(defn drain-instructions!
  "Drain all pending instructions for an agent, returning payloads in
   insertion order. Returns a vector (possibly empty)."
  [agent-id]
  (istore/drain! (current-store) agent-id))

(m/=> drain-instructions! [:=> [:cat :any] [:vector :any]])

(defn peek-instructions
  "Peek at pending instructions without draining. For debugging."
  [agent-id]
  (istore/peek* (current-store) agent-id))

(m/=> peek-instructions [:=> [:cat :any] [:vector :any]])

;; Message Source (injectable for DIP)

(defonce ^{:doc "Injected fn returning all hivemind messages."}
  message-source-fn
  (atom nil))

(defn register-message-source!
  "Fill the DEFAULT source slot, replacing whatever filled it.

   This is the single-slot API the swarm has always used (through
   IConversationStore/register-message-source!), and it is now just one entry
   of the open registry, `default-source-id`. A contributor that is not the
   swarm's own ring registers beside it with
   hive-mcp.channel.piggyback.sources/register! instead, and never displaces
   it. Pass a var (#'f) so a reload of f is seen by the next read."
  [source-fn]
  (reset! message-source-fn source-fn))

(m/=> register-message-source! [:=> [:cat [:maybe ifn?]] [:maybe ifn?]])

(def default-source-id
  "SourceId of the legacy single slot, `message-source-fn`."
  :piggyback.source/default)

;; The slot is registered BY VAR: the registry derefs #'message-source-fn and
;; then the atom on every read, so neither a reload of this ns nor a later
;; register-message-source! is missed. With nothing in the slot it yields no
;; rows, which is how core reads with the swarm absent.
(sources/register! default-source-id #'message-source-fn)

;; Backbone Buffer (events received via IDeliveryChannel from NATS backbone)
;; Dual-path: supplements atom-based message-source-fn with backbone-mediated events.

(def ^:private max-backbone-buffer-size
  "Maximum number of backbone-buffered messages before oldest are evicted."
  500)

(defonce ^{:doc "Vector of backbone-mediated messages for piggyback delivery.
  Dual-path: local shouts come via message-source-fn (atom), remote
  shouts arrive here via PiggybackChannel (IDeliveryChannel)."}
  backbone-buffer
  (atom []))

(defn buffer-backbone-event!
  "Buffer an event received from the NATS backbone for piggyback delivery.
   Normalizes to the same shape as message-source-fn output.
   Events with nil agent-id (e.g. coordinator tool-executed) are silently dropped.
   Preserves :shout-id for cross-path dedup when present, :parent-id /
   :broadcast? / :to so hive-mcp.channel.audience can route the remote path
   exactly as it routes the local one, :context-id so a remote message stays in
   its A2A conversation, :ref so an elided payload is still fetchable, and
   :deliberate? so the digest spares the remote path exactly as it spares the
   local one."
  [{:keys [agent-id event-type message task timestamp project-id shout-id
           parent-id broadcast? deliberate? to context-id ref]}]
  (when agent-id
    (let [normalized (cond-> {:agent-id    agent-id
                              :event-type  event-type
                              :message     (or message task "")
                              :task        task
                              :timestamp   (or timestamp (System/currentTimeMillis))
                              :project-id  (or project-id "global")}
                       shout-id (assoc :shout-id shout-id)
                       parent-id (assoc :parent-id parent-id)
                       broadcast? (assoc :broadcast? true)
                       to (assoc :to to)
                       context-id (assoc :context-id context-id)
                       ref (assoc :ref ref)
                       deliberate? (assoc :deliberate? true))]
      (swap! backbone-buffer
             (fn [buf]
               (let [updated (conj buf normalized)]
                 (if (> (count updated) max-backbone-buffer-size)
                   (subvec updated (- (count updated) max-backbone-buffer-size))
                   updated))))
      (log/debug "piggyback: buffered backbone event from" agent-id
                 (name (or event-type :unknown))))))

(m/=> buffer-backbone-event! [:=> [:cat [:map [:agent-id {:optional true} :any]]] :nil])

(defn clear-backbone-buffer!
  "Clear backbone buffer. For testing."
  []
  (reset! backbone-buffer []))

(m/=> clear-backbone-buffer! [:=> [:cat] [:vector {:max 0} :any]])

(defn- dedupe-messages
  "Remove duplicate messages using :shout-id (idempotency key) when present,
   falling back to [agent-id timestamp event-type-name] composite key.
   Preserves insertion order (source-fn messages take precedence).

   The shout-id approach is needed because the atom path stores event-type
   as a keyword while the NATS/backbone path deserializes it as a string —
   the old composite key missed these cross-path duplicates."
  [msgs]
  (let [seen (volatile! #{})]
    (filterv (fn [msg]
               (let [k (or (:shout-id msg)
                           [(:agent-id msg)
                            (:timestamp msg)
                            (some-> (:event-type msg) name)])]
                 (if (@seen k)
                   false
                   (do (vswap! seen conj k) true))))
             msgs)))

(defn- merged-messages
  "Merge rows from every registered piggyback source with the backbone buffer,
   deduplicated. Source rows take precedence (appear first in concat).

   Sources come from the open registry in hive-mcp.channel.piggyback.sources;
   this reader names none of them. A source that throws is rescued there and
   contributes nothing to this read, so a missing or broken contributor (the
   swarm addon absent, say) never fails the tools/call this read rides on."
  []
  (let [source-msgs   (sources/collect-messages)
        backbone-msgs @backbone-buffer]
    (dedupe-messages (concat source-msgs backbone-msgs))))

;; Message Cursors (per-agent-per-project read tracking)

(defonce ^{:doc "Map of [agent-id project-id] -> last-read-timestamp for cursor isolation."}
  agent-read-cursors
  (atom {}))

(defonce ^{:doc "Monotonic counter for message IDs. Incremented atomically."}
  message-id-counter
  (atom 0))

(defn next-message-id!
  "Generate next monotonic message ID. Thread-safe."
  []
  (swap! message-id-counter inc))

(m/=> next-message-id! [:=> [:cat] pos-int?])

(s/def ::session-id (s/nilable string?))

(s/def ::context-id (s/nilable string?))

(s/def ::project-id (s/nilable string?))

(s/def ::additional-project-ids (s/nilable (s/coll-of string? :kind set?)))

(s/fdef get-messages
  :args (s/cat :agent-id ::agent-id
               :kwargs (s/keys* :opt-un [::project-id ::additional-project-ids
                                         ::session-id ::context-id]))
  :ret ::messages)

(defn- config-value
  "Read a config path, nil on any failure. Lazy requiring-resolve keeps the
   channel layer free of a load-time dep on config bootstrap."
  [path]
  (swallow/attempt-ex (when-let [f (requiring-resolve 'hive-mcp.config.core/get-in-config)]
      (f path))))

(defn spawner-routing?
  "Is HIVEMIND delivery addressed to the SPAWNER (default) rather than
   broadcast project-wide? Set [:hivemind :piggyback-routing] to :project —
   or the string \"project\" — to restore the legacy broadcast."
  []
  (not (contains? #{:project "project"} (config-value [:hivemind :piggyback-routing]))))

(m/=> spawner-routing? [:=> [:cat] :boolean])

(defn progress-digest?
  "Are :progress bursts collapsed into one row per agent? Default true;
   [:hivemind :progress-digest] false renders every turn verbatim."
  []
  (not (false? (config-value [:hivemind :progress-digest]))))

(m/=> progress-digest? [:=> [:cat] :boolean])

(defn unowned-global-opt-in?
  "Do coordinator sessions receive ROOT-level shouts that belong to no
   project and to no lineage (a \"team:<id>\" runner, a parentless ling in
   project \"global\")? Default false: such a shout reaches nobody, so one
   window never reads another window's swarm. Set
   [:hivemind :unowned-global] to :deliver (or \"deliver\") to opt in."
  []
  (contains? #{:deliver "deliver"} (config-value [:hivemind :unowned-global])))

(m/=> unowned-global-opt-in? [:=> [:cat] :boolean])

(def progress-fold-key
  "Reserved row-transform key of core's built-in default policy, the
   :progress fold, :hivemind.rows/00-progress-fold. It is a CORE transform
   (hive-mcp.channel.row-transforms/register-core-transform!), so it runs
   before every registered transform whatever their keys sort as, and no
   extension registered or deregistered under this key replaces or removes
   it. Built with `keyword` because the reader refuses a literal whose name
   starts with a digit."
  (keyword "hivemind.rows" "00-progress-fold"))

(defn- progress-fold
  "Core's default row transform: hive-mcp.channel.audience/digest, gated by
   [:hivemind :progress-digest]. The flag is read on every call rather than
   at registration, so flipping it in config takes effect on the next read,
   exactly as it did before the fold moved behind the seam."
  [rows _read-ctx]
  (if (progress-digest?)
    (audience/digest rows)
    rows))

(defn register-default-row-transforms!
  "Install core's default row transforms as core transforms. Idempotent.
   Runs at load time. They live outside the extension registry, so an
   :hive/extensions halt (which clears that registry) does not remove them."
  []
  (row-transforms/register-core-transform! progress-fold-key #'progress-fold))

(m/=> register-default-row-transforms! [:=> [:cat] :any])

(register-default-row-transforms!)

(defn- scoped-id-fn
  "A 1-arg composer from a bare agent name to this read's project-scoped
   reader id, or nil when the read carries no project scope."
  [project-id]
  (when project-id
    (let [pscope (ctx-id/parse-project-scope project-id)]
      (fn [id]
        (ctx-id/make-piggyback-agent-id (ctx-id/parse-caller-id id) pscope)))))

(def ^:private Msg
  [:map [:timestamp number?]])

(def ^:private CursorWindow
  [:map
   [:project-key [:tuple :any :string]]
   [:global-key [:tuple :any [:= "global"]]]
   [:in-context [:vector Msg]]
   [:max-global [:maybe number?]]
   [:max-project [:maybe number?]]])

(defn- global-msg? [msg] (= "global" (:project-id msg)))

(defn- cursor-window
  "Promote: what one read may see under CURSORS, and how far it moves them.

   A global shout is judged against the session's global cursor; a project
   shout against the reader's [agent project] cursor, and only when its
   project is one the read accepts. The survivors are sorted by timestamp
   and, when the read names a :context-id, narrowed to that conversation.

   The maxima are taken over everything the project AND context filters
   accepted, NOT only over what this reader is addressed by; otherwise a
   shout dropped by the audience filter would be re-examined forever. They
   must NOT advance over a conversation this read excluded, which is still
   wanted by a later read."
  [agent-id {:keys [project-id additional-project-ids session-id context-id]} cursors all-msgs]
  (let [project-key    [agent-id (or project-id "global")]
        global-key     [(or session-id agent-id) "global"]
        project-cursor (get cursors project-key 0)
        global-cursor  (get cursors global-key 0)
        accepted-pids  (cond-> #{}
                         project-id (conj project-id)
                         (seq additional-project-ids) (into additional-project-ids))
        fresh?   (fn [{:keys [timestamp] :as msg}]
                   (if (global-msg? msg)
                     (> timestamp global-cursor)
                     (and (contains? accepted-pids (:project-id msg))
                          (> timestamp project-cursor))))
        new-msgs (->> all-msgs (filter fresh?) (sort-by :timestamp) vec)
        in-context (if context-id
                     (filterv #(= context-id (:context-id %)) new-msgs)
                     new-msgs)
        max-ts   (fn [msgs] (when (seq msgs) (apply max (map :timestamp msgs))))]
    {:project-key project-key
     :global-key  global-key
     :in-context  in-context
     :max-global  (max-ts (filter global-msg? in-context))
     :max-project (max-ts (remove global-msg? in-context))}))

(defn- message->row
  "Pipeline: the row a reader sees for one message. :ts and :deliberate? ride
   along only as far as the transform chain, which is the one stage that
   reads them. :to is deliberately NOT rendered: a directed message reaches
   its recipient and nobody else, so its mere arrival says who it is for."
  [{:keys [agent-id event-type message task deliberate? context-id ref timestamp]}]
  (cond-> {:a agent-id
           :e (if (keyword? event-type) (name event-type) event-type)
           :m message
           :ts timestamp}
    task (assoc :t task)
    context-id (assoc :ctx context-id)
    ref (assoc :ref ref)
    deliberate? (assoc :deliberate? true)))

(m/=> cursor-window [:=> [:cat :any [:maybe :map] [:map-of :any number?] [:sequential Msg]]
                     CursorWindow])
(m/=> message->row [:=> [:cat :map] [:map [:a :any] [:e :any] [:m :any] [:ts :any]]])

(defn get-messages
  "Get new hivemind messages since last call for this agent+project.

   Stages: merged-messages (Collect), cursor-window (Promote), the audience
   filter, message->row and the transform chain (Pipeline), and the cursor
   swap! (Boundary).
   Dual-path: merges messages from atom-based source and backbone buffer.

   Five stages, in order: cursor -> project -> context -> audience ->
   transforms. Peer-traffic rows are appended after the last stage.

   CURSOR is per [reader project], with one exception that is the whole
   point: a \"global\" shout is read against ONE cursor per SESSION, whatever
   project the read asked for. Every project-scoped read accepts global
   shouts, so with a cursor per project each first read under a new
   project-id (a git call against another repo, a kanban call for a sibling)
   replayed the entire global history from timestamp 0: the repeating-shouts
   symptom of kanban 20260519145332-0c5878a5, measured again 2026-09-07 when
   two commits in two repos each redelivered 54 wave shouts, and again
   2026-09-14 when one window re-read 30 wave shouts once per repo it
   touched. The reader id the MCP lane derives already carries the project
   (\"coordinator:7-hive\"), so the global cursor is keyed by :session-id,
   the caller without its project, when the caller supplies one; a caller
   that does not is keyed by its reader id as before.

   CONTEXT scopes a read to ONE A2A conversation (`:context-id`). It is opt-in:
   without it every conversation is read, exactly as before. Cursors advance
   over what the CONTEXT filter accepted, never over what it excluded —
   otherwise a read scoped to one conversation would silently consume the
   messages of every other one.

   AUDIENCE is what keeps one ling's turns out of every other ling's context.
   A message that names a recipient (`:to`) reaches THAT agent and nobody
   else; absent one, it reaches the agent that spawned its author (see
   hive-mcp.channel.audience). Set config [:hivemind :piggyback-routing] to
   :project to restore the legacy project-wide broadcast.

   TRANSFORMS reshape the rows the reader earned: every extension registered
   under a \"hivemind.rows\" key, in sorted key order (see
   hive-mcp.channel.row-transforms for the contract). They run after the
   cursor maxima are computed, so no transform can move a cursor, and they
   see :ts and :deliberate?, which are both stripped from every row once the
   chain is done. Core's own default is the first link,
   :hivemind.rows/00-progress-fold: it collapses a burst of per-turn :progress
   rows from one agent into a single row carrying the count, so the reader
   learns the state without reading the transcript. A row the agent shouted
   DELIBERATELY (through the hivemind tool, carried as :deliberate?) is never
   collapsed: measured 2026-09-07, a wave member's own `hivemind shout` was
   folded into the runtime's `bb-ling turn 2` telemetry row and the reader
   never saw what the member said. Disable the fold via
   [:hivemind :progress-digest] false.

   Directed peer traffic never enters a coordinator's context — that omission
   is the saving directed addressing exists for. So a coordinator reader also
   gets `peer-traffic-digest` rows: one line per conversation saying how many
   turns passed between whom, and the contextId to read them by. It keeps
   supervision without paying for the transcript. These rows are appended
   after the transforms and never pass through them.

   Options:
     :project-id              - Primary project scope for filtering
     :additional-project-ids  - Set of extra project-ids to include (for cross-project
                                descendant shouts). Messages from these projects are
                                included alongside the primary project's messages.
     :session-id              - The caller id without its project suffix; owns the
                                global cursor. Defaults to the reader id.
     :context-id              - Read only this A2A conversation."
  [agent-id & {:keys [project-id session-id context-id] :as opts}]
  (when (and (nil? project-id) (not= agent-id "coordinator"))
    (log/warn "Agent" agent-id "reading hivemind without project-id - using global cursor"))
  (let [all-msgs (merged-messages)]
    (when (seq all-msgs)
      (let [{:keys [project-key global-key in-context max-global max-project]}
            (cursor-window agent-id opts @agent-read-cursors all-msgs)
            addressed (if (spawner-routing?)
                        (audience/filter-messages agent-id (lineage/with-parents all-msgs in-context) (scoped-id-fn project-id) {:global-opt-in? (unowned-global-opt-in?)})
                        in-context)
            peer-rows (if (spawner-routing?)
                        (audience/peer-traffic-digest agent-id (lineage/with-parents all-msgs in-context))
                        [])
            ;; :ts and :deliberate? ride along only as far as the transform
            ;; chain, which is the one stage that reads them; the row a reader
            ;; sees never carries either. :to is deliberately NOT rendered: a
            ;; directed message reaches its recipient and nobody else, so its
            ;; mere arrival says who it is for, and spelling that out again is
            ;; tokens for nothing.
            formatted-msgs (mapv message->row addressed)
            transformed (row-transforms/apply-transforms
                         formatted-msgs
                         {:reader agent-id
                          :project-id project-id
                          :session-id session-id
                          :context-id context-id})
            rows (into (mapv #(dissoc % :deliberate? :ts) transformed) peer-rows)]
        (when max-global
          (swap! agent-read-cursors assoc global-key max-global))
        (when max-project
          (swap! agent-read-cursors assoc project-key max-project))
        (when (seq rows)
          rows)))))

(m/=> get-messages [:=> [:cat :any [:* :any]] [:maybe Rows]])

(defn fetch-history
  "Get hivemind messages without marking as read.
   Dual-path: merges messages from atom-based source and backbone buffer.

   Options: :since (exclusive timestamp, default 0), :limit (default 100),
   :project-id (that project plus global shouts), :agent-id (only that
   author's shouts)."
  [& {:keys [since limit project-id agent-id] :or {since 0 limit 100}}]
  (->> (merged-messages)
       (filter (fn [msg]
                 (and (> (:timestamp msg) since)
                      (or (nil? project-id)
                          (= (:project-id msg) project-id)
                          (= (:project-id msg) "global"))
                      (or (nil? agent-id)
                          (= agent-id (:agent-id msg))))))
       ;; Sort by timestamp BEFORE map for consistent FIFO order
       (sort-by :timestamp)
       (take limit)
       (mapv (fn [{:keys [agent-id event-type message task timestamp project-id]}]
               (cond-> {:a agent-id
                        :e (if (keyword? event-type)
                             (name event-type)
                             event-type)
                        :m message
                        :ts timestamp
                        :p project-id}
                 task (assoc :t task))))))

(m/=> fetch-history [:=> [:cat [:* :any]] Rows])

(defn fetch-conversation
  "Every message of one A2A conversation, oldest first, WITHOUT moving any cursor.

   This is the other half of directed addressing. A coordinator is deliberately
   not shown directed traffic; it is shown a `peer-traffic-digest` row naming
   the contextId instead. That row is only worth its characters if the id it
   names can actually be redeemed, so this is the redemption: pass the id, get
   the exchange.

   Reading is not receiving, so no cursor advances. Two reads of the same
   conversation answer the same thing, and reading one here does not hide a
   message from the ordinary drain."
  [context-id & {:keys [limit] :or {limit 100}}]
  (when-not (str/blank? (str context-id))
    (->> (merged-messages)
         (filter #(= context-id (:context-id %)))
         (sort-by :timestamp)
         (take limit)
         (mapv (fn [{:keys [agent-id event-type message task timestamp to ref]}]
                 (cond-> {:a agent-id
                          :e (if (keyword? event-type) (name event-type) event-type)
                          :m message
                          :ts timestamp}
                   to (assoc :to to)
                   task (assoc :t task)
                   ref (assoc :ref ref)))))))

(m/=> fetch-conversation [:=> [:cat :any [:* :any]] [:maybe Rows]])

(defn reset-cursor!
  "Reset read cursor for an agent+project. Next get-messages returns all messages.

   Arguments:
   - agent-id: Agent identifier
   - :project-id: Optional project-id. When provided, resets only that
     project's cursor. When nil, resets the 'global' cursor."
  [agent-id & {:keys [project-id]}]
  (let [effective-project (or project-id "global")
        cursor-key [agent-id effective-project]]
    (swap! agent-read-cursors dissoc cursor-key)))

(m/=> reset-cursor! [:=> [:cat :any [:* :any]] [:map-of CursorKey :int]])

(defn reset-all-cursors!
  "Reset all read cursors. For testing/debugging."
  []
  (reset! agent-read-cursors {}))

(m/=> reset-all-cursors! [:=> [:cat] [:map-of {:max 0} :any :any]])

(defn evict-stale-cursors!
  "Evict cursors that haven't been read for longer than max-age-ms.
   Called during catchup to prevent unbounded cursor atom growth from
   dead coordinator instances (each bb-mcp restart created a new instance-id).

   Returns count of evicted entries."
  [max-age-ms]
  (let [now (System/currentTimeMillis)
        cutoff (- now max-age-ms)
        stale-keys (->> @agent-read-cursors
                        (filter (fn [[_k ts]] (< ts cutoff)))
                        (map first)
                        vec)]
    (when (seq stale-keys)
      (swap! agent-read-cursors #(apply dissoc % stale-keys))
      (log/info "piggyback: evicted" (count stale-keys) "stale cursors older than"
                (quot max-age-ms 60000) "min"))
    (count stale-keys)))

(m/=> evict-stale-cursors! [:=> [:cat number?] [:int {:min 0}]])

(defn adopt-cursor!
  "Adopt another caller's cursor position for a project.
   Used when a coordinator restarts (new instance-id) to inherit the
   cursor position from the previous instance, preventing re-delivery.

   Returns the adopted cursor timestamp, or nil if no donor found."
  [new-caller-id project-id]
  (let [effective-project (or project-id "global")
        new-key [new-caller-id effective-project]
        ;; Find the most recent cursor from any coordinator for this project
        best-donor (->> @agent-read-cursors
                        (filter (fn [[[aid proj] _ts]]
                                  (and (= proj effective-project)
                                       (not= aid new-caller-id)
                                       (clojure.string/starts-with? aid "coordinator:"))))
                        (sort-by val >)
                        first)]
    (when-let [[_donor-key donor-ts] best-donor]
      ;; Only adopt if we don't already have a cursor (or ours is older)
      (let [current-ts (get @agent-read-cursors new-key 0)]
        (when (> donor-ts current-ts)
          (swap! agent-read-cursors assoc new-key donor-ts)
          (log/info "piggyback: adopted cursor from" (first _donor-key)
                    "→" new-caller-id "at ts" donor-ts)
          donor-ts)))))

(m/=> adopt-cursor! [:=> [:cat :any [:maybe :string]] [:maybe :int]])
