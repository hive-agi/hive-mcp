(ns hive-mcp.delivery.channels
  "IDeliveryChannel implementations for all fanout endpoints.

   Each channel wraps an existing delivery mechanism behind the protocol:
   - WebSocketChannel        — hive-mcp.channel.websocket/emit!
   - CoreAsyncChannel        — hive-mcp.channel.core/publish!
   - ChannelBroadcastChannel — hive-mcp.channel.core/broadcast!
   - OlympusChannel          — hive-mcp.transport.olympus/emit-hivemind-shout!
   - PiggybackChannel        — hive-mcp.channel.piggyback/buffer-backbone-event!

   All use requiring-resolve to avoid circular dependencies.
   All deliveries are non-fatal — failures log but don't propagate."

  (:require [hive-mcp.protocols.delivery-channel :as dc]
            [taoensso.timbre :as log]
            [clojure.string :as str]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;;; ============================================================================
;;; WebSocketChannel
;;; ============================================================================

(defn- event-name
  "Coerce :event-type to its string name for hivemind-* keyword construction.
   Returns nil and warns when event-type is missing — refusing delivery beats
   throwing NPE inside a debug-only catch (incident 2026-05-11, ENGINE-L0.1)."
  [event-type channel-id event]
  (if (nil? event-type)
    (do (log/warn "[" channel-id "] Dropping event with nil :event-type — keys:"
                  (vec (keys event)))
        nil)
    (name event-type)))

(m/=> event-name [:=> [:cat [:maybe [:or :keyword :string :symbol]] :any [:maybe :map]] [:maybe :string]])

(defrecord WebSocketChannel []
  dc/IDeliveryChannel
  (channel-id [_this] :websocket)

  (available? [_this]
    (try
      (when-let [connected? (requiring-resolve 'hive-mcp.channel.websocket/connected?)]
        (connected?))
      (catch Exception _ false)))

  (deliver! [_this {:keys [event-type] :as event}]
    (try
      (when-let [ename (event-name event-type :websocket event)]
        (when-let [ws-emit (requiring-resolve 'hive-mcp.channel.websocket/emit!)]
          (ws-emit (keyword (str "hivemind-" ename))
                   (dissoc event :type :event-type))))
      (catch Exception e
        (log/debug "[WebSocketChannel] Delivery failed:" (.getMessage e))))))

;;; ============================================================================
;;; CoreAsyncChannel
;;; ============================================================================

(defrecord CoreAsyncChannel []
  dc/IDeliveryChannel
  (channel-id [_this] :core-async)

  (available? [_this]
    true)

  (deliver! [_this {:keys [agent-id event-type timestamp project-id] :as event}]
    (try
      (when-let [ename (event-name event-type :core-async event)]
        (when-let [publish-fn (requiring-resolve 'hive-mcp.channel.core/publish!)]
          (publish-fn {:type (keyword (str "hivemind-" ename))
                       :agent-id agent-id
                       :timestamp timestamp
                       :project-id project-id
                       :data (dissoc event :agent-id :event-type :timestamp :project-id :type)})))
      (catch Exception e
        (log/debug "[CoreAsyncChannel] Delivery failed:" (.getMessage e))))))

;;; ============================================================================
;;; ChannelBroadcastChannel
;;; ============================================================================

(defrecord ChannelBroadcastChannel []
  dc/IDeliveryChannel
  (channel-id [_this] :channel-broadcast)

  (available? [_this]
    (try
      (when-let [connected? (requiring-resolve 'hive-mcp.channel.core/server-connected?)]
        (connected?))
      (catch Exception _ false)))

  (deliver! [_this {:keys [agent-id event-type timestamp project-id] :as event}]
    (try
      (when-let [ename (event-name event-type :channel-broadcast event)]
        (when-let [broadcast-fn (requiring-resolve 'hive-mcp.channel.core/broadcast!)]
          (broadcast-fn {:type (keyword (str "hivemind-" ename))
                         :agent-id agent-id
                         :timestamp timestamp
                         :project-id project-id
                         :data (dissoc event :agent-id :event-type :timestamp :project-id :type)})))
      (catch Exception e
        (log/debug "[ChannelBroadcastChannel] Delivery failed:" (.getMessage e))))))

;;; ============================================================================
;;; OlympusChannel
;;; ============================================================================

(defrecord OlympusChannel []
  dc/IDeliveryChannel
  (channel-id [_this] :olympus)

  (available? [_this]
    true)

  (deliver! [_this {:keys [agent-id event-type message task] :as event}]
    (try
      (when-let [ename (event-name event-type :olympus event)]
        (when-let [emit-fn (requiring-resolve 'hive-mcp.transport.olympus/emit-hivemind-shout!)]
          (emit-fn {:agent-id agent-id
                    :event-type ename
                    :message message
                    :task task
                    :data (dissoc event :agent-id :event-type :message :task :type)})))
      (catch Exception e
        (log/debug "[OlympusChannel] Delivery failed:" (.getMessage e))))))

;;; ============================================================================
;;; PiggybackChannel
;;; ============================================================================

(defrecord PiggybackChannel []
  dc/IDeliveryChannel
  (channel-id [_this] :piggyback)

  (available? [_this]
    true)  ;; Piggyback buffer is always available (atom-based, in-process)

  (deliver! [_this {:keys [agent-id event-type message task timestamp project-id shout-id] :as event}]
    (try
      (when-let [buffer-fn (requiring-resolve 'hive-mcp.channel.piggyback/buffer-backbone-event!)]
        (buffer-fn (cond-> {:agent-id   agent-id
                            :event-type event-type
                            :message    message
                            :task       task
                            :timestamp  timestamp
                            :project-id project-id}
                     shout-id (assoc :shout-id shout-id))))
      (catch Exception e
        (log/debug "[PiggybackChannel] Delivery failed:" (.getMessage e))))))

;;; ============================================================================
;;; NatsChannel — frontend-agnostic delivery via NATS bridge
;;; ============================================================================

(def backbone-republish-exempt-origins
  "`:via` markers of payloads NatsChannel must NOT republish to NATS.
     :nats-inbound — arrived FROM NATS; republishing it ping-pongs at 100Hz
                     (incident 2026-05-11).
     :local-origin — fanned out locally by the emitting process, which
                     publishes to the backbone itself; republishing would
                     double-publish.
   A new origin is an entry here, not a new branch in deliver!."
  #{:nats-inbound :local-origin})

(defn- backbone-republishable?
  "True when a payload with this `:via` marker may be republished to NATS.
   Accepts keyword or string markers (JSON round-trips keywords to strings)."
  [via]
  (not (contains? backbone-republish-exempt-origins (some-> via keyword))))

(defrecord NatsChannel []
  dc/IDeliveryChannel
  (channel-id [_this] :nats)

  (available? [_this]
    (try
      (when-let [connected? (requiring-resolve 'hive-mcp.nats.client/connected?)]
        (boolean (connected?)))
      (catch Exception _ false)))

  (deliver! [_this {:keys [agent-id event-type project-id timestamp via] :as event}]
    ;; Loopback / double-publish guard: see backbone-republish-exempt-origins.
    (when (backbone-republishable? via)
      (try
        (when-let [publish-fn (requiring-resolve 'hive-mcp.nats.bridge/publish-shout!)]
          (publish-fn {:agent-id   agent-id
                       :event-type event-type
                       :project-id (or project-id "global")
                       :timestamp  (or timestamp (System/currentTimeMillis))
                       :message    (:message event)
                       :task       (:task event)
                       :data       (dissoc event :agent-id :event-type
                                           :project-id :timestamp :message
                                           :task :type :via)}))
        (catch Exception e
          (log/debug "[NatsChannel] Delivery failed:" (.getMessage e)))))))

(defrecord FileTailChannel [path]
  dc/IDeliveryChannel
  (channel-id [_this] :file-tail)

  (available? [_this]
    (try
      (let [parent (.getParentFile (java.io.File. ^String path))]
        (or (nil? parent) (.exists parent) (.mkdirs parent)))
      (catch Exception _ false)))

  (deliver! [_this {:keys [agent-id event-type project-id timestamp] :as event}]
    (try
      (let [line (pr-str
                  {:agent-id   agent-id
                   :event-type event-type
                   :project-id (or project-id "global")
                   :timestamp  (or timestamp (System/currentTimeMillis))
                   :message    (:message event)
                   :task       (:task event)
                   :data       (dissoc event :agent-id :event-type
                                       :project-id :timestamp :message
                                       :task :type)})]
        (locking path
          (with-open [w (java.io.FileWriter. ^String path true)]
            (.write w (str line "\n")))))
      (catch Exception e
        (log/debug "[FileTailChannel] Delivery failed:" (.getMessage e))))))

;;; ============================================================================
;;; Factory Functions
;;; ============================================================================

(defn- record-of
  "Schema for an instance of the channel record built by `ctor`. Generates
   by calling the constructor, so the factory contracts stay sampleable."
  [klass ctor]
  [:fn {:gen/fmap (fn [_] (ctor)) :gen/schema :nil} #(instance? klass %)])

(defn create-websocket-channel [] (->WebSocketChannel))

(m/=> create-websocket-channel [:=> [:cat] (record-of WebSocketChannel ->WebSocketChannel)])
(defn create-core-async-channel [] (->CoreAsyncChannel))

(m/=> create-core-async-channel [:=> [:cat] (record-of CoreAsyncChannel ->CoreAsyncChannel)])
(defn create-channel-broadcast-channel [] (->ChannelBroadcastChannel))

(m/=> create-channel-broadcast-channel [:=> [:cat] (record-of ChannelBroadcastChannel ->ChannelBroadcastChannel)])
(defn create-olympus-channel [] (->OlympusChannel))

(m/=> create-olympus-channel [:=> [:cat] (record-of OlympusChannel ->OlympusChannel)])
(defn create-piggyback-channel [] (->PiggybackChannel))

(m/=> create-piggyback-channel [:=> [:cat] (record-of PiggybackChannel ->PiggybackChannel)])

(defn create-nats-channel [] (->NatsChannel))

(m/=> create-nats-channel [:=> [:cat] (record-of NatsChannel ->NatsChannel)])

(defn default-file-tail-path
  "Resolve a frontend-agnostic default path for FileTailChannel.
   Order: HIVE_HIVEMIND_SHOUTS_PATH env > $XDG_RUNTIME_DIR/hivemind-shouts.jsonl
   > $TMPDIR/hivemind-shouts.jsonl > /tmp/hivemind-shouts.jsonl"
  []
  (or (System/getenv "HIVE_HIVEMIND_SHOUTS_PATH")
      (when-let [xdg (System/getenv "XDG_RUNTIME_DIR")]
        (str xdg "/hivemind-shouts.jsonl"))
      (when-let [tmp (System/getenv "TMPDIR")]
        (str tmp "/hivemind-shouts.jsonl"))
      "/tmp/hivemind-shouts.jsonl"))

(m/=> default-file-tail-path [:=> [:cat] [:string {:min 1}]])

(defn create-file-tail-channel
  ([] (create-file-tail-channel (default-file-tail-path)))
  ([path] (->FileTailChannel path)))

(m/=> create-file-tail-channel
      [:function
       [:=> [:cat] [:and (record-of FileTailChannel #(->FileTailChannel "/tmp/hivemind-shouts.jsonl")) [:map [:path :string]]]]
       [:=> [:cat :string] [:and (record-of FileTailChannel #(->FileTailChannel "/tmp/hivemind-shouts.jsonl")) [:map [:path :string]]]]])

(def ^:private channel-factories
  "Static DI table for IDeliveryChannel impls.
   Each entry: channel-id -> 0-arity factory fn returning IDeliveryChannel.
   New impls slot in here without touching register-default-channels!.

   Stored as VARS so a reload of this namespace reaches the table
   (20260817195749-0d407e9c). Its two consumers both survive that: one reads
   `(keys channel-factories)`, the other destructures each entry and calls
   `(factory)`, and a var is IFn."
  {:websocket         #'create-websocket-channel
   :core-async        #'create-core-async-channel
   :channel-broadcast #'create-channel-broadcast-channel
   :olympus           #'create-olympus-channel
   :piggyback         #'create-piggyback-channel
   :nats              #'create-nats-channel
   :file-tail         #'create-file-tail-channel})

(def default-fallback-order
  "Frontend-agnostic ordering: highest-priority (most-broadcast) first.
   Used when callers want a deterministic fallback chain rather than
   broadcast fanout. Emacs-specific channels intentionally lower than
   NATS / piggyback / file-tail so a headless host still has working
   delivery without an editor attached."
  [:nats :piggyback :file-tail
   :websocket :channel-broadcast :core-async :olympus])

(defn- enabled-channel-ids
  "Resolve which channel-ids should be registered. Order:
   1. Explicit `ids` arg (set of keywords).
   2. HIVE_DELIVERY_CHANNELS env var: comma-separated keyword names.
   3. All keys of `channel-factories` (default: every impl)."
  [ids]
  (cond
    (set? ids) ids
    :else
    (if-let [env (System/getenv "HIVE_DELIVERY_CHANNELS")]
      (->> (clojure.string/split env #",")
           (map clojure.string/trim)
           (remove clojure.string/blank?)
           (map keyword)
           set)
      (set (keys channel-factories)))))

(defn register-default-channels!
  "Register delivery channels chosen via `channel-factories`.

   Backend choice obeys DIP/ISP/LSP:
   - All channels share the same IDeliveryChannel surface (LSP).
   - Each impl only depends on its transport (ISP — channels don't see each other).
   - Status + shout pipelines depend on the protocol, not the impls (DIP).

   Selection precedence: explicit `ids` set > HIVE_DELIVERY_CHANNELS env >
   every key in `channel-factories`."
  ([] (register-default-channels! nil))
  ([ids]
   (let [chosen (enabled-channel-ids ids)
         registered (atom [])]
     (doseq [[id factory] channel-factories
             :when (contains? chosen id)]
       (try
         (let [ch (factory)]
           (dc/register-channel! ch)
           (swap! registered conj id))
         (catch Throwable t
           (log/warn t "[DeliveryChannels] Skipping" id "— factory threw:"
                     (.getMessage t)))))
     (log/info "[DeliveryChannels] Registered:" @registered
               "(available now:" (mapv (fn [ch] [(dc/channel-id ch)
                                                 (dc/available? ch)])
                                       (dc/get-channels))
               ")")
     @registered)))

(m/=> register-default-channels!
      [:function
       [:=> [:cat] [:vector [:keyword {:gen/elements [:websocket :core-async :channel-broadcast :olympus :piggyback :nats :file-tail]}]]]
       ;; Any non-set `ids` (nil, a vector) falls through to env/default selection.
       [:=> [:cat :any] [:vector [:keyword {:gen/elements [:websocket :core-async :channel-broadcast :olympus :piggyback :nats :file-tail]}]]]])