(ns hive-mcp.channel.websocket
  "WebSocket channel for Emacs communication via Aleph, with /metrics and /health endpoints."
  (:require [aleph.http :as http]
            [aleph.netty :as netty]
            [manifold.stream :as s]
            [manifold.deferred :as d]
            [clojure.data.json :as json]
            [hive-mcp.dns.result :refer [rescue]]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-mcp.transport.origin :as origin]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defonce ^:private server-atom (atom nil))
(defonce ^:private clients (atom #{}))

(defn- metrics-handler
  "Handle GET /metrics for Prometheus scraping."
  [_req]
  (try
    (require 'hive-mcp.telemetry.prometheus)
    (let [handler (resolve 'hive-mcp.telemetry.prometheus/metrics-handler)]
      (handler nil))
    (catch Exception e
      (log/warn "Prometheus metrics unavailable:" (.getMessage e))
      {:status 503
       :headers {"Content-Type" "text/plain"}
       :body "Prometheus metrics not initialized"})))

(defn- health-handler
  "Handle GET /health for health checks."
  [_req]
  {:status 200
   :headers {"Content-Type" "application/json"}
   :body (json/write-str {:status "healthy"
                          :websocket {:clients (count @clients)
                                      :running? (boolean @server-atom)}
                          :timestamp (System/currentTimeMillis)})})

(defn- handle-message [client-id msg]
  (log/debug "Received from" client-id ":" msg)
  (when-let [handler (:on-message @server-atom)]
    (handler msg client-id)))

(defonce ^:private on-connect-hooks (atom []))

(def Socket
  "A manifold stream, one client connection. Generates an open stream."
  [:fn {:gen/schema :int :gen/fmap (fn [_] (s/stream))} s/stream?])

(def Deferred
  "A manifold deferred. Generates a realized one."
  [:fn {:gen/schema :boolean :gen/fmap d/success-deferred} d/deferred?])

(def EventType
  "Event type, rendered with `name`."
  [:or :keyword :string :symbol])

(def Status
  "Channel status map."
  [:map
   [:running? :boolean]
   [:port [:maybe :int]]
   [:clients [:int {:min 0}]]
   [:connected? :boolean]
   [:endpoints [:maybe [:map [:metrics :string] [:health :string]]]]])

(defn add-on-connect-hook!
  "Register `(f emit-to)` to run when a client connects; `emit-to` is
   `(fn [event-type data])` targeting only that client. Returns hook count."
  [f]
  (count (swap! on-connect-hooks conj f)))

(m/=> add-on-connect-hook! [:=> [:cat ifn?] pos-int?])

(defn clear-on-connect-hooks! []
  (reset! on-connect-hooks [])
  nil)

(m/=> clear-on-connect-hooks! [:=> [:cat] :nil])

(defn emit-to!
  "Emit a typed event to a single client socket."
  [socket event-type data]
  (when-not (s/closed? socket)
    (d/catch (s/put! socket (json/write-str (merge {:type (name event-type)
                                                    :timestamp (System/currentTimeMillis)}
                                                   data)))
             (fn [e] (log/warn "emit-to! failed:" (.getMessage e)) nil))))

(m/=> emit-to! [:=> [:cat Socket EventType [:maybe :map]] [:maybe Deferred]])

(defn- run-on-connect-hooks! [socket]
  (doseq [hook @on-connect-hooks]
    (rescue nil (hook (fn [event-type data] (emit-to! socket event-type data))))))

(defn- ws-connection-handler
  "Handle WebSocket connection upgrade."
  [req]
  (d/let-flow [socket (http/websocket-connection req)]
              (let [client-id (str "ws-" (System/currentTimeMillis) "-" (rand-int 10000))]
                (log/info "WebSocket client connected:" client-id)
                (swap! clients conj socket)
                (run-on-connect-hooks! socket)

                (s/consume (fn [raw]
                             (cond
                               (= raw "ping")
                               (s/put! socket "pong")

                               :else
                               (when-let [msg (rescue nil (json/read-str raw :key-fn keyword))]
                                 (handle-message client-id msg))))
                           socket)

                (s/on-closed socket
                             (fn []
                               (log/info "WebSocket client disconnected:" client-id)
                               (swap! clients disj socket)))

                socket)))

(defn origin-allowed?
  "Pure: may a WebSocket upgrade carrying `origin` (the Origin header value,
   nil when absent) connect? See `hive-mcp.transport.origin/allowed?`."
  [origin]
  (origin/allowed? origin))

(m/=> origin-allowed? [:=> [:cat [:maybe :string]] :boolean])

(defn- forbidden-origin [origin]
  (log/warn "WebSocket upgrade refused: Origin" origin "is not loopback")
  {:status  403
   :headers {"Content-Type" "text/plain"}
   :body    "Forbidden: WebSocket Origin must be loopback"})

(defn- hybrid-handler
  "Hybrid HTTP/WebSocket handler routing to metrics, health, or WS upgrade.
   A WS upgrade from a non-loopback Origin answers 403."
  [req]
  (let [uri    (:uri req)
        method (:request-method req)
        origin (get-in req [:headers "origin"])]
    (cond
      (and (= method :get) (= uri "/metrics"))
      (metrics-handler req)

      (and (= method :get) (= uri "/health"))
      (health-handler req)

      ;; per-inbox SSE push (hive-mcp.nats.inbox-stream): loopback + token,
      ;; checked there; resolved late so the channel does not load NATS
      (and (string? uri) (.startsWith ^String uri "/inbox/"))
      (if-let [h (rescue nil (requiring-resolve 'hive-mcp.nats.inbox-stream/handler))]
        (h req)
        {:status 503 :headers {"Content-Type" "text/plain"} :body "inbox stream unavailable"})

      (not (origin-allowed? origin))
      (forbidden-origin origin)

      :else
      (ws-connection-handler req))))

(defn- bind-address
  "Socket address the server listens on: HOST, loopback when HOST is nil."
  [host port]
  (java.net.InetSocketAddress. ^String (or host "127.0.0.1") (int port)))

(defn start!
  "Start WebSocket channel server with HTTP endpoints. Listens on :host,
   loopback by default: the channel carries every session's traffic and has
   no authentication."
  [{:keys [host port on-message] :or {port 9999}}]
  (if @server-atom
    (do
      (log/warn "WebSocket channel already running on port" (:port @server-atom))
      (:port @server-atom))
    (let [server (http/start-server hybrid-handler {:socket-address (bind-address host port)})
          actual-port (netty/port server)]
      (reset! server-atom {:server server
                           :port actual-port
                           :on-message on-message})
      (log/info "WebSocket channel started on port" actual-port
                "(endpoints: /metrics, /health, WebSocket)")
      actual-port)))

(m/=> start! [:=> [:cat [:map
                         [:host {:optional true} [:maybe :string]]
                         [:port {:optional true} [:int {:min 0 :max 65535}]]
                         [:on-message {:optional true} [:maybe ifn?]]]]
              [:int {:min 0 :max 65535}]])

(defn stop!
  "Stop the WebSocket channel server."
  []
  (when-let [{:keys [server port]} @server-atom]
    (.close server)
    (reset! server-atom nil)
    (reset! clients #{})
    (log/info "WebSocket channel stopped (was on port" port ")")
    true))

(m/=> stop! [:=> [:cat] [:maybe [:= true]]])

(defn broadcast!
  "Broadcast JSON-encoded message to all connected WebSocket clients."
  [msg]
  (let [json-msg (json/write-str msg)
        active-clients @clients]
    (when (seq active-clients)
      (log/debug "Broadcasting to" (count active-clients) "clients:" (:type msg))
      (doseq [client active-clients]
        (when-not (s/closed? client)
          (d/catch
           (s/put! client json-msg)
           (fn [e]
             (log/warn "Broadcast failed:" (.getMessage e))
             (swap! clients disj client))))))))

(m/=> broadcast! [:=> [:cat :any] :nil])

(defn connected?
  "Returns true if at least one client is connected."
  []
  (boolean (seq @clients)))

(m/=> connected? [:=> [:cat] :boolean])

(defn client-count
  "Returns number of connected clients."
  []
  (count @clients))

(m/=> client-count [:=> [:cat] [:int {:min 0}]])

(defn status
  "Returns channel status map."
  []
  (let [port (:port @server-atom)]
    {:running? (boolean @server-atom)
     :port port
     :clients (count @clients)
     :connected? (connected?)
     :endpoints (when port
                  {:metrics (str "http://localhost:" port "/metrics")
                   :health (str "http://localhost:" port "/health")})}))

(m/=> status [:=> [:cat] Status])

(defn emit!
  "Emit a typed event to all connected clients."
  [event-type data]
  (broadcast! (merge {:type (name event-type)
                      :timestamp (System/currentTimeMillis)}
                     data)))

(m/=> emit! [:=> [:cat EventType [:maybe :map]] :nil])
