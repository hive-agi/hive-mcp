(ns hive-mcp.transport.websocket
  "WebSocket transport for bidirectional MCP communication."
  (:require [aleph.http :as http]
            [aleph.netty :as netty]
            [manifold.stream :as s]
            [clojure.core.async :as async :refer [go-loop <!]]
            [clojure.data.json :as json]
            [taoensso.timbre :as log] [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-mcp.transport.origin :as origin]
            [hive-mcp.transport.exposure :as exposure]
            [propolis.core.jsonrpc :as jsonrpc])
  (:import [java.io File]
           [java.net InetSocketAddress]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1


;; State
(defonce ^:private server-atom (atom nil))
(defonce ^:private clients (atom #{}))

;; Lockfile for Claude discovery
(defn- lockfile-path [port]
  (str (System/getProperty "user.home") "/.claude/ide/" port ".lock"))

(defn- create-lockfile!
  "Create Claude IDE lockfile for WebSocket discovery.
   Returns true on success, false on failure (with error logged)."
  [port project-dir]
  (try
    (let [dir (File. (str (System/getProperty "user.home") "/.claude/ide/"))
          lockfile (File. (lockfile-path port))]
      (.mkdirs dir)
      (spit lockfile (json/write-str {:pid (.pid (java.lang.ProcessHandle/current))
                                      :workspaceFolders [(or project-dir (System/getProperty "user.dir"))]
                                      :ideName "hive-mcp"
                                      :transport "ws"}))
      (log/info "Created lockfile:" (.getPath lockfile))
      true)
    (catch Exception e
      (log/error e "Failed to create lockfile - Claude IDE discovery will not work")
      false)))

(defn- remove-lockfile! [port]
  (let [f (File. (lockfile-path port))]
    (when (.exists f) (.delete f))))

(defn- register-shutdown-hook!
  "Register JVM shutdown hook to clean up lockfile on crash/exit."
  [port]
  (.addShutdownHook (Runtime/getRuntime)
                    (Thread. ^Runnable (fn []
                                         (log/debug "Shutdown hook: removing lockfile")
                                         (remove-lockfile! port)))))

;; WebSocket handler
(defn- ws-handler [input-ch output-ch]
  (fn [req]
    (let [socket @(http/websocket-connection req)]
      (log/info "WebSocket client connected")
      (swap! clients conj socket)

      ;; Incoming → input-ch
      (s/consume (fn [msg]
                   (when-let [parsed (rescue nil (json/read-str msg :key-fn keyword))]
                     (async/>!! input-ch parsed)))
                 socket)

      ;; output-ch → outgoing
      (go-loop []
        (when-let [msg (<! output-ch)]
          (when (s/stream? socket)
            @(s/put! socket (json/write-str msg)))
          (recur)))

      ;; Cleanup on close
      (s/on-closed socket #(swap! clients disj socket))
      socket)))

;; Public API
(defn start-server!
  "Start the WebSocket MCP server on :host (loopback when nil) and :port (any
   free port when nil or 0). An upgrade whose Origin is not loopback answers
   403. Writes the Claude IDE lockfile for the bound port and returns that
   port; a bind failure throws."
  [{:keys [host port project-dir input-ch output-ch]}]
  (let [handler (origin/wrap-loopback-origin (ws-handler input-ch output-ch))
        addr (InetSocketAddress. ^String (or host exposure/loopback) (int (or port 0)))
        server (http/start-server handler {:socket-address addr})
        actual-port (netty/port server)]
    (create-lockfile! actual-port project-dir)
    (register-shutdown-hook! actual-port)
    (reset! server-atom {:server server :port actual-port})
    (log/info "WebSocket server started on" (or host exposure/loopback) "port" actual-port)
    actual-port))

(def Chan
  "A core.async channel."
  [:fn {:gen/fmap (fn [_] (async/chan)) :gen/schema :nil}
   #(satisfies? clojure.core.async.impl.protocols/Channel %)])

;; Answers the port actually bound; a bind failure throws (the caller rescues).
(m/=> start-server!
      [:=> [:cat [:map
                  [:host {:optional true} [:maybe :string]]
                  [:port {:optional true} [:maybe [:int {:min 0 :max 65535}]]]
                  [:project-dir {:optional true} [:maybe :string]]
                  [:input-ch {:optional true} [:maybe Chan]]
                  [:output-ch {:optional true} [:maybe Chan]]]]
       [:int {:min 0 :max 65535}]])

(defn stop-server! []
  (when-let [{:keys [server port]} @server-atom]
    (.close server)
    (remove-lockfile! port)
    (reset! server-atom nil)))

;; nil when no server was running, else reset!'s answer (nil).
(m/=> stop-server! [:=> [:cat] :nil])

(defn notify!
  "Send JSON-RPC 2.0 notification to all connected WebSocket clients. Nil
   params are omitted from the frame."
  [method params]
  (let [msg (json/write-str (if (nil? params)
                              (jsonrpc/notification method)
                              (jsonrpc/notification method params)))]
    (doseq [client @clients]
      (when (s/stream? client)
        @(s/put! client msg)))))

;; params must be JSON-writable; doseq answers nil.
(m/=> notify! [:=> [:cat :string :any] :nil])

(defn connected? [] (boolean (seq @clients)))

(m/=> connected? [:=> [:cat] :boolean])
