(ns hive-mcp.server.transport.mcp-http
  "MCP over HTTP for remote clients.

   Single responsibility: start the MCP HTTP transport if enabled via config."
  (:require [hive-mcp.config.core :as config]
            [hive-mcp.dns.result :as result]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-mcp.server.transport.schema :as ts]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def surface-id
  "The id MCP-HTTP's tool surface is registered under in
   `hive-mcp.server.routes`."
  :mcp-http)

(defn- build-dispatch
  "The live tool set behind the SDK method table.

   The SDK context is created once, but its `:tools` atom is registered as a
   tool SURFACE, so every refresh (inject, evict, activate, remount, core
   reload) installs the current advertised table into it. MCP-HTTP therefore
   serves the same table as every other transport, never the closures of the
   addon instances that were live when it started.

   tools/list is (re)installed as hive-mcp's filtering projection here, after
   the SDK namespace is certainly loaded, so the SDK's unfiltered method can
   never win by load order."
  []
  (let [build-spec   (requiring-resolve 'hive-mcp.server.routes/build-server-spec)
        register!    (requiring-resolve 'hive-mcp.server.routes/register-surface!)
        create-ctx!  (requiring-resolve 'io.modelcontext.clojure-sdk.server/create-context!)
        install-list! (requiring-resolve 'hive-mcp.server.registration/install-tools-list!)
        sdk-dispatch (requiring-resolve 'hive-mcp.transport.mcp-http/sdk-dispatch)
        context      (create-ctx! (assoc (build-spec) :server-id (random-uuid)))]
    (register! surface-id {:surface/kind :tools-atom :surface/tools-atom (:tools context)})
    (when-not (install-list!)
      (log/warn "tools/list filter not installed; MCP-HTTP may advertise hidden tools"))
    (sdk-dispatch context)))

(defn start-mcp-http!
  "Start the MCP HTTP transport.

   Enabled by the system component config, or by the runtime config /
   HIVE_MCP_HTTP_ENABLED. Port and bind host come from the component config
   first, the runtime config second. The token comes only from the runtime
   config / HIVE_MCP_HTTP_TOKEN, never from a profile file. A runtime config
   `services.mcp-http.oauth` map (`hive-mcp.transport.oauth/Config`) replaces
   the token: the endpoint then takes OAuth access tokens only.

   Returns nil when not enabled, {:status :running :port n} when listening,
   {:status :failed :port n} when the start failed. Never throws."
  ([] (start-mcp-http! nil))
  ([component-config]
   (let [enabled? (or (:enabled component-config)
                      (config/get-service-value :mcp-http :enabled
                                                :env "HIVE_MCP_HTTP_ENABLED"
                                                :parse #(= "true" %)
                                                :default false))
         port     (or (:port component-config)
                      (config/get-service-value :mcp-http :port
                                                :env "HIVE_MCP_HTTP_PORT"
                                                :parse parse-long
                                                :default 7921))
         bind     (or (:bind component-config)
                      (config/get-service-value :mcp-http :bind
                                                :env "HIVE_MCP_HTTP_BIND"))]
     (when enabled?
       (let [actual (result/rescue nil
                      ((requiring-resolve 'hive-mcp.transport.mcp-http/start!)
                       {:dispatch (build-dispatch)
                        :port     port
                        :bind     bind
                        :oauth    (config/get-service-value :mcp-http :oauth)
                        :token    (config/get-service-value :mcp-http :token
                                                            :env "HIVE_MCP_HTTP_TOKEN")}))]
         (if actual
           {:status :running :port actual}
           (do (log/warn "MCP HTTP failed to start, NOT listening" {:port port})
               {:status :failed :port port})))))))

(m/=> start-mcp-http! [:function
                       [:=> [:cat] ts/MaybeStartStatus]
                       [:=> [:cat ts/ComponentConfig] ts/MaybeStartStatus]])
