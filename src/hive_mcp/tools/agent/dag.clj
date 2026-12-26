(ns hive-mcp.tools.agent.dag
  "DAG scheduler subcommand handlers (start, stop, status).

   Compat shim: moved to hive-agent.swarm.tools.agent.dag in hive-agent. Every public var delegates there
   through requiring-resolve; hive-mcp does not compile-depend on hive-agent."
  (:require [hive-mcp.swarm.delegate :as delegate]
            [malli.core :as m]
            [hive-mcp.tools.result-bridge :as rb]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- impl [sym]
  (delegate/resolve-var "hive-agent.swarm.tools.agent.dag" sym))

(defn- impl!
  "impl, after the host adapters are installed (see delegate/ensure-adapters!)."
  [sym]
  (delegate/ensure-adapters!)
  (impl sym))

(defn handle-dag-start
  {:arglists '([{:keys [plan_id cwd max_slots presets project_id]}])}
  [& args]
  (apply (impl! 'handle-dag-start) args))

(defn handle-dag-status
  {:arglists '([_params])}
  [& args]
  (apply (impl! 'handle-dag-status) args))

(defn handle-dag-stop
  {:arglists '([_params])}
  [& args]
  (apply (impl! 'handle-dag-stop) args))

;; =============================================================================
;; Contracts
;; =============================================================================

(def DagParams
  "Params of a dag subcommand: an open map (start reads plan_id, cwd,
   max_slots, presets, project_id, task_ids, board_wide; status/stop none)."
  [:maybe [:map
           [:plan_id {:optional true} [:maybe :string]]
           [:cwd {:optional true} [:maybe :string]]
           [:project_id {:optional true} [:maybe :string]]]])

(def DagHandler
  "A dag shim: params -> the delegate's MCP response. Throws ex-info when
   hive-agent is not on the classpath."
  [:=> [:cat DagParams] rb/McpResponse])

(m/=> handle-dag-start DagHandler)
(m/=> handle-dag-status DagHandler)
(m/=> handle-dag-stop DagHandler)
