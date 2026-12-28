(ns hive-mcp.agent.protocol
  "Protocols for agent lifecycle, registry, and LLM backends.

   IAgent lives in hive-spi.swarm.agent; re-exported here as a compat shim.
   IAgentRegistry and LLMBackend remain hive-mcp concerns."
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

  (:require [hive-spi.swarm.agent :as spi-agent]))

;; NOTE: IAgent lives in hive-spi.swarm.agent (lifted); the defs below are
;; a backward-compat shim — no re-pointing of callers required.

(def IAgent spi-agent/IAgent)
(def spawn! spi-agent/spawn!)
(def dispatch! spi-agent/dispatch!)
(def kill! spi-agent/kill!)
(def status spi-agent/status)
(def agent-type spi-agent/agent-type)
(def can-chain-tools? spi-agent/can-chain-tools?)
(def claims spi-agent/claims)
(def claim-files! spi-agent/claim-files!)
(def release-claims! spi-agent/release-claims!)

(defprotocol IAgentRegistry
  "Registry for tracking all active agents."
  (register! [this agent]
    "Add agent to registry")
  (unregister! [this agent-id]
    "Remove agent from registry")
  (get-agent [this agent-id]
    "Get agent by ID")
  (list-agents [this]
    "List all agents")
  (list-agents-by-type [this agent-type]
    "List agents filtered by agent type keyword (e.g. :ling)"))

(defprotocol LLMBackend
  "Protocol for LLM backends that support tool calling."
  (chat [this messages tools]
    "Send messages to the model with available tools.
     Returns {:type :text :content \"...\"} or {:type :tool_calls :calls [...]}
     where each call is {:id \"...\" :name \"tool_name\" :arguments {...}}")
  (model-name [this] "Return the model identifier string."))

;; NOTE: ICoordinatorAware protocol removed in 0.16.0 (ISP fix).
;; Hivemind role is now modeled as data via hive-mcp.agent.hivemind-role/HivemindRole ADT.
;; See: (require '[hive-mcp.agent.hivemind-role :as hr])
;;   (hr/hivemind-mode? role)        — replaces (coordinator-mode? agent)
;;   (hr/hivemind-tools role def)    — replaces (allowed-tools agent)
;;   (hr/worker-tool-pool role tools) — replaces (worker-tool-pool agent)
