(ns hive-mcp.tools.consolidated.swarm
  "Consolidated swarm coordination tool: merges agent, hivemind, agora, olympus, preset.

   Uses nested command namespacing to avoid collisions:
     swarm agent spawn
     swarm hivemind shout
     swarm agora dialogue
     swarm olympus focus

   Addons can extend via contribute-commands! \"swarm\" (for example the
   hive-agent addon contributes `swarm ling-wave dispatch`)."
  (:require [hive-mcp.tools.composite :as composite]
            [hive-spi.tool.contract :as tool-contract]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Canonical Handlers — nested by subdomain
;; =============================================================================

(def canonical-handlers
  "Nested handler tree. Dispatch via 'agent spawn', 'hivemind shout', etc.
   Subdomain handler trees resolved lazily via composite/lazy-resolve-handlers,
   so this namespace holds no static :require on the subdomain tools.
   Same nested handler-tree shape; same dispatch behaviour."
  {:agent    (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.agent/handlers)
   :hivemind (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.hivemind/handlers)
   :agora    (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.agora/handlers)
   :olympus  (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.olympus/handlers)
   ;; Folded standalone root (visibility-gated) re-exposed as an ergonomic
   ;; subdomain: `swarm preset list`. preset/handlers is a flat leaf map, so
   ;; lazy-resolve merges it directly — no prefix-strip adapter needed.
   :preset   (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.preset/handlers)
   ;; Session inbox on HIVE_INBOX: `swarm inbox arm|send|read|status`.
   :inbox    (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.inbox/handlers)
   ;; Park on an event: `swarm await create|list|cancel|fire`.
   :await    (composite/lazy-resolve-handlers 'hive-mcp.tools.consolidated.await/handlers)})

(def handlers canonical-handlers)

;; =============================================================================
;; Tool Definition
;; =============================================================================

;; Collect all params from sub-tools for schema union
(def handle-swarm
  "Routes the core `swarm` commands plus whatever addons contribute under
   \"swarm\". Named, so the tool-def can register it BY VAR: a handler folded
   into the tool map by value never sees a reload of its own namespace
   (20260817195749-0d407e9c)."
  (composite/build-merged-handler "swarm" #'canonical-handlers))

(def tool-def
  ;; Every subdomain's advertised params fold into the root through the one
  ;; shared fold (composite/fold-subdomain-props), the same seam the project
  ;; root uses, so a param a subdomain declares survives the MCP boundary
  ;; instead of being dropped and silently defaulted, and a subdomain whose
  ;; load failed is re-read when the registry advertises this root.
  (composite/fold-subdomain-props
   {:name "swarm"
    :consolidated true
    ;; Verb roots folded under this domain: verbs an addon contributes under
    ;; them (hive-mcp.dispatch.verbs) join this tool's advertised schema.
    :verb-roots ["agent"]
    :description "Unified agent operations: spawn (create ling), status (query agents), kill (terminate), kill-batch (terminate multiple agents in one call), batch-spawn (spawn multiple agents at once via operations array), dispatch (send task), interrupt (ends the ling's whole run, like kill but without unregistering it: it does NOT cancel one query or tool call and leave the ling alive to steer; to steer a live ling use dispatch), claims (file ownership), list (deprecated alias for status), collect (get task result), broadcast (only caller's children by default; explicit scope=project or all expands recipients and returns recipient-ids), cleanup (remove orphan agents after Emacs restart). Nested: dag (start/stop/status DAGWave scheduler); inbox (arm title/owns to publish coordinator presence; send/read/status; who lists live coordinators by project or query; session inbox on HIVE_INBOX); await (create/list/cancel/fire: park on an event, resume on the wake). Addons may contribute further subdomains. Use command='help' to list all."
    :inputSchema {:type "object"
                  :properties {"command" {:type "string"
                                          :description "Swarm operation. Prefix with subdomain: 'agent spawn', 'hivemind shout', 'agora dialogue', 'olympus focus', 'preset list'. Use command='help' to list all."}
                               ;; Three subdomains declare it, each with its own
                               ;; meaning; the fold would keep only the last one.
                               "timeout_ms" {:type "integer"
                                             :description "[ask | collect | await create] ask: how long to wait for the answer, in ms (default 300000, 5 minutes), then the ask ends unanswered. collect: how long to wait for the result, in ms (default 300000). await create: wake with reason timeout after this long"}}
                  :required ["command"]}
    :handler #'handle-swarm}
   '[hive-mcp.tools.consolidated.agent/tools
     hive-mcp.tools.consolidated.hivemind/tools
     hive-mcp.tools.consolidated.agora/tools
     hive-mcp.tools.consolidated.olympus/tools
     hive-mcp.tools.consolidated.preset/tools
     hive-mcp.tools.consolidated.inbox/tools
     hive-mcp.tools.consolidated.await/tools]))

(defmethod tool-contract/tool-presentation "swarm" [_]
  ;; kill ends a running agent; a spawned ling calls an LLM provider.
  {:title "Agents and swarm"
   :annotations {:destructiveHint true :openWorldHint true}})

(def tools [tool-def])
