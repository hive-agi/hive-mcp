(ns hive-mcp.server.routes.identity
  "Content normalization and request identity extraction.

   Pure transforms (content helpers) and context resolution (identity extraction)
   for MCP tool requests. No middleware — just data functions.

   DDD: Value Object layer — content formatting and identity ADTs."
  (:require [hive-mcp.context.request :as ctx]
            [hive-dsl.context.identity :as ctx-id]
            [taoensso.timbre :as log]
            [hive-mcp.project.scope :as project-scope]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1


;; =============================================================================
;; Content Normalization (pure transforms)
;; =============================================================================

(def ContentItem
  "One MCP content item."
  [:map-of :keyword :any])

(def Content
  "An MCP content array."
  [:vector ContentItem])

(def Args
  "Keywordized MCP tool args; nil reads as none."
  [:maybe [:map-of :any :any]])

(defn normalize-content
  "Normalize handler result to content array.
   Handles: sequential (passthrough), map with :content (unwrap MCP response),
   map (wrap), other (text wrap)."
  [result]
  (cond
    (sequential? result) (vec result)
    (and (map? result) (:content result)) (:content result)
    (map? result) [result]
    :else [{:type "text" :text (str result)}]))

(m/=> normalize-content [:=> [:cat :any] [:sequential :any]])

(defn find-last-text-idx
  "Find index of last text-type item in content (searching from end).
   Returns nil if no text item found."
  [content]
  (some (fn [[idx item]]
          (when (= "text" (:type item)) idx))
        (map-indexed vector (reverse content))))

(m/=> find-last-text-idx [:=> [:cat [:maybe [:sequential :any]]] [:maybe [:int {:min 0}]]])

(defn wrap-delimited-block
  "Append a delimited block to content.
   Format:
   ---TAG---
   <body>
   ---/TAG---

   `content` is the MCP content ARRAY. A single content MAP is normalized to a
   one element array first, through the same `normalize-content` every other
   entry point uses, so there is one definition of what a content array is.

   That normalization is load-bearing, not defensive. Without it a map falls
   through `find-last-text-idx` (which walks MapEntries, finds no :type, and
   answers nil) into `(conj content {...})`, and conj of a map onto a map
   MERGES: the caller's :text is silently REPLACED by the block and the payload
   is gone. No throw and no no-op, just a plausible looking result with the
   output dropped.

   `build-middleware-chain` normalizes before it piggybacks, so no tool response
   was ever affected. The cost was paid by direct callers and by test doubles
   returning a bare map, where the symptom reads as \"the block ate my output\"."
  [content tag body]
  (if (and body (seq (str body)))
    (let [content (normalize-content content)
          block-text (str "\n\n---" tag "---\n"
                          body
                          "\n---/" tag "---")]
      (if-let [last-text-idx (find-last-text-idx content)]
        (let [actual-idx (- (count content) 1 last-text-idx)
              last-item (nth content actual-idx)]
          (assoc content actual-idx
                 (update last-item :text str block-text)))
        (conj content {:type "text" :text block-text})))
    content))

(m/=> wrap-delimited-block [:=> [:cat :any :string :any] [:sequential :any]])

(defn wrap-piggyback
  "Append piggyback messages to content with HIVEMIND delimiters."
  [content piggyback]
  (wrap-delimited-block content "HIVEMIND" (when (seq piggyback) (pr-str piggyback))))

(m/=> wrap-piggyback [:=> [:cat :any :any] [:sequential :any]])

(defn wrap-memory-piggyback-content
  "Append memory piggyback batch to content with MEMORY delimiters."
  [content drain-result]
  (wrap-delimited-block content "MEMORY" (when drain-result (pr-str drain-result))))

(m/=> wrap-memory-piggyback-content [:=> [:cat :any :any] [:sequential :any]])


;; =============================================================================
;; Identity Extraction (request context resolution)
;; =============================================================================

(defn extract-agent-id
  "Extract agent-id from args map, handling both snake_case and kebab-case keys.
   Returns default if no agent-id found in args."
  [args default]
  (or (:agent_id args)
      (:agent-id args)
      default))

(m/=> extract-agent-id [:=> [:cat Args :any] :any])

(defn extract-caller-id
  "Extract the actual MCP caller identity for piggyback cursor isolation.

   Priority:
   1. :_caller_id — injected by bb-mcp from CLAUDE_SWARM_SLAVE_ID.
   2. Fallback to 'coordinator' — for old bb-mcp versions.

   CRITICAL: Do NOT use :agent_id here. For dispatch-type tools,
   agent_id is the TARGET, not the caller."
  [args]
  (or (:_caller_id args) "coordinator"))

(m/=> extract-caller-id [:=> [:cat Args] some?])

(defn- resolve-vessel-context
  "Resolve caller agent context as {:project-id :cwd :session-id}, or nil."
  [args]
  (let [agent-id (if (contains? args :_caller_id)
                   (:_caller_id args)
                   (or (:agent_id args) (:agent-id args)))]
    (when (and agent-id (not= agent-id "coordinator"))
      (ctx/request-memoize
       [:vessel-context agent-id]
       (fn []
         (try
           (require 'hive-mcp.protocols.vessel)
           (when-let [resolve-fn
                      (resolve 'hive-mcp.protocols.vessel/resolve-agent-context)]
             (resolve-fn agent-id))
           (catch Exception e
             (log/trace "routes: vessel resolution failed for"
                        agent-id (.getMessage e))
             nil)))))))

(defn extract-directory
  "Resolve request working directory from explicit args, caller injection,
   caller vessel context, bound request context, then server cwd."
  [args]
  (or (:directory args)
      (:_caller_cwd args)
      (:cwd (resolve-vessel-context args))
      (ctx/current-directory)
      (System/getProperty "user.dir")))

(m/=> extract-directory [:=> [:cat Args] some?])

(defn- project-id-from-directory
  "Derive and memoize project-id for a non-nil directory."
  [directory]
  (when directory
    (ctx/request-memoize
     [:project-id directory]
     #(project-scope/get-current-project-id directory))))

(defn extract-project-id
  "Resolve project-id from an explicit override, working directory, caller
   vessel context, bound request context, then server cwd."
  [args]
  (or (:project_id args)
      (:project-id args)
      (project-id-from-directory (or (:directory args) (:_caller_cwd args)))
      (let [{:keys [cwd project-id]} (resolve-vessel-context args)]
        (or (project-id-from-directory cwd)
            project-id))
      (project-id-from-directory
       (or (ctx/current-directory)
           (System/getProperty "user.dir")))))

(m/=> extract-project-id [:=> [:cat Args] :any])

(defn extract-caller-identity
  "Extract CallerId ADT from MCP args."
  [args]
  (ctx-id/parse-caller-id (:_caller_id args)))

(m/=> extract-caller-identity [:=> [:cat Args] ctx-id/CallerIdMalli])

(defn extract-project-scope
  "Extract ProjectScope ADT from MCP args."
  [args]
  (ctx-id/parse-project-scope (extract-project-id args)))

(m/=> extract-project-scope [:=> [:cat Args] ctx-id/ProjectScopeMalli])