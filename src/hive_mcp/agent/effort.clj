(ns hive-mcp.agent.effort
  "The reasoning-effort port.

   hive-mcp owns no reasoning-effort vocabulary: the canonical levels live in
   the headless backend (hive-agent.llm.reasoning/effort-order), which is an
   addon hive-mcp core does not statically require. So the levels are read
   from the backend at call time through a port, never restated here as a
   second list that could drift from it.

   When the backend is on the classpath, an unknown level is refused with the
   backend's own vocabulary. When it is absent, no level is enumerable and a
   level is accepted as given, for the backend to refuse on its own terms."
  (:require [hive-mcp.extensions.soft :as soft]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:dynamic *backend-order*
  "0-arg port: the canonical effort levels the headless backend names, a
   vector of keywords cheapest first, or nil when no backend is on the
   classpath. Rebound by tests; default reads
   hive-agent.llm.reasoning/effort-order."
  (fn []
    (some-> (soft/resolve-soft 'hive-agent.llm.reasoning/effort-order) deref vec)))

(defn order
  "The backend's canonical effort levels, or nil when the backend is absent."
  []
  (*backend-order*))

(m/=> order [:=> [:cat] [:maybe [:vector :keyword]]])

(defn enum
  "The backend's levels as MCP enum strings, or nil when the backend is
   absent, in which case the parameter advertises as an unenumerated string."
  []
  (some->> (order) (mapv name)))

(m/=> enum [:=> [:cat] [:maybe [:vector :string]]])

(defn validate
  "LEVEL as a canonical effort keyword through ORDER (the backend's levels, or
   nil when the backend is absent). Accepts a keyword or its string spelling.
   A level ORDER does not name throws ex-info :reasoning/invalid-effort,
   carrying :given and :accepted, which is the backend's own refusal
   vocabulary. With a nil ORDER nothing is refused here."
  [order level]
  (when (some? level)
    (let [k (cond (keyword? level) level
                  (string? level)  (keyword level)
                  :else            nil)]
      (if (or (nil? order) (contains? (set order) k))
        k
        (throw (ex-info "Unsupported reasoning effort level."
                        {:error :reasoning/invalid-effort
                         :given level :accepted order}))))))

(m/=> validate [:=> [:cat [:maybe [:vector :keyword]] :any] [:maybe :keyword]])
