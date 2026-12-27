(ns hive-mcp.extensions.effort
  "The reasoning-effort port. The canonical levels are the headless backend's,
   registered under the extension key `levels-key`; this namespace holds no
   list of its own.

   With levels registered, an unknown level is refused in the backend's own
   vocabulary. With none registered, no level is enumerable and a level is
   accepted as given, for the backend to refuse."
  (:require [hive-mcp.extensions.registry :as ext]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def levels-key
  "Extension key the headless backend registers its canonical effort levels
   under: a vector of keywords cheapest first, a var holding one, or a 0-arg
   fn answering one."
  :reasoning/effort-order)

(defn registered-levels
  "The levels registered under `levels-key` as a vector of keywords, or nil
   when nothing usable is registered."
  []
  (let [v (ext/get-extension levels-key)
        v (if (var? v) @v v)
        v (cond (sequential? v) v
                (fn? v)         (try (v) (catch Exception _ nil))
                :else           nil)]
    (when (and (sequential? v) (seq v) (every? keyword? v))
      (vec v))))

(m/=> registered-levels [:=> [:cat] [:maybe [:vector :keyword]]])

(def ^:dynamic *backend-order*
  "0-arg port: the canonical effort levels, a vector of keywords cheapest
   first, or nil when none are registered. Rebound by tests; default
   `registered-levels`."
  registered-levels)

(defn order
  "The canonical effort levels, or nil when none are registered."
  []
  (*backend-order*))

(m/=> order [:=> [:cat] [:maybe [:vector :keyword]]])

(defn enum
  "The canonical levels as MCP enum strings, or nil when none are registered."
  []
  (some->> (order) (mapv name)))

(m/=> enum [:=> [:cat] [:maybe [:vector :string]]])

(defn validate
  "LEVEL as a canonical effort keyword through ORDER (the canonical levels, or
   nil when none are registered). Accepts a keyword or its string spelling.
   A level ORDER does not name throws ex-info :reasoning/invalid-effort,
   carrying :given and :accepted. With a nil ORDER nothing is refused."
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
