(ns hive-mcp.tools.consolidated.addon
  "Consolidated addon diagnostics tool."
  (:require [clojure.data.json :as json]
            [hive-mcp.addons.boot-health :as boot-health]
            [hive-mcp.addons.doctor :as doctor]
            [hive-mcp.server.warmup :as warmup]
            [hive-mcp.tools.cli :refer [make-cli-handler]]
            [hive-mcp.tools.result-bridge :as rb]
            [malli.core :as m]
            [hive-mcp.tools.core :as tc]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- normalize-doctor-input
  [params]
  (let [addon-id (or (:addon-id params) (:addon_id params))
        features-present? (or (contains? params :emacs-features)
                              (contains? params :emacs_features))
        features (or (:emacs-features params) (:emacs_features params))
        timeout-ms (or (:timeout-ms params) (:timeout_ms params))]
    (cond-> {:addon-id addon-id}
      (:directory params) (assoc :directory (:directory params))
      features-present? (assoc :emacs-features (vec (or features [])))
      timeout-ms (assoc :timeout-ms timeout-ms))))

(defn handle-readiness
  "Boot readiness probe: expected vs discovered vs mounted addons, the memory
   store's promise, and every issue. Answers \"expected N addons, mounted M\".

   `:warmup` is the OTHER readiness fact — whether this process is still
   booting and how long a call arriving now would wait
   (`hive-mcp.server.warmup/snapshot`). A new user asking \"is it up?\" gets
   one answer covering both: the roster it should have and whether its handlers
   are serving yet. Read-only; it waits for nothing."
  [_params]
  (let [report (boot-health/readiness-report)]
    {:type "text"
     :text (json/write-str (assoc report :warmup (warmup/snapshot)))
     :isError (not (:ready? report))}))

(m/=> handle-readiness [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-doctor
  "Run the read-only addon doctor and return its evidence report as JSON.
   Without an addon_id it answers the boot readiness probe instead."
  [params]
  (let [input (normalize-doctor-input params)]
    (if (nil? (:addon-id input))
      (handle-readiness params)
      (rb/result->mcp
       (rb/try-result :addon-doctor/failed
                      #(doctor/run-doctor input))))))

(m/=> handle-doctor [:=> [:cat [:maybe :map]] tc/McpResponse])

(def handlers
  {:doctor    handle-doctor
   :readiness handle-readiness})

(def handle-addon
  (make-cli-handler #'handlers))

(def tool-def
  {:name "addon"
   :consolidated true
   :description
   "Addon diagnostics. readiness (or doctor with no addon_id) answers the boot roster: expected N addons, mounted M, whether the memory store an addon promised arrived, and every degradation — ask it before concluding a capability is missing on this machine. doctor discovers the manifest, resolves its constructor, scans dependency boundaries, checks live lifecycle/health and capability parity, verifies declared or requested Emacs features, and emits a versioned evidence report. The live addon is never initialized, stopped, or re-registered. Use command='help' to list commands."
   :inputSchema
   {:type "object"
    :properties
    {"command" {:type "string"
                :enum ["doctor" "readiness" "help"]
                :description "Addon operation to perform"}
     "addon_id" {:type "string"
                 :description "Stable addon ID, e.g. hive.emacs. Omit for the boot readiness report."}
     "directory" {:type "string"
                  :description "Optional addon project root for deps.edn and src namespace boundary scans"}
     "emacs_features" {:type "array"
                       :items {:type "string"}
                       :description "Optional expected Emacs feature symbols; overrides manifest :addon/doctor hints"}
     "timeout_ms" {:type "integer"
                   :minimum 1
                   :maximum 30000
                   :description "Per-feature live Emacs probe timeout (default 3000)"}}
    :required ["command"]}
   :handler #'handle-addon})

(def tools [tool-def])

