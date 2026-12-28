(ns hive-mcp.tools.swarm.core
  "Core utilities for swarm tool handlers including response builders and swarm availability check."
  (:require [hive-spi.editor.services :as svc]
            [clojure.data.json :as json]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn vessel-registered?
  "True when a :vessel capability is registered in this JVM. A vessel whose
   editor daemon never answers is never asked: the capability is there, the
   daemon is not, and every vessel op would wait out its timeout before
   failing. The editor is an optional vessel (vterm/claude lings, elisp slave
   tables), so a headless host answers without it."
  []
  (boolean (seq (get (svc/registered) :vessel))))

(m/=> vessel-registered? [:=> [:cat] :boolean])

(defn swarm-addon-available?
  "True when a :vessel :dispatch capability is registered and reports the swarm addon loaded.
   The vessel is asked only when one is registered, so a host with no editor
   pays no timeout."
  []
  (and (vessel-registered?)
       (= "t" (:result (svc/invoke :vessel :dispatch {:op :swarm/available?} 2000)))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def SwarmResponse
  "One MCP text response, as every swarm handler answers."
  [:map [:type [:= "text"]] [:text :string] [:isError {:optional true} :boolean]])

(def SwarmError
  [:map [:type [:= "text"]] [:text :string] [:isError [:= true]]])

(m/=> addon-not-loaded-error [:=> [:cat] SwarmError])

(m/=> dispatch-unavailable-error [:=> [:cat] SwarmError])

(m/=> mcp-error [:=> [:cat :any] SwarmError])

(m/=> mcp-error-json [:=> [:cat :any] SwarmError])

(m/=> mcp-success [:=> [:cat :any] [:map [:type [:= "text"]] [:text :string]]])

(m/=> mcp-timeout-error
  [:=> [:cat :any [:* [:cat [:= :extra-data] [:maybe :map]]]] SwarmError])

(m/=> swarm-addon-available? [:=> [:cat] :boolean])

(defn mcp-success
  "Build a successful MCP response."
  [data]
  {:type "text" :text (if (string? data) data (json/write-str data))})

(defn mcp-error
  "Build an error MCP response."
  [message]
  {:type "text" :text message :isError true})

(defn mcp-error-json
  "Build an error MCP response with JSON payload."
  [data]
  {:type "text" :text (json/write-str data) :isError true})

(defn mcp-timeout-error
  "Build a timeout error response."
  [operation & {:keys [extra-data]}]
  (let [base {:error (str operation " timed out")
              :status "timeout"}
        data (if extra-data (merge base extra-data) base)]
    {:type "text" :text (json/write-str data) :isError true}))

(defn addon-not-loaded-error
  "Return the standard error when no swarm host answers."
  []
  {:type "text" :text "Swarm host unavailable: no :vessel :dispatch capability is registered, or the vessel reports its swarm addon unloaded." :isError true})

(defn dispatch-unavailable-error
  "The error `swarm dispatch` answers when no editor vessel hosts the legacy
   swarm: it names the headless route that works without an editor."
  []
  {:type "text"
   :text (str "Swarm host unavailable: `swarm dispatch` goes through an editor vessel, "
              "and none is registered (or its swarm addon is unloaded). "
              "Without an editor, use `agent dispatch` (agent_id, prompt): it hands the "
              "task to the ling's headless backend and `agent collect` reads its result.")
   :isError true})

(defmacro with-swarm
  "Execute body only if swarm addon is available."
  [& body]
  `(if (swarm-addon-available?)
     (do ~@body)
     (addon-not-loaded-error)))
