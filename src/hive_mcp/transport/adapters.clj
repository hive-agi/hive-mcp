(ns hive-mcp.transport.adapters
  "Which namespace registers the adapters of each shipped port.

   An adapter is a method of `registry/open-adapter`, so it exists only once
   its namespace is loaded. A port whose namespace nothing else requires is
   configured, listed and dead: every call to it finds no adapter. The table
   here names the namespace of every shipped port, and boot loads them all
   before the registry binds."
  (:require [hive-mcp.transport.registry :as reg]
            [malli.core :as m]
            [taoensso.timbre :as log]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def port-namespaces
  "Port keyword -> the namespace whose load registers its adapters."
  '{:delivery      hive-mcp.transport.delivery
    :events        hive-mcp.transport.events
    :spawn         hive-mcp.transport.spawn
    :repl          hive-mcp.transport.repl
    :git-editor    hive-mcp.tools.magit
    :task-dispatch hive-mcp.scheduler.task-dispatch})

(def LoadReport
  "Port keyword -> :loaded, or the message of the load failure."
  [:map-of :keyword [:or [:= :loaded] :string]])

(defn load-adapters!
  "Load the namespace of every port of TABLE (default `port-namespaces`). A
   namespace that does not load costs its own port only: it is logged and
   named in the report."
  ([] (load-adapters! port-namespaces))
  ([table]
   (into {}
         (map (fn [[port ns-sym]]
                [port (try
                        (require ns-sym)
                        :loaded
                        (catch Throwable t
                          (log/warn t "transport adapters of" port "did not load from" ns-sym)
                          (str (ex-message t))))]))
         table)))

(defn unserved-ports
  "The ports of STATUS (`registry/status`) that have a chain and no adapter
   that can serve it: none registered, or, with no editor running, only
   adapters of EDITOR-ADAPTERS. Pure."
  [status editor-adapters editor-up?]
  (->> (:ports status)
       (keep (fn [[port {:keys [chain adapters]}]]
               (let [registered (filterv #(get-in adapters [% :registered?]) chain)
                     usable     (if editor-up? registered (remove editor-adapters registered))]
                 (when (and (seq chain) (empty? usable))
                   {:port port :chain (vec chain) :registered registered}))))
       (sort-by :port)
       vec))

(def UnservedPort
  [:map [:port :keyword] [:chain [:vector :keyword]] [:registered [:vector :keyword]]])

(m/=> load-adapters! [:function
                      [:=> [:cat] LoadReport]
                      [:=> [:cat [:map-of :keyword :symbol]] LoadReport]])
(m/=> unserved-ports [:=> [:cat [:maybe [:map [:ports {:optional true}
                                               [:map-of :keyword reg/PortView]]]]
                           [:set :keyword] :boolean]
                      [:vector UnservedPort]])
