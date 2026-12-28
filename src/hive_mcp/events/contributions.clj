;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-mcp.events.contributions
  "Who registers event handlers and effects, when the kernel does not know them.

   The mechanism is `hive-mcp.spi.contributions`, shared with every other
   thing a domain gives the kernel. This namespace is the EVENTS view of it:
   the two kinds (`:handlers`, `:effects`), the manifest of domains still
   shipped inside core, and `declared-events`, which is what
   `events.handlers/expected-events` is built from.

   A domain contributes

       (contribute! :handlers :kanban
                    {:install! #'register-handlers!
                     :events   #{:kanban/done :kanban/sync}
                     :addon    :hive-kanban})

   from its addon's `initialize!`. Until it is an addon it is declared instead
   in `resources/hive-mcp/event-contributions.edn`, whose symbols are resolved
   at boot rather than required. An entry that does not resolve is ABSENT: the
   domain is not in this build, its events drop out of `declared-events`, and
   `verify-handlers!` stops demanding handlers nobody promised."
  (:require [malli.core :as m]
            [hive-mcp.spi.contributions :as contrib]
            [hive-spi.log.ports :as log-ports]))

(def manifest-resource
  "Classpath resource naming the event domains still shipped inside core."
  "hive-mcp/event-contributions.edn")

(def kinds
  "What can be contributed here. :handlers register event handlers, :effects
   register effects and coeffects."
  #{:handlers :effects})

(defonce ^:private started-kinds
  ^{:doc "The kinds `register-all!` has run for."}
  (atom #{}))

(defn- install-late!
  "Call the :install! of a contribution that came after `register-all!`. A
   failure is logged and, as there, never reaches the contributor."
  [kind key {:keys [install!]}]
  (try
    (install!)
    (catch Throwable t
      (log-ports/error "[hive-events] late contribution failed to install:"
                       kind key (ex-message t)))))

(defn contribute!
  "Register KEY as a contributor of KIND (:handlers or :effects). ENTRY is
   {:install! ifn, :events #{event-id ...}, :addon kw}; :install! is called
   with no arguments by `register-all!`, or at once when that already ran for
   KIND: the events start before the addons do. Returns KEY."
  [kind key entry]
  {:pre [(contains? kinds kind) (ifn? (:install! entry))]}
  (contrib/contribute! kind key (merge {:events #{}} entry))
  (when (contains? @started-kinds kind)
    (install-late! kind key entry))
  key)

(m/=> contribute! [:=> [:cat :keyword :keyword [:map [:install! ifn?] [:events {:optional true} [:set :keyword]]]] :keyword])

(defn forget!
  "Drop KEY from KIND. Returns nil."
  [kind key]
  (contrib/forget! kind key))

(m/=> forget! [:=> [:cat :keyword :keyword] :nil])

(defn contributed
  "Everything contributed for KIND, as {key entry}."
  [kind]
  (contrib/contributed kind))

(m/=> contributed [:=> [:cat :keyword] [:map-of :keyword :map]])

(defn declared-events
  "Every event id the contributed HANDLERS say they register. The union is
   what the kernel may honestly expect to find in the registry."
  []
  (into #{} (mapcat :events) (vals (contributed :handlers))))

(m/=> declared-events [:=> [:cat] [:set :keyword]])

(defn read-manifest
  "The in-core manifest as data: {:handlers [entry ...] :effects [entry ...]}."
  []
  (contrib/read-manifest manifest-resource))

(m/=> read-manifest [:=> [:cat] [:map [:handlers [:vector :map]] [:effects [:vector :map]]]])

(defn load-manifest!
  "Contribute every in-core event domain the manifest names. Returns
   {kind {:contributed [key ...] :absent [key ...]}}."
  []
  (contrib/load-manifest! manifest-resource))

(m/=> load-manifest! [:=> [:cat] :map])

(defn register-all!
  "Call every contributed :install! for KIND. Later contributions of KIND are
   installed as they arrive. Returns {:ran [key ...] :failed {key throwable}}."
  [kind]
  (swap! started-kinds conj kind)
  (contrib/register-all! kind))

(m/=> register-all! [:=> [:cat :keyword] :map])

(defn reset!!
  "Forget every event contribution and that any was registered. For tests; the
   live boot path re-runs `load-manifest!` and the addons re-contribute at
   initialize!."
  []
  (reset! started-kinds #{})
  (run! contrib/reset-kind! kinds)
  nil)

(m/=> reset!! [:=> [:cat] :nil])
