(ns hive-mcp.server.transport.a2a-mount
  "Where hive-mcp meets A2A: through the IAddon port, never through an A2A
   implementation.

   hive-mcp serves no A2A wire itself. The A2A v1 server is the hive.a2a
   addon (io.github.hive-agi/hive-a2a, the propolis repository's
   modules/hive-a2a): it implements hive-addon's IAddon, is discovered from
   its META-INF/hive-addons manifest like any addon, and owns the agent card,
   the JSON-RPC binding and the task lifecycle on propolis's shapes. Its
   config comes from config.edn :services :a2a through the manifest resolver.

   This namespace only answers whether that addon is mounted. It names no
   hive-a2a or propolis namespace: the registry lookup is a port value, so
   hive-mcp loads, and answers \"A2A not mounted\", when the module is absent."
  (:require [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def addon-id
  "The addon id the A2A module registers under (its manifest :addon/id)."
  "hive.a2a")

(def artifact
  "The coordinate that provides `addon-id`."
  "io.github.hive-agi/hive-a2a")

(def not-mounted-reason
  (str "A2A not mounted: addon " addon-id " (" artifact
       ") is not on the classpath or did not initialize"))

(def AddonEntry
  "A host addon-registry entry, as hive-mcp.addons.core/get-addon-entry
   answers it; nil when nothing is registered under the id."
  [:maybe [:map [:state {:optional true} :keyword]]])

(def Port
  "A port value: a function the host hands in."
  [:fn {:error/message "must be a function" :gen/schema :nil :gen/fmap (fn [_] (constantly nil))}
   ifn?])

(def A2AStatus
  "What the A2A seam answers."
  [:or
   [:map [:status [:= :mounted]] [:addon [:= "hive.a2a"]] [:health :map]]
   [:map [:status [:= :not-mounted]] [:addon [:= "hive.a2a"]]
    [:reason :string] [:state {:optional true} [:maybe :keyword]]]])

(defn status-of
  "Pure. The A2A status read from the registry ENTRY of `addon-id` and the
   addon's HEALTH map (nil when it was not asked). Mounted means registered,
   :active, and reporting health; anything else is not mounted, with the
   registry state when there is one."
  [entry health]
  (if (and (= :active (:state entry)) (map? health))
    {:status :mounted :addon addon-id :health health}
    (cond-> {:status :not-mounted :addon addon-id :reason not-mounted-reason}
      entry (assoc :state (:state entry)))))

(m/=> status-of [:=> [:cat AddonEntry [:maybe :map]] A2AStatus])

(defn- default-lookup []
  (some-> (requiring-resolve 'hive-mcp.addons.core/get-addon-entry)
          (as-> f (f addon-id))))

(defn- default-health [entry]
  (when-let [addon (:addon entry)]
    (when-let [health (requiring-resolve 'hive-addon.protocol/health)]
      (try (health addon) (catch Exception _ nil)))))

(defn a2a-status
  "The A2A status of this host. Arity 0 reads the host addon registry;
   arity 2 takes the LOOKUP (0-arity, answers the registry entry) and HEALTH
   (entry -> health map) ports. Never throws."
  ([] (a2a-status default-lookup default-health))
  ([lookup health]
   (let [entry (try (lookup) (catch Exception _ nil))]
     (status-of entry (when entry (try (health entry) (catch Exception _ nil)))))))

(m/=> a2a-status
      [:function
       [:=> [:cat] A2AStatus]
       [:=> [:cat Port Port] A2AStatus]])
