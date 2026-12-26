(ns hive-mcp.saa.core-seed
  "Seed the SAA registry as the synthetic `:saa/core` owner: the DefaultPhaseProvider,
   DefaultObservationScorer, NoopPlanSynthesizer, the neutral DEFAULT tool-intent
   entries that back every provider-scoped tool resolution, and the :dag-wave
   dispatch mode over the kernel DAG scheduler. No plan store is seeded.

   Seeds on every load of this namespace, so the registry is populated before any
   addon `(hooks [this])` walk arrives. Registering under :saa/core is a same-owner
   replace, so each load leaves the :saa/core entries this code builds.

   External addons can never deregister `:saa/core` entries because
   `deregister-by-owner!` is invoked only with the addon's own id."
  (:require [hive-mcp.saa.registry :as registry]
            [hive-mcp.saa.types :as types]
            [hive-mcp.saa.adapters :as adapters]
            [hive-mcp.saa.scorer :as scorer]
            [hive-mcp.saa.planner :as planner]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private core-owner :saa/core)

(def ^:private default-tool-intents
  "Neutral capability → neutral tool tokens. No vendor strings."
  {:read   ["read" "view"]
   :search ["grep" "glob" "find"]
   :web    ["web-fetch" "web-search"]
   :write  ["write" "edit"]
   :exec   ["bash" "shell"]})

(defn- seed-phase-provider!
  "Seed the DefaultPhaseProvider under :saa/default."
  []
  (registry/register-by-key!
   core-owner :saa/phase-provider
   [(types/saa-registry-entry :saa/phase-provider
                              {:provider (adapters/->default-phase-provider)
                               :owner core-owner})])
  1)

(defn- seed-scorer!
  "Seed the DefaultObservationScorer under :saa/default."
  []
  (registry/register-by-key!
   core-owner :saa/scorer
   [(types/saa-registry-entry :saa/scorer
                              {:scorer (scorer/->default-scorer)
                               :owner core-owner})])
  1)

(defn- seed-planner!
  "Seed the NoopPlanSynthesizer under :saa/default."
  []
  (registry/register-by-key!
   core-owner :saa/planner
   [(types/saa-registry-entry :saa/planner
                              {:planner (planner/->noop-planner)
                               :owner core-owner})])
  1)

(defn- seed-tool-intents!
  "Seed the neutral DEFAULT tool-intent entries for #{:read :search :web :write :exec}."
  []
  (doseq [[intent tools] default-tool-intents]
    (registry/register-by-key!
     core-owner :saa/tool-intent
     [(types/saa-registry-entry :saa/tool-intent
                                {:intent intent :tools tools :owner core-owner})]))
  (count default-tool-intents))

(defn dag-wave-dispatch-fn
  "Build the :dag-wave dispatch fn over a scheduler port.
   `start-dag!` is (fn [plan-id opts]) => {:plan-id _ ...}.
   The returned fn is (fn [plan agent-id ctx]) => {:wave-id _ :result _}: it
   starts the plan with {:cwd (:directory ctx)} plus :run-id when ctx has one;
   the wave id is the run id, else the scheduler's plan id."
  [start-dag!]
  (fn [plan _agent-id ctx]
    (let [rid (:run-id ctx)
          res (start-dag! (:id plan)
                          (cond-> {:cwd (:directory ctx)}
                            rid (assoc :run-id rid)))]
      {:wave-id (or rid (str (:plan-id res)))
       :result  (assoc res :status :dispatched)})))

(def StartDag
  "The scheduler port: (fn [plan-id opts]) => {:plan-id _ ...}."
  [:=> [:cat :any [:map [:cwd :any] [:run-id {:optional true} :any]]]
   [:map [:plan-id {:optional true} :any]]])

(def DispatchFn
  "A :saa/dispatch-mode fn: (fn [plan agent-id ctx]) => {:wave-id _ :result _}."
  [:=> [:cat [:maybe :map] :any [:maybe :map]]
   [:map [:wave-id :string] [:result [:map [:status [:= :dispatched]]]]]])

(m/=> dag-wave-dispatch-fn [:=> [:cat StartDag] DispatchFn])

(defn- scheduler-start-dag!
  "The kernel DAG scheduler's start-dag!, resolved when a wave is dispatched."
  [plan-id opts]
  ((requiring-resolve 'hive-mcp.scheduler.dag-waves/start-dag!) plan-id opts))

(defn- seed-dispatch-modes!
  "Seed the kernel's own :dag-wave execution mode."
  []
  (registry/register-by-key!
   core-owner :saa/dispatch-mode
   [(types/saa-registry-entry :saa/dispatch-mode
                              {:mode :dag-wave
                               :dispatch (dag-wave-dispatch-fn scheduler-start-dag!)
                               :owner core-owner})])
  1)

(defn- seed!
  "Register every :saa/core seed. Returns the count registered per child registry."
  []
  {:providers      (seed-phase-provider!)
   :scorers        (seed-scorer!)
   :planners       (seed-planner!)
   :tool-intents   (seed-tool-intents!)
   :dispatch-modes (seed-dispatch-modes!)})

(def installed
  "Counts registered per child registry by the latest load of this namespace.
   Evaluating it seeds :saa/core, so every load re-seeds."
  (let [result (seed!)]
    (log/info "[saa.core-seed] seeded :saa/core owner" result)
    result))

(defn install!
  "Deregister every :saa/core entry, then seed again (test/REPL). Returns the
   count registered per child registry."
  []
  (registry/deregister-by-owner! core-owner)
  (let [result (seed!)]
    (log/info "[saa.core-seed] re-seeded :saa/core owner" result)
    result))

(def SeedCounts
  "Counts registered per child registry by one seed pass."
  [:map
   [:providers [:= 1]]
   [:scorers [:= 1]]
   [:planners [:= 1]]
   [:tool-intents [:int {:min 0}]]
   [:dispatch-modes [:= 1]]])

(m/=> install! [:=> [:cat] SeedCounts])
