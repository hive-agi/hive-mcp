(ns hive-mcp.tools.swarm.registry-contract-test
  "Contract facets for the lings registry's event sync: start answers the
   running SyncState, stop returns to not-running, and both are idempotent.
   The DataScript-backed reads need hive-datascript and are covered by the
   test-swarm suites."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.channel.lineage :as lineage]
            [hive-mcp.hivemind.core :as hivemind]
            [hive-mcp.swarm.delegate :as delegate]
            [hive-mcp.tools.swarm.registry :as reg]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :as golden]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn sync-cycle
  "Subject: start sync N times, read the flag, stop it, read it again."
  [n]
  (reg/stop-registry-sync!)
  (let [states (vec (repeatedly n reg/start-registry-sync!))
        running (reg/registry-sync-running?)]
    (reg/stop-registry-sync!)
    {:started (mapv :running states) :running running
     :stopped (boolean (reg/registry-sync-running?))}))

(deftrifecta-from-schema registry-sync-starts-once-and-stops
  #'sync-cycle
  {:in [:int {:min 1 :max 3}]
   :out [:map [:started [:vector :boolean]] [:running :boolean] [:stopped :boolean]]
   :rel (fn [n out] (= out {:started (vec (repeat n true)) :running true :stopped false}))
   :num-tests 10})

(golden/deftest-golden registry-sync-golden
  "test/golden/hive-mcp/tools/swarm/registry-sync.edn"
  (sync-cycle 2))

(defn- register-by-event!
  "Hand EVENT to the registry sync over ROWS, id -> row, with an empty spawn
   journal. Answers the registry writes and the journal's links."
  [rows event]
  (let [calls (atom [])
        store {'add-slave!    (fn [id opts] (swap! calls conj [:add id opts]) {})
               'update-slave! (fn [id updates] (swap! calls conj [:update id updates]) {})
               'get-slave     (fn [id] (get rows id))}]
    (with-redefs [lineage/spawn-journal (atom [])
                  delegate/ensure-adapters! (constantly nil)
                  delegate/resolve-var (fn [_ sym] (get store sym))
                  hivemind/register-agent! (constantly nil)]
      (#'reg/handle-ling-registered event)
      {:writes @calls
       :links  (mapv (juxt :id :parent) (lineage/spawns []))})))

(deftest a-ling-the-editor-announces-is-journaled-below-its-parent
  (testing "the parent has a row"
    (let [{:keys [writes links]} (register-by-event! {"coordinator:A" {:slave/id "coordinator:A"}}
                                                     {"slave-id" "vterm-ling" "parent-id" "coordinator:A"})]
      (is (= [["vterm-ling" "coordinator:A"]] links))
      (is (= "coordinator:A" (get-in writes [0 2 :parent])))))
  (testing "the parent has none: it is kept as an id, not as a dangling lookup ref"
    (let [{:keys [writes links]} (register-by-event! {} {:slave-id "vterm-ling" :parent-id "coordinator:A"})]
      (is (= [["vterm-ling" "coordinator:A"]] links))
      (is (nil? (get-in writes [0 2 :parent])))
      (is (= [:update "vterm-ling" {:slave/parent-id "coordinator:A"}] (peek writes)))))
  (testing "registered already, by a path that did not say whose it is"
    (is (= {:writes [] :links [["vterm-ling" "coordinator:A"]]}
           (register-by-event! {"vterm-ling" {:slave/id "vterm-ling"}}
                               {:slave-id "vterm-ling" :parent-id "coordinator:A"})))))

(deftest stopping-a-stopped-sync-is-a-noop
  (reg/stop-registry-sync!)
  (is (nil? (reg/stop-registry-sync!))))
