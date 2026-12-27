(ns hive-mcp.backends.knowledge-graph.batch-sources-datahike-test
  "batch-get-sources on a throwaway Datahike store: with the production norms it
   reads the value indexes, without them it queries, and both answer the same."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.knowledge-graph.connection :as conn]
            [hive-mcp.knowledge-graph.edges :as edges]
            [hive-mcp.knowledge-graph.store.harness :as harness]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private with-norms
  (assoc-in (harness/datahike-factory) [:store-opts :core-norms-resource] "hive_mcp/norms/kg"))

(defn- answers [factory]
  (harness/with-disposable-store
   factory (harness/thread-local-isolation :sync-writes? true)
   (fn []
     (doseq [[from to relation] [["n1" "o1" :supersedes] ["n2" "o1" :supersedes]
                                 ["n3" "o2" :supersedes] ["n4" "o2" :refines]
                                 ["n5" "o3" :refines]]]
       (edges/add-edge! {:from from :to to :relation relation :confidence 1.0}))
     {:indexed? (some? (conn/index-reader [:kg-edge/relation :kg-edge/to]))
      :queries  (let [n (atom 0) query conn/query]
                  (with-redefs [conn/query (fn [& args] (swap! n inc) (apply query args))]
                    (edges/batch-get-sources :supersedes ["o1" "o2"])
                    @n))
      :sources  (edges/batch-get-sources :supersedes ["o1" "o2" "o3" "n1" "zz" "o1"])
      :after    (do (edges/remove-edges-for-node! "n3")
                    (edges/batch-get-sources :supersedes #{"o1" "o2"}))})))

(deftest indexed-and-unindexed-stores-answer-the-same
  (if-not (harness/available? with-norms)
    (println "Datahike is not on the classpath, skipping")
    (let [sources {"o1" #{"n1" "n2"} "o2" #{"n3"}}
          after   {"o1" #{"n1" "n2"}}]
      (testing "production norms"
        (is (= {:indexed? true :queries 0 :sources sources :after after} (answers with-norms))))
      (testing "no norms, so no value index"
        (is (= {:indexed? false :queries 1 :sources sources :after after}
               (answers (harness/datahike-factory))))))))
