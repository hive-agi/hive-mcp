(ns hive-mcp.knowledge-graph.edges.batch-sources-test
  "batch-get-sources: one query for all targets, one relation, one direction."
  (:require [clojure.test :refer [deftest is]]
            [hive-mcp.knowledge-graph.connection :as conn]
            [hive-mcp.knowledge-graph.edges :as edges]
            [hive-mcp.knowledge-graph.edges.m14-support :as sup]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(deftest sources-by-target
  (sup/in-fresh-store
   (fn []
     (doseq [[from to relation] [["n1" "o1" :supersedes] ["n2" "o1" :supersedes]
                                 ["n3" "o2" :supersedes] ["n4" "o2" :refines]
                                 ["n5" "o3" :refines]]]
       (edges/add-edge! {:from from :to to :relation relation :confidence 1.0}))
     (is (= {"o1" #{"n1" "n2"} "o2" #{"n3"}}
            (edges/batch-get-sources :supersedes ["o1" "o2" "o3" "n1" "zz" "o1"])
            (edges/batch-get-sources :supersedes #{"o1" "o2"})))
     (is (= {} (edges/batch-get-sources :supersedes []) (edges/batch-get-sources :supersedes nil)))
     (let [queries (atom 0) query conn/query]
       (with-redefs [conn/query (fn [& args] (swap! queries inc) (apply query args))]
         (edges/batch-get-sources :supersedes (map str (range 200))))
       (is (= 1 @queries))))))
