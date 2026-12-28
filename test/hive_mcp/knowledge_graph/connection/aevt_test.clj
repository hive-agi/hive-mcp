(ns hive-mcp.knowledge-graph.connection.aevt-test
  "The AEVT merge-join read paths answer what the per-entity paths answered:
   get-all-edges, pull-edge-batch, the edge-stats aggregates,
   visible-edge-eids and the orphan-edge scan window, on DataScript and on a
   Datahike store in a temp dir."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.knowledge-graph.connection :as conn]
            [hive-mcp.knowledge-graph.connection.aevt :as aevt]
            [hive-mcp.knowledge-graph.edges.queries :as queries]
            [hive-mcp.knowledge-graph.edges.scoped :as scoped]
            [hive-mcp.knowledge-graph.edges.stats :as stats]
            [hive-mcp.knowledge-graph.store.fixtures :as fixtures]
            [hive-mcp.system.sweepers.orphan-edge :as oe]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private datahike-on-classpath?
  "The unit run has no hive-datahike on its classpath. There the Datahike
   fixture would print a 'Could not locate' skip line, which
   bin/test-count-floor.sh reads as a namespace load abort."
  (delay (boolean (some io/resource ["hive_datahike/kg/store.clj"
                                     "hive_datahike/kg/store.cljc"
                                     "hive_datahike/kg/store__init.class"]))))

(defn- both-backends [f]
  (fixtures/datascript-fixture f)
  (when @datahike-on-classpath?
    (fixtures/datahike-fixture f)))

(use-fixtures :each both-backends)

(def ^:private n-edges 300)

(defn- edge-tx [i]
  (cond-> {:kg-edge/id (str "edge-" i)
           :kg-edge/from (if (even? i) (format "%014d-%08x" (+ 20260000000000 i) i) (str "node-" i))
           :kg-edge/to (str "node-to-" (mod i 50))
           :kg-edge/relation ([:implements :refines :depends-on] (mod i 3))
           :kg-edge/source-type ([:automated :co-access :manual] (mod i 3))}
    (pos? (mod i 4)) (assoc :kg-edge/scope (str "scope-" (mod i 5)))
    (zero? (mod i 7)) (assoc :kg-edge/confidence 0.5)))

(defn- seed! []
  (conn/transact-sync! (mapv edge-tx (range n-edges))))

(defn- eids [] (vec (sort (conn/eids-by-attr :kg-edge/id))))

(defn- pull-one-by-one
  "The former pull-edge-batch: one pull-entity per eid."
  [es]
  (into [] (keep #(let [p (conn/pull-entity @#'queries/edge-pull-pattern %)]
                    (when (:kg-edge/id p) (dissoc p :db/id))))
        es))

(deftest merge-join-keeps-only-present-attrs
  (is (= [[1 {:a 10 :b 100}] [2 {:a 20}] [3 {:a 30 :b 300}]]
         (aevt/merge-join :a [[1 10] [2 20] [3 30]] {:b [[0 0] [1 100] [3 300] [4 400]]}))))

(deftest edge-rows-equal-per-entity-pulls
  (seed!)
  (let [es (eids)]
    (testing "one AEVT walk per attribute answers what one pull per eid did"
      (is (= es (mapv first (queries/edge-rows))))
      (is (= (pull-one-by-one es) (mapv second (queries/edge-rows)))))
    (testing "get-all-edges and its scope arity"
      (is (= (pull-one-by-one es) (vec (queries/get-all-edges))))
      (is (= (filterv #(= "scope-2" (:kg-edge/scope %)) (pull-one-by-one es))
             (vec (queries/get-all-edges "scope-2")))))
    (testing "pull-edge-batch keeps input order and drops non-edges"
      (let [batch (concat (reverse (take 20 es)) [99999999])]
        (is (= (pull-one-by-one batch) (queries/pull-edge-batch batch))))
      (is (= [] (queries/pull-edge-batch []))))))

(deftest stats-equal-datalog-aggregates
  (seed!)
  (stats/reset-cache!)
  (stats/refresh!)
  (is (= {:total-edges n-edges
          :by-relation (into {} (conn/query '[:find ?r (count ?e) :where [?e :kg-edge/id] [?e :kg-edge/relation ?r]]))
          :by-scope    (into {} (conn/query '[:find ?s (count ?e) :where [?e :kg-edge/id] [?e :kg-edge/scope ?s]]))}
         (stats/snapshot))))

(deftest visible-edge-eids-equal-datalog
  (seed!)
  (doseq [ss [#{} #{"scope-1"} #{"scope-1" "scope-3" "absent"}]]
    (let [old (vec (sort (distinct (concat (when (seq ss) (conn/query @#'scoped/scoped-eids-query (vec ss)))
                                           (conn/query @#'scoped/unscoped-eids-query)))))]
      (is (= old (scoped/visible-edge-eids ss)) (pr-str ss))))
  (is (= (eids) (scoped/visible-edge-eids nil))))

(deftest orphan-scan-window-equal-per-entity-pulls
  (seed!)
  (let [scan (:scan-fn (oe/config nil))
        es   (vec (conn/eids-by-attr :kg-edge/id))]
    (is (= {:edges (pull-one-by-one (subvec es 100 200)) :taken 100} (scan 100 100)))
    (is (= 0 (:taken (scan n-edges 100))))))
