(ns hive-mcp.crystal.ownership-test
  "Two sessions in ONE project: each wrap takes its own memories and KG edges
   and leaves the other's. Schema-derived facets for the pure rules, and the
   real created-ids buffer under concurrent writers."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.crystal.ownership :as own]
            [hive-mcp.crystal.recall :as recall]
            [hive-schemas.test :as hst]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each
  (fn [t] (recall/flush-created-ids!) (try (t) (finally (recall/flush-created-ids!)))))

(def ^:private Author [:enum "c:1" "c:2" "ling-1" "coordinator" ""])
(def ^:private Named [:set [:enum "c:1" "c:2" "ling-1"]])
(def ^:private Row
  [:map [:id :string]
   [:project-id {:optional true} [:enum "hive" "other"]]
   [:agent-id {:optional true} Author]])

(hst/deftrifecta-from-schema split-created-contract
  hive-mcp.crystal.ownership/split-created
  {:in  [:cat [:vector Row] [:enum "hive" "other"] Named]
   :out [:tuple [:vector :map] [:vector :map]]
   :rel (fn [[entries pid lineage] [mine others]]
          (let [nobody? #(contains? #{nil "" "coordinator"} (:agent-id %))]
            (and
             ;; nothing lost, nothing taken twice
             (= (frequencies entries) (frequencies (into mine others)))
             (every? #(= pid (:project-id %)) mine)
             ;; a named session takes its own; an anonymous one takes nobody's
             (if (seq lineage)
               (every? #(contains? lineage (:agent-id %)) mine)
               (every? nobody? mine))
             (not-any? #(and (= pid (:project-id %))
                             (if (seq lineage) (contains? lineage (:agent-id %)) (nobody? %)))
                       others))))
   :num-tests 200
   :golden-path "test/golden/hive-mcp/crystal/split-created-contract.edn"})

(hst/deftrifecta-from-schema own-edges-contract
  hive-mcp.crystal.ownership/own-edges
  {:in  [:cat
         [:vector [:map
                   [:kg-edge/id :string]
                   [:kg-edge/created-by {:optional true}
                    [:enum "agent:c:1" "agent:c:2" "c:1" "plan_to_kanban:ling-1" "agent:coordinator"
                     "system:batch-recall" "wrap-chain"]]]]
         Named]
   :out [:vector :map]
   :rel (fn [[edges lineage] out]
          (let [labels (if (seq lineage)
                         (into #{} (mapcat (fn [a] [a (str "agent:" a) (str "plan_to_kanban:" a)])) lineage)
                         #{nil "agent:coordinator"})]
            (= out (filterv #(contains? labels (:kg-edge/created-by %)) edges))))
   :num-tests 200
   :golden-path "test/golden/hive-mcp/crystal/own-edges-contract.edn"})

(deftest edge-author-reads-every-writer-label
  (is (= "coordinator:AAA" (own/edge-author {:kg-edge/created-by "agent:coordinator:AAA"})))
  (is (= "ling-1" (own/edge-author {:kg-edge/created-by "plan_to_kanban:ling-1"})))
  (is (= "ling-1" (own/edge-author {:kg-edge/created-by "ling-1"})))
  (is (= "system:batch-recall" (own/edge-author {:kg-edge/created-by "system:batch-recall"}))
      "a system writer is itself, no agent")
  (is (nil? (own/edge-author {}))))

(deftest a-row-is-owned-by-who-had-the-name-when-it-was-written
  (let [t0    #inst "2026-12-31T10:00:00.000Z"
        t1    #inst "2026-12-31T11:00:00.000Z"
        first-holder  {"x" [[(inst-ms t0) (inst-ms t1)]]}
        second-holder {"x" [[(inst-ms t1) nil]]}
        owners (fn [at] [(own/owns? first-holder "x" at) (own/owns? second-holder "x" at)])]
    (testing "a date, an instant and an ISO-8601 string read the same"
      (doseq [at [t0 (inst-ms t0) (.toInstant ^java.util.Date t0) "2026-12-31T10:00:00Z" "2026-12-31T10:59:59.999999Z"
                  "2026-12-31T07:00:00-03:00" "2026-12-31T07:00:00-03:00[America/Sao_Paulo]"
                  "2026-12-31T07:00:00-0300" "2026-12-31T07:00:00.123-0300"]]
        (is (= [true false] (owners at)) (str at))))
    (is (= [false true] (owners t1)) "the name changes hands at the second spawn")
    (is (= [false false] (owners #inst "2026-12-31T09:59:59.999Z")))
    (testing "a row that does not say when is the present holder's, never both"
      (doseq [at [nil "" "yesterday"]]
        (is (= [false true] (owners at)) (pr-str at))))
    (is (= [true false] [(own/owns? {} nil t0) (own/owns? {} "x" t0)])
        "no identity: the anonymous rows only")))

(deftest a-claim-holds-what-was-written-before-its-wrap-began
  (let [claim {:spans {"x" [[10 20]] "y" []} :now 20}]
    (is (= [false true true false] (map #(own/names? claim "x" %) [9 10 19 20])))
    (is (= [true true] (map #(own/names? claim "x" %) [nil "yesterday"]))
        "a row that does not say when counts as written just before the wrap")
    (is (false? (own/names? (assoc claim :now 30) "x" nil)) "and that is after this span")
    (is (false? (own/names? claim "y" 15)) "another wrap counted all of it")
    (is (= [false false false] (map #(own/names? % nil) [#{} {} claim]))
        "a row without an author is nobody's")))

(defn- ids [entries] (set (map :id entries)))

(deftest what-a-failed-wrap-took-goes-back-in-its-order
  (recall/register-created-id! "a-1" "hive" "note" "c:1")
  (recall/register-created-id! "a-2" "hive" "note" "c:1")
  (let [taken (recall/flush-created-ids! "hive" #{"c:1"})]
    (recall/register-created-id! "a-3" "hive" "note" "c:1")
    (recall/register-created-id! "a-1" "hive" "note" "c:1")
    (is (nil? (recall/restore-created-ids! taken)))
    (is (= ["a-2" "a-3" "a-1"] (map :id (recall/get-created-ids)))
        "before what came meanwhile, and none twice")))

(deftest two-sessions-of-one-project-drain-only-their-own
  (recall/register-created-id! "a-1" "hive" "note" "c:1")
  (recall/register-created-id! "b-1" "hive" "note" "c:2")
  (recall/register-created-id! "ling-of-a" "hive" "decision" "ling-1")
  (recall/register-created-id! "a-elsewhere" "other" "note" "c:1")
  (recall/register-created-id! "nobody" "hive" "note")
  (is (= #{"a-1" "ling-of-a"} (ids (recall/flush-created-ids! "hive" #{"c:1" "ling-1"}))))
  (testing "the first wrap took nothing from the second session"
    (is (= #{"b-1"} (ids (recall/flush-created-ids! "hive" #{"c:2"})))))
  (testing "a second wrap finds nothing left of its own"
    (is (= [] (recall/flush-created-ids! "hive" #{"c:1" "ling-1"}))))
  (testing "a caller without identity takes only what no session claims"
    (is (= #{"nobody"} (ids (recall/flush-created-ids! "hive" #{})))))
  (is (= #{"a-elsewhere"} (ids (recall/get-created-ids)))))

(deftest a-write-inside-a-request-is-its-callers
  (ctx/with-request-context {:agent-id nil :caller-id "coordinator:AAA" :project-id "hive" :directory "/tmp"}
    (recall/register-created-id! "m-1" "hive" "note"))
  (is (= ["coordinator:AAA"] (map :agent-id (recall/get-created-ids)))))

(deftest a-drain-loses-no-entry-written-meanwhile
  (let [writers 4
        each    500
        done?   (atom false)
        written (mapv (fn [w] (future (dotimes [i each]
                                        (recall/register-created-id! (str w "-" i) "hive" "note" "c:1"))))
                      (range writers))
        reader  (future (loop [got []]
                          (let [got (into got (recall/flush-created-ids! "hive" #{"c:1"}))]
                            (if @done? got (recur got)))))]
    (run! deref written)
    (reset! done? true)
    (let [got (into @reader (recall/flush-created-ids! "hive" #{"c:1"}))]
      (is (= (* writers each) (count got)) "no entry lost, none taken twice")
      (is (= (* writers each) (count (ids got)))))))
