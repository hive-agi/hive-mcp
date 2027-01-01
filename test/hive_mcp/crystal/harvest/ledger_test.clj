(ns hive-mcp.crystal.harvest.ledger-test
  "A stretch of an agent's time is counted by one wrap: it takes the stretch
   before it reads, and puts it back when it stored nothing."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.crystal.harvest.ledger :as ledger]
            [hive-schemas.test :as hst]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each
  (fn [t] (with-redefs [ledger/counted (atom {})] (t))))

(defn- at?
  "Whether one of STRETCHES covers the moment T."
  [stretches t]
  (boolean (some (fn [[from until]] (and (<= from t) (or (nil? until) (< t until))))
                 stretches)))

(hst/deftrifecta-from-schema uncounted-contract
  hive-mcp.crystal.harvest.ledger/uncounted
  {:in  [:cat
         [:map-of [:tuple [:enum "hive" nil] [:enum "a" "b"]]
          [:vector [:enum [0 4] [4 8] [11 13] [14 40]]]]
         [:enum "hive" nil]
         [:map-of [:enum "a" "b" "c"]
          [:vector [:enum [0 5] [3 9] [10 20] [12 nil] [25 30]]]]
         [:enum 0 7 15 50]]
   :out [:map-of :string [:vector ledger/Stretch]]
   :rel (fn [[counted project-id spans now] left]
          (and (= (set (keys spans)) (set (keys left)))
               ;; a moment is left exactly when it was the session's, has passed,
               ;; and no wrap of this project counted it
               (every? (fn [[id t]]
                         (= (at? (get left id) t)
                            (and (< t now)
                                 (at? (get spans id) t)
                                 (not (at? (get counted [project-id id]) t)))))
                       (for [id (keys spans), t (range 60)] [id t]))))
   :num-tests 200
   :golden-path "test/golden/hive-mcp/crystal/harvest/uncounted-contract.edn"})

(deftest a-stretch-is-taken-once-and-given-back-whole
  (let [spans {"a" [[0 nil]]}
        shown (ledger/waiting "hive" spans 10)
        one   (ledger/take! "hive" spans 10)]
    (is (= one shown) "looking takes nothing")
    (is (= {:spans {"a" [[0 10]]} :now 10} one))
    (is (= {:spans {"a" [[10 12]]} :now 12} (ledger/take! "hive" spans 12)))
    (testing "another project's wraps count for themselves"
      (is (= {"a" [[0 12]]} (:spans (ledger/take! "other" spans 12)))))
    (testing "given back, the next wrap takes it with what came since"
      (is (nil? (ledger/give-back! "hive" one)))
      (is (= {"a" [[0 10] [12 15]]} (:spans (ledger/take! "hive" spans 15)))))
    (testing "nothing is left for a wrap at the same moment, which is named all the same"
      (is (= {"a" []} (:spans (ledger/take! "hive" spans 15)))))))

(deftest of-wraps-at-the-same-time-one-gets-the-stretch
  (let [go     (promise)
        claims (mapv (fn [_] (future @go (ledger/take! "hive" {"a" [[0 nil]]} 1000)))
                     (range 16))]
    (deliver go true)
    (is (= {[[0 1000]] 1, [] 15}
           (frequencies (map #(get-in @% [:spans "a"]) claims))))))

(deftest the-ledger-forgets-the-agents-counted-longest-ago
  (with-redefs [ledger/counted-cap 2]
    (doseq [[id now] [["a" 10] ["b" 20] ["c" 30]]]
      (ledger/take! "hive" {id [[0 nil]]} now))
    (is (= {"a" [[0 40]] "b" [[20 40]] "c" [[30 40]]}
           (:spans (ledger/take! "hive" (zipmap ["a" "b" "c"] (repeat [[0 nil]])) 40))))))
