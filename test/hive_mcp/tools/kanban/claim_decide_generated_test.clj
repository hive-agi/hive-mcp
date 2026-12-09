(ns hive-mcp.tools.kanban.claim-decide-generated-test
  "The generated `claim/decide` (CBC-PILOT, card 20261204134929-2ae62da6)
   against the handwritten decide it replaced, copied below verbatim from
   staging 130bf077: equal on the whole finite input domain of the card's fact
   sheet (eight owners, thirteen claims, nil/false/true for each flag), and on
   non-boolean truthy and falsy flag values."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.kanban.claim :as claim]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn- handwritten-decide
  "claim/decide as written by hand before it was generated (claim.clj:67-85
   at staging 130bf077)."
  [{:keys [claim owner steal? holder-live? same-lineage?]}]
  (let [owner (claim/owner-key owner)
        holder (claim/owner-key (:owner claim))]
    (cond
      (nil? owner)                         :skip
      (nil? holder)                        :take
      (or (= owner holder) same-lineage?)  :keep
      steal?                               :steal
      (false? holder-live?)                :reclaim
      :else {:refused true :holder (:owner claim) :since (:since claim)})))

(def ^:private owners
  [nil "" "  " "coordinator:7" "coordinator:7-hive" "coordinator:8" "ling-a" "ling-b"])

(def ^:private claims
  (into [nil] (for [h ["" "coordinator:7" "coordinator:7-hive" "coordinator:8" "ling-a" "ling-b"]
                    s [nil "t1"]]
                {:owner h :since s})))

(defn- inputs [flags live]
  (for [o owners c claims st flags lv live ln flags]
    {:claim c :owner o :steal? st :holder-live? lv :same-lineage? ln}))

(deftest generated-decide-equals-the-handwritten-one-on-the-whole-domain
  (let [domain (vec (inputs [nil false true] [nil false true]))
        diffs (remove #(= (handwritten-decide %) (claim/decide %)) domain)]
    (is (= 2808 (count domain)))
    (is (empty? diffs) (pr-str (take 3 diffs)))
    (testing "every verdict is reached"
      (is (= #{:skip :take :keep :steal :reclaim :refused}
             (set (map #(if (claim/refused? %) :refused %) (map claim/decide domain))))))))

(deftest generated-decide-reads-flags-by-truthiness
  (let [domain (vec (inputs ["yes" 0] [true false nil "x"]))
        diffs (remove #(= (handwritten-decide %) (claim/decide %)) domain)]
    (is (= 2496 (count domain)))
    (is (empty? diffs) (pr-str (take 3 diffs)))))

(deftest a-steal-wins-over-a-dead-holder
  (testing "the precedence no test pinned (fact sheet 20261204215229-761e60f5)"
    (is (= :steal (claim/decide {:claim {:owner "ling-b"} :owner "ling-a"
                                 :steal? true :holder-live? false})))))

(deftest a-blank-owner-skips
  (testing "the uncovered owner case of the fact sheet: non-nil owner, nil owner key"
    (is (= :skip (claim/decide {:claim {:owner "ling-b"} :owner "  "})))))
