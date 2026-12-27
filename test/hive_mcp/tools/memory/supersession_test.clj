(ns hive-mcp.tools.memory.supersession-test
  "Which hits a newer entry hides: live and visible newer entries only, chains
   and cycles end, and the graph is read once per level, not once per hit."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-mcp.tools.memory.supersession :as s]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private now (java.time.Instant/parse "2026-12-23T00:00:00Z"))
(def ^:private past "2026-12-22T20:00:00-03:00[America/Bahia]")
(def ^:private future* "2027-03-23T00:08:51.813430106-03:00[America/Bahia]")

(defn- reader
  "A newer-of over GRAPH ({old #{new}}) that records what it was asked."
  [graph asked]
  (fn [ids] (swap! asked conj (set ids)) (select-keys graph ids)))

(defn- judged
  "judge over GRAPH with ENTRIES ({id entry}) in the store; [verdict reads fetches]."
  [graph entries opts]
  (let [asked (atom []) fetched (atom [])]
    [(s/judge (merge {:newer-of (reader graph asked)
                      :fetch    (fn [ids]
                                  (swap! fetched conj (set ids))
                                  {:entries (vec (keep entries ids)) :incomplete? false})
                      :now      now}
                     opts))
     @asked @fetched]))

(defn- entry [id & {:as more}] (merge {:id id :project-id "p"} more))

(deftest a-live-newer-entry-hides-the-old-one
  (let [[verdict reads fetches] (judged {"old" #{"new"}} {"new" (entry "new")}
                                        {:ids ["x" "old" "y"]})]
    (is (= {:hidden #{"old"} :newest {"old" #{"new"}} :cycles [] :unconfirmed? false} verdict))
    (is (= [#{"x" "old" "y"} #{"new"}] reads) "all candidates in one read, then one level up")
    (is (= [#{"new"}] fetches))))

(deftest nothing-superseded-costs-one-graph-read-and-no-store-read
  (let [ids (mapv str (range 200))
        [verdict reads fetches] (judged {} {} {:ids ids})]
    (is (= #{} (:hidden verdict)))
    (is (= [(set ids)] reads))
    (is (= [] fetches))))

(deftest a-newer-entry-among-the-hits-is-not-fetched
  (let [[verdict _ fetches] (judged {"old" #{"new"}} {} {:ids ["old" "new"] :known [(entry "new")]})]
    (is (= #{"old"} (:hidden verdict)))
    (is (= [] fetches))))

(deftest a-newer-entry-that-is-not-live-or-not-visible-hides-nothing
  (doseq [[why entries opts] [["deleted" {} {}]
                              ["expired" {"new" (entry "new" :expires past)} {}]
                              ["unreadable expiry" {"new" (entry "new" :expires "soon")} {}]
                              ["outside the scope" {"new" (entry "new" :project-id "q")} {:project-ids ["p"]}]
                              ["no project, scoped" {"new" (entry "new" :project-id nil)} {:project-ids ["p"]}]]]
    (testing why
      (is (= #{} (:hidden (first (judged {"old" #{"new"}} entries (assoc opts :ids ["old"]))))))))
  (testing "expired among the hits"
    (is (= #{} (:hidden (first (judged {"old" #{"new"}} {}
                                       {:ids ["old"] :known [(entry "new" :expires past)]}))))))
  (testing "one live newer entry is enough"
    (is (= #{"old"} (:hidden (first (judged {"old" #{"gone" "new"}} {"new" (entry "new" :expires future*)}
                                            {:ids ["old"] :project-ids ["p"]}))))))
  (testing "a blank expiry never expires"
    (is (= #{"old"} (:hidden (first (judged {"old" #{"new"}} {"new" (entry "new" :expires "")}
                                            {:ids ["old"]})))))))

(deftest a-store-that-cannot-answer-is-reported
  (is (= {:hidden #{} :newest {} :cycles [] :unconfirmed? true}
         (s/judge {:ids ["old"] :newer-of #(select-keys {"old" #{"new"}} %) :now now
                   :fetch (constantly {:entries [] :incomplete? true})}))))

(deftest chains
  (let [graph {"a" #{"b"} "b" #{"c"}}]
    (is (= #{"a" "b"} (:hidden (first (judged graph {"b" (entry "b") "c" (entry "c")} {:ids ["a" "b" "c"]})))))
    (testing "only a direct newer entry hides"
      (is (= #{"b"} (:hidden (first (judged graph {"c" (entry "c")} {:ids ["a" "b" "c"]}))))
          "b is gone, so a stays"))))

(deftest a-long-chain-ends
  (let [n     500
        graph (into {} (map (fn [i] [(str i) #{(str (inc i))}])) (range n))
        [verdict reads] (judged graph (into {} (map (fn [i] [(str i) (entry (str i))])) (range (inc n)))
                                {:ids ["0"]})]
    (is (= #{"0"} (:hidden verdict)))
    (is (= (inc n) (count reads)))))

(deftest a-cycle-hides-nothing-and-is-reported
  (let [entries (into {} (map (juxt identity entry)) ["a" "b" "c" "d"])]
    (doseq [[why graph ids hidden cycles]
            [["two entries" {"a" #{"b"} "b" #{"a"}} ["a" "b"] #{} [["a" "b"]]]
             ["one entry" {"a" #{"a"}} ["a"] #{} [["a"]]]
             ["three, one of them a hit" {"a" #{"b"} "b" #{"c"} "c" #{"a"}} ["a"] #{} [["a" "b" "c"]]]
             ["replaced from outside the cycle" {"a" #{"b" "d"} "b" #{"a"}} ["a" "b"] #{"a"} [["a" "b"]]]
             ["below a cycle" {"d" #{"a"} "a" #{"b"} "b" #{"a"}} ["d"] #{"d"} []]
             ["two cycles" {"a" #{"b"} "b" #{"a"} "c" #{"d"} "d" #{"c"}} ["a" "d"] #{} [["a" "b"] ["c" "d"]]]]]
      (testing why
        (is (= {:hidden hidden :cycles cycles :unconfirmed? false}
               (dissoc (first (judged graph entries {:ids ids})) :newest)))))))

(deftest the-end-of-the-chain-is-named
  (let [entries (into {} (map (juxt identity entry)) ["a" "b" "c" "d"])
        newest  (fn [graph entries ids] (:newest (first (judged graph entries {:ids ids}))))]
    (doseq [[why graph entries expected]
            [["not the middle one" {"a" #{"b"} "b" #{"c"}} entries {"a" #{"c"}}]
             ["the last live one" {"a" #{"b"} "b" #{"c"}} (dissoc entries "c") {"a" #{"b"}}]
             ["past a deleted one, when another live entry hides" {"a" #{"b" "d"} "b" #{"c"}} (dissoc entries "b")
              {"a" #{"c" "d"}}]
             ["two ends" {"a" #{"b"} "b" #{"c" "d"}} entries {"a" #{"c" "d"}}]
             ["a cycle above" {"a" #{"b"} "b" #{"c"} "c" #{"b"}} entries {"a" #{"b" "c"}}]
             ["out of a cycle" {"a" #{"b" "d"} "b" #{"a"}} entries {"a" #{"d"}}]
             ["above another member of its cycle" {"a" #{"b" "d"} "b" #{"a" "c"}} (dissoc entries "b")
              {"a" #{"c" "d"}}]]]
      (testing why
        (is (= expected (newest graph entries ["a"])))))))

(deftest what-the-caller-does-not-see-is-named-once
  (let [newest {"o1" #{"n1"} "o2" #{"n1" "n2"} "o3" #{"n3"}}]
    (is (= [{:id "n1" :replaces "o1"} {:id "n2" :replaces "o2"}]
           (s/not-shown newest ["o1" "o2" "o3"] #{"n3"} 10)))
    (is (= [{:id "n1" :replaces "o1"}] (s/not-shown newest ["o1" "o2" "o3"] #{} 1)) "at most the limit")
    (is (= [{:id "n3" :replaces "o3"}] (s/not-shown newest ["o3"] #{} 10)) "only for what was left out")
    (is (= [] (s/not-shown newest [] #{} 10)))))

(deftest fill-stops-at-the-limit
  (let [hits (mapv #(hash-map :id %) ["a" "b" "c" "d" "e"])]
    (is (= {:kept [{:id "b"} {:id "d"}] :left-out ["a" "c"]} (s/fill hits #{"a" "c" "e"} 2))
        "e is below the limit and is not among them")
    (is (= {:kept hits :left-out []} (s/fill hits #{} 10)))
    (is (= {:kept [] :left-out []} (s/fill hits #{"a"} 0)))
    (is (= {:kept [] :left-out ["a" "b" "c" "d" "e"]} (s/fill hits #{"a" "b" "c" "d" "e"} 3)))))

(def ^:private gen-graph
  (let [node (gen/elements ["a" "b" "c" "d" "e"])]
    (gen/fmap (fn [edges] (reduce (fn [g [old new]] (update g old (fnil conj #{}) new)) {} edges))
              (gen/vector (gen/tuple node node) 0 10))))

(defn- reaches?
  "Independent of the subject: a walk of at most 6 steps over 5 nodes."
  [graph from to]
  (boolean (some #(contains? % to)
                 (take 6 (rest (iterate #(into #{} (mapcat graph) %) #{from}))))))

(defspec any-graph-agrees-with-the-rule 300
  (prop/for-all [graph gen-graph
                 live  (gen/set (gen/elements ["a" "b" "c" "d" "e"]))
                 ids   (gen/fmap vec (gen/set (gen/elements ["a" "b" "c" "d" "e"])))]
    (let [[{:keys [hidden newest cycles]} reads] (judged graph (into {} (map (juxt identity entry)) live) {:ids ids})
          newer? (fn [a b] (and (reaches? graph b a) (not (reaches? graph a b))))]
      (and (= hidden (set (for [old ids
                                :when (some #(and (live %) (not (reaches? graph % old))) (graph old))]
                            old)))
           (= hidden (set (keys newest)))
           (every? (fn [[old ends]]
                     (let [above (filter #(newer? % old) live)]
                       (and (seq ends)
                            (= ends (set (remove (fn [n] (some #(newer? % n) above)) above))))))
                   newest)
           (= (set (filter #(reaches? graph % %) ids))
              (set/intersection (set ids) (set (mapcat identity cycles))))
           (<= (count reads) 6)
           (or (empty? reads) (apply distinct? (mapcat identity reads)))))))
