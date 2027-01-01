(ns hive-mcp.channel.lineage-test
  "A ling's parentless telemetry rows are routed by the registry's parent, so
   they stop reaching every coordinator that shares the project tree
   (HIVEMIND-PIGGYBACK-LEAK, kanban 20261008232949-5b0f7835)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-mcp.channel.audience :as aud]
            [hive-mcp.channel.lineage :as lineage]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private registry
  "Literal agent -> parent table; the law reads this, not the subject."
  {"csr-scan" "coordinator:31311" "hm-leak" "coordinator:246159" "ghost" ""})

(def ^:private Row
  [:map
   [:agent-id [:maybe [:enum "csr-scan" "hm-leak" "ghost" "unknown" "coordinator:7"]]]
   [:parent-id {:optional true} [:enum "coordinator:9" "coordinator:31311" "coordinator:246159"]]
   [:project-id [:enum "hive-carto" "global"]]])

(def ^:private Input [:map [:msgs [:vector {:max 6} Row]]])

(defn attach-case
  "One-arg subject over the literal registry."
  [{:keys [msgs]}]
  (lineage/attach-parents registry msgs))

(defn- attach-law [{:keys [msgs]} out]
  (and (= (count msgs) (count out))
       (every? true?
               (map (fn [in o]
                      (= o (let [p (get registry (:agent-id in))]
                             (if (and (nil? (:parent-id in)) (:agent-id in) (seq p))
                               (assoc in :parent-id p)
                               in))))
                    msgs out))))

(hst/deftrifecta-from-schema attach-parents-contract
  hive-mcp.channel.lineage-test/attach-case
  {:in Input
   :out [:vector Row]
   :rel attach-law
   :num-tests 100
   :seed 0
   :n-cases 8})

(defprop-metamorphic attaching-twice-changes-nothing
  attach-case
  (fn [x] (update x :msgs #(lineage/attach-parents registry %)))
  =
  (gen/fmap (fn [rows] {:msgs (vec rows)})
            (gen/vector (gen/elements [{:agent-id "csr-scan" :project-id "hive-carto"}
                                       {:agent-id "hm-leak" :project-id "global"}
                                       {:agent-id "ghost" :project-id "global"}
                                       {:agent-id "csr-scan" :parent-id "coordinator:9" :project-id "hive-carto"}])
                        0 6))
  {:num-tests 60})

(deftest measured-telemetry-rows-reach-only-their-own-coordinator
  (testing "rows measured on the live coordinator 2026-10-09: a foreign ling's
            parentless project-scoped telemetry"
    (let [rows   [{:agent-id "csr-scan" :project-id "hive-carto" :event-type :progress}
                  {:agent-id "hm-leak" :project-id "hive-mcp" :event-type :progress}]
          routed (lineage/attach-parents registry rows)]
      (is (= ["hm-leak"] (map :agent-id (aud/filter-messages "coordinator:246159-hive" routed))))
      (is (= ["csr-scan"] (map :agent-id (aud/filter-messages "coordinator:31311-hive" routed))))
      (testing "without the registry parent, both reached both sessions"
        (is (= 2 (count (aud/filter-messages "coordinator:246159-hive" rows))))))))

(deftest an-absent-registry-attaches-nothing
  (is (= [{:agent-id "x"}] (lineage/attach-parents (constantly nil) [{:agent-id "x"}]))))

(deftest a-parent-named-once-is-remembered-after-the-ling-is-gone
  (testing "measured 2026-10-09: an aborted ling leaves the registry, but one of
            its rows named its parent, so its parentless rows still route"
    (let [rows  [{:agent-id "csr-scan" :parent-id "coordinator:31311" :project-id "hive-carto"}
                 {:agent-id "csr-scan" :project-id "hive-carto"}]
          known (lineage/learned-parents {} rows)]
      (is (= {"csr-scan" "coordinator:31311"} known))
      (is (= [] (aud/filter-messages "coordinator:246159-hive"
                                     (lineage/attach-parents known rows))))))
  (is (= {} (lineage/learned-parents {} [{:agent-id "x" :parent-id ""} {:agent-id nil :parent-id "p"}]))))

(def ^:private Agent [:enum "coord" "ling-a" "ling-b" "ling-c"])

(defn- journal-of
  "The journal after registering each [agent parent] of PAIRS at 1, 2, 3 ..."
  [pairs]
  (reduce (fn [j [at [id parent]]]
            (if (= id parent) j (lineage/journal-spawn j {:id id :parent parent :at at} 100)))
          []
          (map-indexed (fn [i pair] [(inc i) pair]) pairs)))

(defn descent-case
  "One-arg subject: the descent of :root after the registrations :pairs."
  [{:keys [root pairs]}]
  (lineage/descent root (journal-of pairs)))

(defn- descent-law
  "Replays the registrations forward. Every one that puts an agent below another
   parent, or below a new holder of its parent's name, makes a new holder of the
   agent's name, [agent at], below that parent's holder and all of that one's.
   What is below the root's last holder is the root's, and the :lineage is the
   names the root holds at the end."
  [{:keys [root pairs]} {:keys [spans lineage]}]
  (if (contains? #{nil "" "coordinator"} root)
    (= [{} #{}] [spans lineage])
    (let [end     (inc (count pairs))
          state   (reduce (fn [{:keys [holder up above] :as st} [at [id p]]]
                            (let [parent (get holder p [p 0])]
                              (if (or (= id p) (= parent (get up id)))
                                st
                                (-> st
                                    (assoc-in [:holder id] [id at])
                                    (assoc-in [:up id] parent)
                                    (assoc-in [:above [id at]] (conj (get above parent #{}) parent))))))
                          {:holder {} :up {} :above {}}
                          (map-indexed (fn [i pair] [(inc i) pair]) pairs))
          me      (get-in state [:holder root] [root 0])
          mine?   (fn [holder] (contains? (get-in state [:above holder]) me))
          held    (fn [id] (sort (map second (filter #(= id (first %)) (keys (:above state))))))
          at-time (fn [id t] (when-let [from (last (filter #(<= % t) (held id)))] (mine? [id from])))
          in?     (fn [id t] (boolean (some (fn [[from until]] (and (<= from t) (or (nil? until) (< t until))))
                                            (get spans id))))
          others  (disj (into #{} (mapcat identity) pairs) root)]
      (and (= [[(second me) nil]] (get spans root))
           (every? (fn [id] (every? #(= (boolean (at-time id %)) (in? id %)) (range 1 (inc end)))) others)
           (= lineage (into #{root} (filter #(at-time % end)) others))))))

(hst/deftrifecta-from-schema descent-contract
  hive-mcp.channel.lineage-test/descent-case
  {:in  [:map
         [:root [:enum "coord" "ling-a" "" "coordinator" nil]]
         [:pairs [:vector {:max 8} [:tuple Agent Agent]]]]
   :out [:map
         [:spans [:map-of :string [:vector lineage/Span]]]
         [:lineage [:set :string]]]
   :rel descent-law
   :num-tests 300
   :golden-path "test/golden/hive-mcp/channel/lineage-descent-contract.edn"})

(deftest a-reused-name-belongs-to-one-session-at-a-time
  (let [spawn (fn [id parent at] {:id id :parent parent :at at})]
    (testing "below a ling, and wrapped by the ling that has the name now"
      (let [spawns [(spawn "x" "c:1" 10) (spawn "x-child" "x" 20) (spawn "x" "c:2" 30) (spawn "x-new" "x" 40)]]
        (is (= {:spans {"c:1" [[0 nil]] "x" [[10 30]] "x-child" [[20 nil]]} :lineage #{"c:1" "x-child"}}
               (lineage/descent "c:1" spawns)))
        (is (= {:spans {"c:2" [[0 nil]] "x" [[30 nil]] "x-new" [[40 nil]]} :lineage #{"c:2" "x" "x-new"}}
               (lineage/descent "c:2" spawns))
            "the name is its present holder's, so a row without a time is never nobody's")
        (is (= {:spans {"x" [[30 nil]] "x-new" [[40 nil]]} :lineage #{"x" "x-new"}}
               (lineage/descent "x" spawns)))))
    (testing "registered again without a parent, the name is no longer the first session's"
      (let [spawns [(spawn "x" "c:1" 10) (spawn "x-child" "x" 20) (spawn "x" nil 30) (spawn "x-new" "x" 40)]]
        (is (= {:spans {"c:1" [[0 nil]] "x" [[10 30]] "x-child" [[20 nil]]} :lineage #{"c:1" "x-child"}}
               (lineage/descent "c:1" spawns)))
        (is (= {:spans {"x" [[30 nil]] "x-new" [[40 nil]]} :lineage #{"x" "x-new"}}
               (lineage/descent "x" spawns)))))
    (testing "a spawner the journal no longer holds is not replaced by the next one of its name"
      (is (= #{"c:2" "x"}
             (:lineage (lineage/descent "c:2" [(spawn "x-child" "x" 20) (spawn "x" "c:2" 30)])))))))

(deftest the-journal-is-bounded-and-holds-a-registration-once
  (let [spawn (fn [i] {:id (str "ling-" i) :parent "c:1" :at i})
        full  (reduce #(lineage/journal-spawn %1 (spawn %2) 3) [] (range 1 6))]
    (is (= ["ling-3" "ling-4" "ling-5"] (map :id full)) "the oldest go first")
    (is (= full (lineage/journal-spawn full (assoc (spawn 4) :at 99) 3))
        "registered again below the same parent")
    (is (= ["ling-4" "ling-5" "ling-4"]
           (map :id (lineage/journal-spawn full (assoc (spawn 4) :parent "c:2" :at 99) 3))))
    (testing "a registration without a parent ends what is known, and only that"
      (let [ended (lineage/journal-spawn full (assoc (spawn 4) :parent nil :at 99) 9)]
        (is (= {:id "ling-4" :parent nil :at 99} (peek ended)))
        (is (= ended (lineage/journal-spawn ended (assoc (spawn 4) :parent nil :at 100) 9)))
        (is (= full (lineage/journal-spawn full {:id "stranger" :parent nil :at 99} 9)))))
    (testing "the same parent name, but another ling has it now"
      (let [below-old [{:id "p" :parent "c:1" :at 1} {:id "x" :parent "p" :at 2} {:id "p" :parent "c:2" :at 3}]
            again     (lineage/journal-spawn below-old {:id "x" :parent "p" :at 4} 9)]
        (is (= {:id "x" :parent "p" :at 4} (peek again)))
        (is (= [{"x" [[2 4]]} {"x" [[4 nil]]}]
               (map #(select-keys (:spans (lineage/descent % again)) ["x"]) ["c:1" "c:2"])))))))

(deftest the-journal-wins-over-a-row-and-a-row-fills-what-it-lacks
  (is (= [{:id "old" :parent "c:1" :at 0} {:id "k" :parent "c:1" :at 7}]
         (lineage/with-rows [{:id "k" :parent "c:1" :at 7}]
           [{:slave/id "k"} {:slave/id "k" :slave/parent "c:9"} nil
            {:slave/id "old" :slave/parent {:slave/id "c:1"}} {:slave/id "root"}])))
  (is (= [] (lineage/with-rows [] nil))))

(deftest a-registration-that-names-no-agent-is-not-journaled
  (let [before (lineage/spawns [])]
    (doseq [[id parent] [["x" nil] ["x" ""] [nil "c:1"] ["x" "x"] [:x "c:1"]]]
      (is (nil? (lineage/remember-spawn! id parent)))
      (is (nil? (lineage/remember-running! id parent))))
    (is (= before (lineage/spawns [])))))

(deftest a-known-ling-registered-without-a-parent-ends-its-span
  (with-redefs [lineage/spawn-journal (atom [])]
    (lineage/remember-spawn! "ling" "c:1")
    (Thread/sleep 2)
    (lineage/remember-spawn! "ling" nil)
    (let [{:keys [spans lineage]} (lineage/descent "c:1" (lineage/spawns []))
          [[from until] & more] (get spans "ling")]
      (is (nil? more))
      (is (and until (< from until)) "open spans take what the next holder writes")
      (is (= #{"c:1"} lineage)))))

(deftest a-ling-found-running-changes-only-what-it-says
  (with-redefs [lineage/spawn-journal (atom [])]
    (let [links (fn [] (map (juxt :id :parent (comp pos? :at)) (lineage/spawns [])))]
      (lineage/remember-running! "found" "c:1")
      (is (= [["found" "c:1" false]] (links)) "first seen, its time is not known")
      (lineage/remember-spawn! "ling" "c:1")
      (lineage/remember-running! "ling" nil)
      (lineage/remember-running! "ling" "c:1")
      (is (= [["found" "c:1" false] ["ling" "c:1" true]] (links))
          "without a parent, or with the known one, it is no news")
      (lineage/remember-running! "ling" "c:2")
      (is (= ["ling" "c:2" true] (last (links))) "another parent holds from when it was seen"))))

(deftest another-coordinators-root-shout-is-its-own-business
  (is (not (aud/root-visible? "coordinator:246159-hive" {:agent-id "coordinator:31311" :project-id "hive"} false)))
  (is (aud/root-visible? "coordinator:246159-hive" {:agent-id "coordinator:246159" :project-id "hive"} false))
  (is (aud/root-visible? "coordinator-hive" {:agent-id "coordinator:31311" :project-id "hive"} false))
  (is (aud/addressed-to? "coordinator:246159-hive" {:agent-id "coordinator:31311" :broadcast? true})))
