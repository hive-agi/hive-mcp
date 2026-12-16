(ns hive-mcp.memory.seed-test
  "HIVE-SEED-PACK (card 20261215220232-3de45cbd). The card's three tests:
   seed on an empty store creates the hub and entries and is idempotent on a
   second run; guidance built with the memory port down still carries the
   tool guidance; an operator-edited entry survives a re-seed. Plus the
   shape of the shipped pack itself.

   The store is hive-spi's atom stub (the no-Milvus path: only the
   IMemoryStore port is used) and the KG is an in-memory edge port."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.memory.seed :as seed]
            [hive-mcp.memory.seed.pack :as pack]
            [hive-mcp.test.stub.memory-store :as mem-stub]
            [hive-mcp.tools.consolidated.memory :as c-mem]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.stub :as stub]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private skill-names
  #{"hive-getting-started" "tools-tour" "carto-editing" "repl-and-ports" "git-and-shipping"
    "kanban-and-memory" "swarm-and-lings" "guards"})

(defn- mem-kg
  "An in-memory KG edge port and the atom of edges it holds."
  []
  (let [edges (atom [])]
    [{:find-edge (fn [f t r] (some #(when (= [f t r] ((juxt :from :to :relation) %)) %) @edges))
      :add-edge! (fn [e] (swap! edges conj e) (str "edge-" (count @edges)))}
     edges]))

(defn- seed-ids [p]
  (into [(get-in p [:pack/hub :id])] (map (comp :id :skill/memory)) (:pack/skills p)))

;;; ------------------------------------------------------------ the pack

(deftest the-shipped-pack-is-well-formed
  (let [p (pack/load-pack)]
    (is (m/validate pack/Pack p) (pr-str (m/explain pack/Pack p)))
    (is (= skill-names (set (map :skill/name (:pack/skills p)))) "getting started plus the seven core areas")
    (doseq [{:skill/keys [name primer body memory]} (:pack/skills p)]
      (testing name
        (is (and primer (<= (count primer) pack/max-primer-chars)) "a primer line within the budget")
        (is (str/starts-with? (:id memory) "seed-hive-"))
        (is (seq (:maps-to memory)) "names the memory entries it maps to")
        (is (< 500 (count body)))))
    (is (apply distinct? (seed-ids p)) "every seeded id is distinct")))

(deftest the-tools-tour-teaches-the-conversion-both-ways
  (let [body (:skill/body (pack/skill-by-name (pack/load-pack) "tools-tour"))]
    (is (str/includes? body "Add your own knowledge"))
    (is (str/includes? body "Turn a team's memory back into a skill"))))

(deftest a-malformed-skill-is-refused
  (let [entry {:skill/name "x" :skill/path "p/x/SKILL.md"
               :skill/memory {:id "seed-hive-x" :type "convention" :tags [] :maps-to []}}]
    (is (some? (pack/parse-skill entry "---\nname: x\ndescription: d\nmetadata:\n  hive-primer: \"go\"\n---\nbody"))
        "a spec-only front matter with a metadata primer parses")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"primer is .* chars"
          (pack/parse-skill entry
                            (str "---\nname: x\ndescription: d\nmetadata:\n  hive-primer: \""
                                 (apply str (repeat 200 "a")) "\"\n---\nbody"))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"name"
          (pack/parse-skill entry "---\nname: y\ndescription: d\n---\nbody")))
    (testing "the old non-standard keys are refused: the front matter is spec-only"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unexpected fields in frontmatter: memory, primer"
            (pack/parse-skill entry "---\nname: x\ndescription: d\nprimer: go\nmemory:\n  id: seed-hive-x\n---\nbody"))))
    (testing "the memory id comes from the pack index"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no :skill/memory :id"
            (pack/parse-skill (dissoc entry :skill/memory) "---\nname: x\ndescription: d\n---\nbody"))))))

;;; ------------------------------------------------- card test 1: idempotent

(deftest seed-on-an-empty-store-creates-hub-and-entries-and-is-idempotent
  (let [store      (stub/create-store)
        [kg edges] (mem-kg)
        p          (pack/load-pack)
        hub-id     (get-in p [:pack/hub :id])
        first-run  (seed/seed! store p kg {})
        n-edges    (count @edges)
        second-run (seed/seed! store p kg {})]
    (testing "first run on an empty store"
      (is (= (seed-ids p) (:created first-run)))
      (is (empty? (:diverged first-run)))
      (let [hub (ports/get-entry store hub-id)]
        (is (some #{"memory-map"} (:tags hub)) "the hub is a memory-map entry")
        (doseq [s (:pack/skills p)]
          (is (str/includes? (:content hub) (get-in s [:skill/memory :id])) "the hub lists each skill entry")))
      (doseq [{:skill/keys [body memory]} (:pack/skills p)]
        (is (= body (:content (ports/get-entry store (:id memory))))))
      (is (= (count (:pack/skills p)) n-edges) "each skill refines the hub")
      (is (every? #(= [:refines hub-id] ((juxt :relation :to) %)) @edges))
      (is (seq (:missing-targets first-run)) "operator entries absent from a new store are reported"))
    (testing "second run writes nothing"
      (is (empty? (:created second-run)))
      (is (empty? (:updated second-run)))
      (is (= (seed-ids p) (:unchanged second-run)))
      (is (= n-edges (count @edges)))
      (is (= {:kg :ok :created 0 :existing n-edges} (:edges second-run))))))

(deftest maps-to-targets-present-in-the-store-are-linked
  (let [store      (stub/create-store)
        [kg edges] (mem-kg)
        p          (pack/load-pack)
        target     (first (get-in p [:pack/hub :maps-to]))]
    (ports/add-entry! store {:id target :type "knowledge" :content "operator hub" :tags ["memory-map"]})
    (let [r (seed/seed! store p kg {})]
      (is (not-any? #{target} (:missing-targets r)))
      (is (some #(= [(get-in p [:pack/hub :id]) target :relates "maps-to"]
                    ((juxt :from :to :relation :predicate) %))
                @edges)))))

(deftest a-dry-run-writes-nothing
  (let [store      (stub/create-store)
        [kg edges] (mem-kg)
        r          (seed/seed! store (pack/load-pack) kg {:dry-run? true})]
    (is (:dry-run? r))
    (is (= 9 (count (:created r))) "it reports what it would create: the hub and eight skills")
    (is (nil? (ports/get-entry store "seed-hive-tools-tour")))
    (is (empty? @edges))))

(deftest the-seed-lands-with-the-kg-down
  (let [store (stub/create-store)
        r     (seed/seed! store (pack/load-pack) nil {})]
    (is (= {:kg :unavailable} (:edges r)))
    (is (some? (ports/get-entry store "seed-hive-guards")))))

;;; --------------------------------------- card test 3: operator edits survive

(deftest an-operator-edited-entry-survives-a-re-seed
  (let [store  (stub/create-store)
        [kg _] (mem-kg)
        p      (pack/load-pack)
        mine   "# Our guards\nWe run hive-guard in deny mode everywhere."]
    (seed/seed! store p kg {})
    (ports/update-entry! store "seed-hive-guards" {:content mine})
    (let [r (seed/seed! store p kg {})]
      (is (= mine (:content (ports/get-entry store "seed-hive-guards"))) "the operator's text is kept")
      (is (= ["seed-hive-guards"] (map :id (:diverged r))) "and reported as diverged")
      (is (not-any? #{"seed-hive-guards"} (concat (:updated r) (:unchanged r)))))
    (testing "an entry the seed never wrote, under a seed id, is kept too"
      (let [s2 (stub/create-store)]
        (ports/add-entry! s2 {:id "seed-hive-tools-tour" :type "note" :content "already mine" :tags []})
        (let [r (seed/seed! s2 p kg {})]
          (is (= "already mine" (:content (ports/get-entry s2 "seed-hive-tools-tour"))))
          (is (some #{"seed-hive-tools-tour"} (map :id (:diverged r)))))))))

(deftest a-newer-pack-updates-entries-the-operator-left-alone
  (let [store  (stub/create-store)
        [kg _] (mem-kg)
        p      (pack/load-pack)
        p2     (-> p
                   (assoc :pack/version "2")
                   (update :pack/skills (fn [ss] (mapv #(if (= "guards" (:skill/name %))
                                                          (assoc % :skill/body (str (:skill/body %) "\n\nNew rule."))
                                                          %)
                                                       ss))))]
    (seed/seed! store p kg {})
    (let [r (seed/seed! store p2 kg {})]
      (is (some #{"seed-hive-guards"} (:updated r)))
      (is (str/ends-with? (:content (ports/get-entry store "seed-hive-guards")) "New rule."))
      (is (some #{"seed-version:2"} (:tags (ports/get-entry store "seed-hive-guards")))))))

;;; ------------------------------------------ card test 2: memory port down

(deftest guidance-with-the-memory-port-down-still-carries-the-tool-guidance
  (let [p (pack/load-pack)]
    (testing "the store throws (Milvus unreachable)"
      (let [g (pack/guidance p (fn [_] (throw (ex-info "milvus/read-incomplete" {}))))]
        (is (= :skill-pack (:source g)))
        (is (= skill-names (set (map :skill/name (:skills g)))))
        (let [text (pack/primer-text (:skills g) {:max-chars 2400})]
          (is (str/includes? text "clojure_eval"))
          (is (str/includes? text "7910"))
          (is (str/includes? text "carto")))))
    (testing "no store at all, and an empty store"
      (is (= :skill-pack (:source (pack/guidance p nil))))
      (is (= :skill-pack (:source (pack/guidance p (constantly nil))))))
    (testing "a live seeded store answers from memory, operator edits included"
      (let [store (stub/create-store)]
        (seed/seed! store p nil {})
        (ports/update-entry! store "seed-hive-guards" {:content "operator guards text"})
        (let [g (pack/guidance p #(ports/get-entry store %))]
          (is (= :memory (:source g)))
          (is (= "operator guards text" (:skill/body (pack/skill-by-name {:pack/skills (:skills g)} "guards")))))))))

;;; ------------------------------------------------------ the MCP verb

(deftest memory-seed-verb-runs-on-the-port-stub
  (mem-stub/with-stub-store
    (fn []
      (with-redefs [seed/default-kg (constantly nil)]
        (let [h      c-mem/handle-memory
              dry    (h {:command "seed" :dry_run true})
              first  (h {:command "seed"})
              second (h {:command "seed"})]
          (is (not (:isError dry)))
          (is (str/includes? (:text dry) "\"dry-run?\":true"))
          (is (str/includes? (:text first) "seed-hive-memory-map"))
          (is (str/includes? (:text second) "\"created\":[]")))))))

(deftest memory-seed-verb-without-a-store-names-the-fallback
  (mem-stub/with-no-store
    (fn []
      (let [r (c-mem/handle-memory {:command "seed"})]
        (is (:isError r))
        (is (str/includes? (:text r) "resources/hive-mcp/skills"))))))
