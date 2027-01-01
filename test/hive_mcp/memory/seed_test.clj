(ns hive-mcp.memory.seed-test
  "HIVE-SEED-PACK (card 20261215220232-3de45cbd) and its review leftovers
   (SEED-ONBOARD-DOCTOR, card 20261216152930-74303da1).

   Seed on an empty store creates the hub and entries and is idempotent on a
   second run; guidance built with the memory port down still carries the
   tool guidance; an operator-edited entry survives a re-seed; a newer pack
   keeps the tags an operator added; a store outage is named as one; the
   shipped pack names no install's memory ids, and an install maps its own
   through the seed-maps.edn overlay; seed-state answers seeded, not seeded,
   diverged and store down.

   The store is the atom stub (the no-Milvus path: only the IMemoryStore port
   is used), the outage is the observing stub with an injected fault, and the
   KG is an in-memory edge port. No with-redefs."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.memory.seed :as seed]
            [hive-mcp.memory.seed.pack :as pack]
            [hive-mcp.knowledge-graph.store.fixtures :as kg-fixtures]
            [hive-mcp.test.stub.memory-store :as mem-stub]
            [hive-mcp.tools.consolidated.memory :as c-mem]
            [hive-mcp.tools.memory.seed :as seed-verb]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.stub :as stub]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private skill-names
  #{"hive-getting-started" "tools-tour" "carto-editing" "repl-and-ports" "git-and-shipping"
    "kanban-and-memory" "memory-sharing" "swarm-and-lings" "guards"})

(defn- shipped
  "The pack exactly as shipped: no seed-maps.edn overlay, whatever this
   machine's config directory holds."
  []
  (pack/load-pack pack/index-resource nil))

(defn- mem-kg
  "An in-memory KG edge port and the atom of edges it holds."
  []
  (let [edges (atom [])]
    [{:find-edge (fn [f t r] (some #(when (= [f t r] ((juxt :from :to :relation) %)) %) @edges))
      :add-edge! (fn [e] (swap! edges conj e) (str "edge-" (count @edges)))}
     edges]))

(defn- seed-ids [p]
  (into [(get-in p [:pack/hub :id])] (map (comp :id :skill/memory)) (:pack/skills p)))

(defn- temp-file [content]
  (let [f (java.io.File/createTempFile "seed-maps" ".edn")]
    (.deleteOnExit f)
    (spit f content)
    (.getPath f)))

;;; ------------------------------------------------------------ the pack

(deftest the-shipped-pack-is-well-formed
  (let [p (shipped)]
    (is (m/validate pack/Pack p) (pr-str (m/explain pack/Pack p)))
    (is (= skill-names (set (map :skill/name (:pack/skills p)))) "getting started plus the eight core areas")
    (doseq [{:skill/keys [name primer body memory]} (:pack/skills p)]
      (testing name
        (is (and primer (<= (count primer) pack/max-primer-chars)) "a primer line within the budget")
        (is (str/starts-with? (:id memory) "seed-hive-"))
        (is (< 500 (count body)))))
    (is (apply distinct? (seed-ids p)) "every seeded id is distinct")))

(deftest the-shipped-pack-names-no-install-memory-ids
  (let [p (shipped)]
    (is (= [] (get-in p [:pack/hub :maps-to])))
    (is (every? #(= [] (get-in % [:skill/memory :maps-to])) (:pack/skills p)))
    (testing "the index file itself carries no memory or card id"
      (is (not (re-find #"\d{8}-[0-9a-f]{8}" (slurp (io/resource pack/index-resource))))))
    (testing "so a seed on a new install reports no dangling ids"
      (let [store (stub/create-store)
            r     (seed/seed! store p nil {})]
        (is (= [] (:missing-targets r)))
        (is (not (str/includes? (:content (ports/get-entry store "seed-hive-memory-map")) "Operator hubs"))
            "the hub lists no operator hub")))))

(deftest an-install-maps-seeded-entries-to-its-own-hubs-through-the-overlay
  (let [path (temp-file (pr-str {"seed-hive-memory-map" ["my-hub"]
                                 "seed-hive-guards"     ["my-guards" "my-hub"]}))
        p    (pack/load-pack pack/index-resource path)]
    (is (= ["my-hub"] (get-in p [:pack/hub :maps-to])))
    (is (= ["my-guards" "my-hub"]
           (get-in (pack/skill-by-name p "guards") [:skill/memory :maps-to])))
    (is (= [] (get-in (pack/skill-by-name p "tools-tour") [:skill/memory :maps-to]))
        "an entry the overlay does not name maps nowhere")
    (testing "keyword keys read too"
      (is (= {"seed-hive-guards" ["a"]} (pack/read-maps (temp-file "{:seed-hive-guards [\"a\"]}")))))
    (testing "a missing overlay is no overlay"
      (is (nil? (pack/read-maps "/nonexistent/seed-maps.edn")))
      (is (= (shipped) (pack/load-pack pack/index-resource "/nonexistent/seed-maps.edn"))))
    (testing "a malformed overlay is refused naming its path"
      (let [bad (temp-file "[1 2 3]")]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo (re-pattern (java.util.regex.Pattern/quote bad))
              (pack/read-maps bad)))))
    (testing "the overlay lives beside config.edn"
      (is (= "/etc/hive/seed-maps.edn" (pack/maps-path "/etc/hive/config.edn"))))))

(deftest the-tools-tour-teaches-the-conversion-both-ways
  (let [body (:skill/body (pack/skill-by-name (shipped) "tools-tour"))]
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
        p          (shipped)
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
      (is (= [] (:missing-targets first-run)) "the shipped pack maps to nothing, so nothing dangles"))
    (testing "second run writes nothing"
      (is (empty? (:created second-run)))
      (is (empty? (:updated second-run)))
      (is (= (seed-ids p) (:unchanged second-run)))
      (is (= n-edges (count @edges)))
      (is (= {:kg :ok :created 0 :existing n-edges} (:edges second-run))))))

(deftest maps-to-targets-present-in-the-store-are-linked
  (let [store      (stub/create-store)
        [kg edges] (mem-kg)
        p          (pack/with-maps (shipped) {"seed-hive-memory-map" ["op-hub" "op-gone"]})]
    (ports/add-entry! store {:id "op-hub" :type "knowledge" :content "operator hub" :tags ["memory-map"]})
    (let [r (seed/seed! store p kg {})]
      (is (= ["op-gone"] (:missing-targets r)) "a mapped id this store lacks is reported")
      (is (some #(= ["seed-hive-memory-map" "op-hub" :relates "maps-to"]
                    ((juxt :from :to :relation :predicate) %))
                @edges)))))

(deftest a-dry-run-writes-nothing
  (let [store      (stub/create-store)
        [kg edges] (mem-kg)
        r          (seed/seed! store (shipped) kg {:dry-run? true})]
    (is (:dry-run? r))
    (is (= 10 (count (:created r))) "it reports what it would create: the hub and nine skills")
    (is (nil? (ports/get-entry store "seed-hive-tools-tour")))
    (is (empty? @edges))))

(deftest the-seed-lands-with-the-kg-down
  (let [store (stub/create-store)
        r     (seed/seed! store (shipped) nil {})]
    (is (= {:kg :unavailable} (:edges r)))
    (is (some? (ports/get-entry store "seed-hive-guards")))))

;;; --------------------------------------- card test 3: operator edits survive

(deftest an-operator-edited-entry-survives-a-re-seed
  (let [store  (stub/create-store)
        [kg _] (mem-kg)
        p      (shipped)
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

(defn- newer-guards
  "PACK at version V with the guards skill's body extended."
  [pack v]
  (-> pack
      (assoc :pack/version v)
      (update :pack/skills (fn [ss] (mapv #(if (= "guards" (:skill/name %))
                                             (assoc % :skill/body (str (:skill/body %) "\n\nNew rule."))
                                             %)
                                          ss)))))

(deftest a-newer-pack-updates-entries-the-operator-left-alone
  (let [store  (stub/create-store)
        [kg _] (mem-kg)
        p      (shipped)]
    (seed/seed! store p kg {})
    (let [r (seed/seed! store (newer-guards p "99") kg {})]
      (is (some #{"seed-hive-guards"} (:updated r)))
      (is (str/ends-with? (:content (ports/get-entry store "seed-hive-guards")) "New rule."))
      (is (some #{"seed-version:99"} (:tags (ports/get-entry store "seed-hive-guards")))))))

(deftest a-newer-pack-keeps-the-tags-an-operator-added
  (let [store (stub/create-store)
        p     (shipped)]
    (seed/seed! store p nil {})
    (let [tags (:tags (ports/get-entry store "seed-hive-guards"))]
      (ports/update-entry! store "seed-hive-guards" {:tags (conj tags "team:platform" "reviewed")}))
    (seed/seed! store (newer-guards p "99") nil {})
    (let [tags (:tags (ports/get-entry store "seed-hive-guards"))]
      (is (some #{"team:platform"} tags) "the operator's tag survives the update")
      (is (some #{"reviewed"} tags))
      (is (some #{"seed-version:99"} tags) "the new version stamp lands")
      (is (not-any? #{(str "seed-version:" (:pack/version p))} tags) "the old version stamp is replaced")
      (is (= 1 (count (filter #(str/starts-with? % "seed-hash:") tags))) "one hash stamp, the new one")
      (testing "and the entry reads as untouched by the operator, so a third run is a no-op"
        (is (= ["seed-hive-guards"] (filter #{"seed-hive-guards"}
                                            (:unchanged (seed/seed! store (newer-guards p "99") nil {})))))))))

(deftest merged-tags-replaces-only-the-seed-stamps
  (is (= ["seed-pack" "seed-version:3" "seed-hash:new" "mine"]
         (seed/merged-tags ["seed-pack" "seed-version:3" "seed-hash:new"]
                           ["seed-pack" "seed-version:2" "seed-hash:old" "mine"]))))

;;; ---------------------------------------------- review leftover: outage

(deftest a-store-outage-during-seed-names-the-store
  (let [down (mem-stub/->observing (mem-stub/->stub) {:get-entry "milvus: connection refused"})]
    (testing "seed! raises a store failure carrying the store's message"
      (let [e (try (seed/seed! down (shipped) nil {}) nil
                   (catch clojure.lang.ExceptionInfo e e))]
        (is (some? e))
        (is (:seed/store-failure (ex-data e)))
        (is (= :get-entry (:op (ex-data e))))
        (is (str/includes? (ex-message e) "connection refused"))))
    (testing "the verb's answer names the store failure, not a generic one"
      (let [e    (seed/store-failure :add-entry! "seed-hive-guards" (ex-info "milvus: write timed out" {}))
            text (seed-verb/store-failure-text e)]
        (is (str/includes? text "the memory store failed"))
        (is (str/includes? text "add-entry! on seed-hive-guards"))
        (is (str/includes? text "milvus: write timed out"))
        (is (str/includes? text "rerun `memory seed`"))
        (is (not= "memory seed failed" text))))
    (testing "a failing write is named the same way"
      (let [ro (mem-stub/->observing (mem-stub/->stub) {:add-entry! "qdrant: 503"})
            e  (try (seed/seed! ro (shipped) nil {}) nil
                    (catch clojure.lang.ExceptionInfo e e))]
        (is (= :add-entry! (:op (ex-data e))))
        (is (= "qdrant: 503" (:cause (ex-data e))))))))

(deftest the-verb-answers-a-store-outage-by-name
  (mem-stub/with-stub-store
    (fn []
      (mem-stub/install! (mem-stub/->observing (mem-stub/->stub) {:get-entry "milvus: connection refused"}))
      (let [r (c-mem/handle-memory {:command "seed"})]
        (is (:isError r))
        (is (str/includes? (:text r) "the memory store failed"))
        (is (str/includes? (:text r) "milvus: connection refused"))))))

;;; ------------------------------------------ card test 2: memory port down

(deftest guidance-with-the-memory-port-down-still-carries-the-tool-guidance
  (let [p (shipped)]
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

;;; --------------------------------------------------------- seed state

(deftest seed-state-reads-where-the-store-stands
  (let [p (shipped)]
    (testing "an empty store is not seeded"
      (let [s (seed/seed-state (stub/create-store) p)]
        (is (= :not-seeded (:state s)))
        (is (= "memory seed" (:fix s)))
        (is (= 10 (count (:missing s))))))
    (testing "a seeded store is seeded, and reading it writes nothing"
      (let [store (stub/create-store)]
        (seed/seed! store p nil {})
        (let [obs (mem-stub/->observing store)
              s   (seed/seed-state obs p)]
          (is (= :seeded (:state s)))
          (is (nil? (:fix s)))
          (is (= [(:pack/version p)] (:stored-versions s)))
          (is (every? #{:get-entry} (map first (mem-stub/calls obs))) "only reads"))))
    (testing "an operator edit still counts as seeded, and is listed"
      (let [store (stub/create-store)]
        (seed/seed! store p nil {})
        (ports/update-entry! store "seed-hive-guards" {:content "mine"})
        (let [s (seed/seed-state store p)]
          (is (= :seeded (:state s)))
          (is (= ["seed-hive-guards"] (:edited s))))))
    (testing "a newer pack, or a missing entry, is diverged"
      (let [store (stub/create-store)]
        (seed/seed! store p nil {})
        (let [s (seed/seed-state store (newer-guards p "99"))]
          (is (= :diverged (:state s)))
          (is (= ["seed-hive-memory-map" "seed-hive-guards"] (:outdated s))
              "the changed skill, and the hub, which names the pack version")
          (is (= [(:pack/version p)] (:stored-versions s)) "names the version memory holds")
          (is (= "memory seed" (:fix s))))
        (ports/delete-entry! store "seed-hive-tools-tour")
        (is (= ["seed-hive-tools-tour"] (:missing (seed/seed-state store p))))))
    (testing "a store that throws is down, never a throw"
      (let [s (seed/seed-state (mem-stub/->observing (mem-stub/->stub) {:get-entry "milvus down"}) p)]
        (is (= :store-down (:state s)))
        (is (str/includes? (:error s) "milvus down"))
        (is (str/includes? (:fix s) "memory seed"))))))

;;; ------------------------------------------------------ the MCP verb

(deftest memory-seed-verb-runs-on-the-port-stub
  (kg-fixtures/datascript-fixture
   (fn []
     (mem-stub/with-stub-store
       (fn []
         (let [h      c-mem/handle-memory
               dry    (h {:command "seed" :dry_run true})
               first  (h {:command "seed"})
               second (h {:command "seed"})]
           (is (not (:isError dry)))
           (is (str/includes? (:text dry) "\"dry-run?\":true"))
           (is (str/includes? (:text first) "seed-hive-memory-map"))
           (is (str/includes? (:text second) "\"created\":[]"))))))))

(deftest memory-seed-verb-without-a-store-names-the-fallback
  (mem-stub/with-no-store
    (fn []
      (let [r (c-mem/handle-memory {:command "seed"})]
        (is (:isError r))
        (is (str/includes? (:text r) "resources/hive-mcp/skills"))))))
