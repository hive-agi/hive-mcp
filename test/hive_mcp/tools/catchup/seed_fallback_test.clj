(ns hive-mcp.tools.catchup.seed-fallback-test
  "workflow catchup falls back to the shipped seed pack when memory is down or
   empty, and says so (card 20261216152930-70f47d8e).

   Three stores, through the real handler and the real port seam:
     empty   - a stub store with no entries
     down    - an observing stub whose reads and health check throw
     seeded  - a stub store `memory seed` filled from the shipped pack
   plus a server with no store at all. No with-redefs: stores are installed in
   the registry the handler reads, and restored by the fixture."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.memory.seed :as seed]
            [hive-mcp.memory.seed.pack :as pack]
            [hive-mcp.test.stub.memory-store :as mem-stub]
            [hive-mcp.tools.catchup :as catchup]
            [hive-mcp.tools.catchup.budget :as budget]
            [hive-mcp.tools.catchup.outcome :as outcome]
            [hive-mcp.tools.catchup.seed-fallback :as sfb]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each mem-stub/with-stub-store)

(defn- tmp-project! [pid]
  (let [dir (doto (io/file (System/getProperty "java.io.tmpdir")
                           (str "seed-fallback-" pid "-" (random-uuid)))
              (.mkdirs))]
    (spit (io/file dir ".hive-project.edn") (pr-str {:project-id pid}))
    (.getAbsolutePath dir)))

(defn- rm-tree! [dir]
  (run! io/delete-file (reverse (file-seq (io/file dir)))))

(defn- blocks [resp]
  (mapv #(json/read-str (:text %) :key-fn keyword) resp))

(defn- named [bs n] (some #(when (= n (:_block %)) %) bs))

(defn- catchup-in-fresh-project [prefix]
  (let [pid (str prefix "-" (random-uuid))
        dir (tmp-project! pid)]
    (try
      (catchup/handle-native-catchup {:directory dir :_caller_id "coordinator"})
      (finally (rm-tree! dir)))))

;;; ------------------------------------------------------------- store empty

(deftest empty-store-answers-from-the-shipped-skills-and-says-so
  ;; Found by name: when the answer is over its byte budget, the budget's
  ;; inline-budget note sits between the header and the (pinned) section.
  (let [bs      (blocks (catchup-in-fresh-project "sfb-empty"))
        header  (first bs)
        section (named bs "seed-pack")]
    (testing "the header says it fell back, why, and the command that fixes it"
      (is (= "header" (:_block header)))
      (is (= "store-empty" (get-in header [:fallback :reason])))
      (is (= "seed-pack" (get-in header [:fallback :block])))
      (is (re-find #"no axioms, principles or conventions" (get-in header [:fallback :why])))
      (is (= sfb/fix-seed (get-in header [:fallback :fix]))))
    (testing "the seed-pack section follows the header, hive-getting-started first"
      (is (= "seed-pack" (:_block section)))
      (is (true? (:fallback section)))
      (is (= "skill-pack" (:source section)))
      (is (= "hive-getting-started" (get-in section [:read-first :name])))
      (is (= "hive-getting-started" (:name (first (:skills section)))))
      (is (str/includes? (get-in section [:read-first :body]) "workflow catchup"))
      (is (= (count (:pack/skills (pack/load-pack))) (count (:skills section))))
      (is (re-find #"answers from the seed pack shipped with hive-mcp" (:note section)))
      (is (str/includes? (:note section) sfb/fix-seed)))))

;;; -------------------------------------------------------------- store down

(deftest down-store-answers-from-the-shipped-skills-and-names-the-failure
  (let [msg   "qdrant unreachable: connection refused (sfb test)"
        store (mem-stub/->observing (mem-stub/->stub)
                                    {:query-entries msg :search-similar msg
                                     :get-entry msg :get-entries msg
                                     :health-check msg})]
    (mem-stub/install! store)
    (let [bs      (blocks (catchup-in-fresh-project "sfb-down"))
          header  (first bs)
          section (named bs "seed-pack")]
      (testing "the header names the store failure and how to fix it"
        (is (= "store-down" (get-in header [:fallback :reason])))
        (is (str/includes? (get-in header [:fallback :why]) msg))
        (is (= sfb/fix-start-store (get-in header [:fallback :fix]))))
      (testing "the shipped skills answer, read from the files, not the dead store"
        (is (= "seed-pack" (:_block section)))
        (is (= "skill-pack" (:source section)))
        (is (= "hive-getting-started" (get-in section [:read-first :name])))
        (is (empty? (mem-stub/calls-of store :get-entry))
            "a down store is not asked for the seeded skill entries")))))

;;; ------------------------------------------------------------ store seeded

(deftest seeded-store-answer-is-unchanged
  (let [inner (mem-stub/->stub)
        _     (seed/seed! inner (pack/load-pack) nil {})
        store (mem-stub/->observing inner)]
    (mem-stub/install! store)
    (let [resp   (catchup-in-fresh-project "sfb-seeded")
          bs     (blocks resp)
          header (first bs)]
      (testing "the seeded knowledge reaches catchup"
        (is (pos? (+ (get-in header [:counts :priority-conventions] 0)
                     (get-in header [:counts :conventions] 0)))))
      (testing "no fallback is said and no seed-pack block is added"
        (is (not (contains? header :fallback)))
        (is (nil? (named bs "seed-pack"))))
      (testing "the fallback probe never runs against a store with knowledge"
        (is (empty? (mem-stub/calls-of store :health-check)))))))

;;; ---------------------------------------------------------- no store at all

(deftest no-store-keeps-the-error-and-adds-the-shipped-skills
  (mem-stub/with-no-store
    (fn []
      (let [resp (catchup/handle-native-catchup {:directory "/tmp/sfb-none"})
            body (json/read-str (:text resp) :key-fn keyword)]
        (testing "the not-configured error is unchanged"
          (is (true? (:isError resp)))
          (is (false? (:success body)))
          (is (= "Memory store not configured" (:error body))))
        (testing "it carries the shipped skills and the fix"
          (is (= "store-not-configured" (get-in body [:fallback :reason])))
          (is (= sfb/fix-configure-store (get-in body [:fallback :fix])))
          (is (= "hive-getting-started" (get-in body [:fallback :read-first :name]))))))))

;;; ------------------------------------------------------------------ pure

(deftest decide-is-nil-when-memory-has-knowledge
  (let [probed (atom 0)
        probe  #(do (swap! probed inc) {:reachable? true})]
    (is (nil? (sfb/decide (outcome/ok {}) {:axioms [{:id "a"}]} probe)))
    (is (nil? (sfb/decide (outcome/ok {}) {:conventions [{:id "c"}]} probe)))
    (is (zero? @probed))))

(deftest decide-names-a-failed-bundle-query
  (let [d (sfb/decide (outcome/failure :timeout "bundle" "query timed out after 300000ms")
                      {} (fn [] (throw (ex-info "not called" {}))))]
    (is (= :store-down (:reason d)))
    (is (re-find #"bundle timeout \(query timed out" (:why d)))
    (is (= sfb/fix-start-store (:fix d)))))

(deftest decide-separates-empty-from-unreachable
  (is (= :store-empty (:reason (sfb/decide (outcome/ok {}) {} (constantly {:reachable? true})))))
  (is (= {:reason :store-down :why "x" :fix sfb/fix-start-store}
         (sfb/decide (outcome/ok {}) {} (constantly {:reachable? false :why "x"})))))

(deftest store-with-only-sessions-says-it-in-the-header-and-keeps-block-order
  (let [d    (sfb/decide (outcome/ok {}) {:sessions [{:id "s"}]} (constantly {:reachable? true}))
        resp [{:type "text" :text "{\"_block\":\"header\"}"}
              {:type "text" :text "{\"_block\":\"context\"}"}]
        out  (blocks (sfb/with-fallback resp d {:source :skill-pack
                                                :skills [{:skill/name "tools-tour" :skill/path "p2"}
                                                         {:skill/name "hive-getting-started" :skill/path "p1"
                                                          :skill/body "b"}]}))]
    (is (true? (:compact? d)))
    (is (= ["header" "context"] (mapv :_block out)))
    (is (= "store-empty" (get-in (first out) [:fallback :reason])))
    (is (= ["hive-getting-started" "tools-tour"] (get-in (first out) [:fallback :skills])))))

(deftest with-fallback-leaves-an-answer-alone-without-a-decision
  (let [resp [{:type "text" :text "{\"_block\":\"header\"}"}]]
    (is (identical? resp (sfb/with-fallback resp nil nil)))))

(deftest fallback-section-without-the-pack-still-says-why-and-the-fix
  (let [s (sfb/fallback-section {:reason :store-empty :why "w" :fix sfb/fix-seed} nil)]
    (is (= "store-empty" (:reason s)))
    (is (str/includes? (:note s) "seed pack was not on the classpath"))
    (is (not (contains? s :skills)))))

(deftest the-fallback-block-is-never-shed
  (is (contains? budget/pinned-blocks sfb/block-name)))
