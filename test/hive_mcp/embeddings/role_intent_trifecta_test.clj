(ns hive-mcp.embeddings.role-intent-trifecta-test
  "Golden + property + mutation pinning for the intent-keyed Qwen3 query
   instruction (kanban 20260712154243-4be707a9, MEM-P1-QWEN-INSTRUCT).

   The instruction belongs to the SEARCH CALL (retrieval intent), applies to
   the query side only, and has the exact Qwen3 shape
   \"Instruct: <task>\\nQuery: <text>\". Unknown intents fail closed.

   Mutants are self-contained and never call the subject var."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-mcp.embeddings.role :as role]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private intents [nil :memory/recall :memory/incident :memory/convention :memory/decision
                        "memory/incident"])

(defn- shape [{:keys [intent text]}]
  (role/shape-query-for-intent intent text))

(def ^:private gen-input
  (gen/let [intent (gen/elements intents)
            text   gen/string-alphanumeric]
    {:intent intent :text text}))

(def ^:private input-of (atom nil))

(defn- run-shape [input]
  (reset! input-of input)
  (shape input))

(defn- well-shaped? [out]
  (let [{:keys [text]} @input-of
        suffix (str "\nQuery: " text)
        head   (subs out 0 (max 0 (- (count out) (count suffix))))]
    (and (str/starts-with? out "Instruct: ")
         (str/ends-with? out suffix)
         (not (str/includes? head "\nQuery: ")))))

(deftrifecta shape-query-for-intent-contract
  hive-mcp.embeddings.role-intent-trifecta-test/run-shape
  {:golden-path "test/golden/embeddings/shape-query-for-intent.edn"
   :cases       {:default-intent {:intent nil :text "SIGSEGV crash JDK 25 bug use Java 21"}
                 :incident       {:intent :memory/incident :text "NPE in search"}
                 :convention     {:intent :memory/convention :text "add a namespace"}
                 :decision       {:intent :memory/decision :text "why konserve"}
                 :string-intent  {:intent "memory/recall" :text "x"}}
   :gen         gen-input
   :pred        well-shaped?
   :num-tests   200
   :mutations   [["bare query — the original behaviour, no instruction"
                  (fn [{:keys [text]}] text)]
                 ["swapped order — query before instruction"
                  (fn [{:keys [text]}] (str "Query: " text "\nInstruct: task"))]
                 ["missing newline separator"
                  (fn [{:keys [text]}] (str "Instruct: task Query: " text))]]
   :assert      (fn []
                  (let [out (run-shape {:intent :memory/incident :text "NPE in search"})]
                    (is (well-shaped? out) "Qwen3 shape: Instruct: <task>, newline, Query: <text>")
                    (is (str/starts-with? out (str "Instruct: "
                                                   (role/intent-instruction :memory/incident)
                                                   "\nQuery: "))
                        "the intent's own task, then the newline separator"))
                  (is (= (role/shape-query-for-intent nil "q")
                         (role/shape-query-for-intent :memory/recall "q"))
                      "nil intent is :memory/recall")
                  (is (not= (role/shape-query-for-intent :memory/incident "q")
                            (role/shape-query-for-intent :memory/decision "q"))
                      "each intent carries its own task"))})

(deftest unknown-intent-fails-closed
  (is (thrown? clojure.lang.ExceptionInfo (role/intent-instruction :memory/nope)))
  (is (thrown? clojure.lang.ExceptionInfo (role/shape-query-for-intent "bogus" "q"))))

(deftest instructions-describe-tasks-not-rankings
  (testing "no anti-instruction (prefer/rank/ignore/avoid) sneaks into the registry"
    (doseq [[k s] role/intent-instructions
            :let [lower (str/lower-case s)]]
      (is (str/starts-with? s "Given ") (str k))
      (is (not-any? #(str/includes? lower %) ["prefer" "rank" "ignore" "avoid"]) (str k)))))

(deftest document-side-takes-no-intent
  (testing "shape-document is unchanged: raw content, no instruction"
    (is (= "body" (role/shape-document :raw {:content "body"})))
    (is (not (str/includes? (role/shape-document :raw {:content "body"}) "Instruct:")))))
