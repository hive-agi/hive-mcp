(ns hive-mcp.test-runner-selection-test
  "GATE: a focused run is focused.

   cognitect.test-runner UNIONS its namespace selectors — `-n x` means \"x OR
   anything matching -r\" — so an alias whose :main-opts carry the whole-suite
   `-r` turned `-M:test-unit -n <one-ns>` into the entire unit tier (15125
   tests, one JVM per ling per brief). The default-tier universe therefore
   lives in hive-mcp.test-runner/selection, which applies it only when the
   caller named no selector.

   Three things are asserted:
     1. selection itself: -n / -r pass through untouched; -v narrows to the
        namespaces its vars live in; no selector yields the default regex;
        an unqualified -v is refused rather than silently ignored;
     2. the CONSEQUENCE, through cognitect's own ns-filter over the real
        namespaces on the test path: a `-n` of one namespace selects exactly
        that namespace (not the tier), and no selector selects the tier;
     3. the deps.edn aliases do not reintroduce the union: :test, :test-unit
        and :test-focus :main-opts carry no -r/--namespace-regex."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.tools.cli :as cli]
            [clojure.tools.namespace.find :as find]
            [cognitect.test-runner :as runner]
            [clojure.edn :as edn]
            [hive-mcp.test-runner :as tr]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- nses-on-the-test-path
  "Every namespace clojure.tools.namespace sees under test/ — the same walk the
   runner does before it filters. Read off the disk, never a hand list."
  []
  (set (find/find-namespaces-in-dir (io/file "test"))))

(defn- selected
  "The namespaces cognitect's runner would RUN for argv ARGS, computed with the
   runner's own ns-filter over the real test tree. Nothing is loaded."
  [args]
  (let [parsed (cli/parse-opts args runner/cli-options)
        opts   (tr/selection (:options parsed))
        keep?  (#'runner/ns-filter opts)]
    (into #{} (filter keep?) (nses-on-the-test-path))))

(deftest a-named-namespace-is-the-only-one-selected
  (let [one  'hive-mcp.batch-test
        got  (selected ["-n" (str one)])
        all  (nses-on-the-test-path)]
    (testing "the test tree is the universe (non-vacuity)"
      (is (< 300 (count all)) (str "only " (count all) " namespaces under test/"))
      (is (contains? all one)))
    (testing "-n selects EXACTLY that namespace, not the tier"
      (is (= #{one} got)
          (str "-n " one " selected " (count got) " namespaces; it must select one")))))

(deftest no-selector-is-the-whole-default-tier
  (let [got (selected [])
        all (nses-on-the-test-path)]
    (is (< 300 (count got)) (str "no-selector run selected only " (count got)))
    (is (every? #(re-matches tr/default-tier-ns-regex (name %)) got))
    (testing "the backend-coupled suites stay out of the default tier"
      (is (not-any? #(str/starts-with? (name %) "hive-mcp.backends.") got)))
    (testing "and it is a real subset of the tree, not a coincidence"
      (is (< (count got) (count all))))))

(deftest a-var-narrows-to-its-own-namespace
  (let [v   'hive-mcp.batch-test/run-operations-happy-path
        got (selected ["-v" (str v)])]
    (is (= #{'hive-mcp.batch-test} got)
        (str "-v " v " selected " (count got) " namespaces"))))

(deftest a-caller-regex-is-the-caller-s
  (let [got (selected ["-r" "^hive-mcp\\.launch\\..*-test$"])]
    (is (seq got))
    (is (every? #(str/starts-with? (name %) "hive-mcp.launch.") got))
    (is (not-any? #(= 'hive-mcp.batch-test %) got)
        "the default-tier regex was unioned in: -r must REPLACE the universe")))

(deftest an-unqualified-var-is-refused-not-ignored
  (let [e (try (tr/selection {:var #{'some-test}})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (some? e) "an unqualified -v must be refused, not silently ignored")
    (is (= :unqualified-var (:error (ex-data e))))
    (is (= ['some-test] (:vars (ex-data e))))))

(deftest the-aliases-do-not-reintroduce-the-union
  (let [deps   (edn/read-string (slurp "deps.edn"))
        opts   (fn [k] (get-in deps [:aliases k :main-opts]))
        regexy (fn [argv]
                 (some #{"-r" "--namespace-regex"} argv))]
    (doseq [k [:test :test-unit :test-focus]]
      (testing (str k " :main-opts")
        (let [argv (opts k)]
          (is (seq argv) (str k " lost its :main-opts"))
          (is (not (regexy argv))
              (str k " :main-opts carry a namespace regex again: cognitect unions"
                   " -n with -r, so that takes every focused run back to the"
                   " whole tier. argv=" (pr-str argv))))))))
