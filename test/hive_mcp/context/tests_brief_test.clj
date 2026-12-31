(ns hive-mcp.context.tests-brief-test
  "Every ling spawned into a Clojure project is told how to test, preset or
   not; a ling in any other project is not."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.agent.ling.spawn :as spawn]
            [hive-mcp.context.tests-brief :as tb]
            [hive-test.mutation :refer [deftest-mutations]]
            [hive-mcp.extensions.soft :as soft])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- project!
  "A temp directory holding FILES (relative paths, a trailing / is a
   directory). Returns its path."
  [& files]
  (let [root (.toFile (Files/createTempDirectory "tests-brief" (make-array FileAttribute 0)))]
    (doseq [f files]
      (let [file (io/file root f)]
        (if (str/ends-with? f "/")
          (.mkdirs file)
          (do (io/make-parents file) (spit file "{}")))))
    (.getPath root)))

(def ^:private cases
  "label -> [files, cwd below the root, is it a Clojure project?]"
  {"deps.edn"                          [[".git/" "deps.edn"] "" true]
   "a worktree, where .git is a file"  [[".git" "deps.edn"] "" true]
   "project.clj"                       [[".git/" "project.clj"] "" true]
   "shadow-cljs.edn beside npm"        [[".git/" "package.json" "shadow-cljs.edn"] "" true]
   "deps.edn beside go.mod"            [[".git/" "go.mod" "deps.edn"] "" true]
   "a directory inside the project"    [[".git/" "deps.edn" "src/a/"] "src/a" true]
   "go"                                [[".git/" "go.mod"] "" false]
   "npm"                               [[".git/" "package.json"] "" false]
   "no marker"                         [[".git/" "README.md"] "" false]
   "a go repo inside a clojure folder" [["deps.edn" "svc/.git/" "svc/go.mod"] "svc" false]})

(deftest the-paragraph-is-for-clojure-projects-only
  (doseq [[label [files below clojure?]] cases]
    (let [cwd (.getPath (io/file (apply project! files) below))]
      (testing label
        (is (= (when clojure? tb/paragraph) (tb/for-directory cwd)))
        (is (= (str (when clojure? (str tb/paragraph "\n\n---\n\n")) "Fix the bug.")
               (tb/with-tests-brief "Fix the bug." cwd)))))))

(deftest-mutations project-detection-mutants-are-killed
  hive-mcp.context.tests-brief/clojure-project?
  [["every project is Clojure" (constantly true)]
   ["no project is Clojure" (constantly false)]
   ["only the directory itself is read"
    (fn [dir] (boolean (some #(.isFile (io/file dir %)) tb/clojure-markers)))]
   ["the walk ignores the repository root"
    (fn [dir]
      (boolean (some (fn [d] (some #(.isFile (io/file d %)) tb/clojure-markers))
                     (take-while some? (iterate #(.getParentFile %) (io/file dir))))))]]
  (fn []
    (doseq [[label [files below clojure?]] cases]
      (is (= clojure? (tb/clojure-project? (.getPath (io/file (apply project! files) below)))) label))))

(deftest no-directory-and-no-task-are-left-alone
  (is (nil? (tb/for-directory nil)))
  (is (nil? (tb/for-directory "/no/such/directory")))
  (is (nil? (tb/with-tests-brief nil (project! ".git/" "deps.edn")))
      "a spawn with no task stays a spawn with no task"))

(deftest a-brief-that-already-says-it-is-not-told-twice
  (let [task (str "Fix the bug.\n\n" tb/paragraph)]
    (is (= task (tb/with-tests-brief task (project! ".git/" "deps.edn"))))))

(deftest the-paragraph-names-the-warm-verbs-and-leaves-the-suite-to-ci
  (doseq [s ["no cold JVM" "code carto impact" "code carto run-tests namespace=<ns> scope=<your worktree>"
             "Do not run the whole suite: CI runs it on the pull request."]]
    (is (str/includes? tb/paragraph s) s))
  (testing "a repository without a workflow has no CI to run the suite"
    (is (str/includes? tb/paragraph "If the repository has no CI workflow, say so in your report")))
  (testing "an unindexed worktree answers 0 dependents, so indexing comes first"
    (is (apply < (map #(or (str/index-of tb/paragraph %) -1)
                      ["code carto auto directory=<your worktree>" "code carto impact"
                       "`target-not-indexed` is not proof that there is nothing to test"])))))

(deftest the-paragraph-tells-a-sandboxed-ling-what-works-there
  (doseq [s ["If your tools are sandboxed, `carto auto` and `carto run-tests` are refused"
             "`clojure_eval` (cljw)" "let CI run your tests on the pull request"
             "say which ones you did not run yourself"]]
    (is (str/includes? tb/paragraph s) s)))

(deftest a-spawned-ling-without-a-preset-gets-it
  (let [render (fn [cwd] (#'spawn/enrich-task {:task "Fix the bug." :cwd cwd :presets []}))]
    (testing "a Clojure project"
      (let [text (render (project! ".git/" "deps.edn"))]
        (is (str/includes? text tb/paragraph))
        (is (str/ends-with? text "Fix the bug.") "the task stays last")))
    (testing "a Go project"
      (is (not (str/includes? (render (project! ".git/" "go.mod")) "no cold JVM"))))
    (testing "with the catchup context a running host puts before the task"
      (with-redefs [soft/resolve-soft (fn [_] (constantly "CATCHUP"))]
        (is (= (str "CATCHUP\n\n---\n\n" tb/paragraph "\n\n---\n\nFix the bug.")
               (render (project! ".git/" "deps.edn"))))))
    (testing "no task, no brief"
      (is (nil? (#'spawn/enrich-task {:cwd (project! ".git/" "deps.edn")}))))))
