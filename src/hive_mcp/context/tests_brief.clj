(ns hive-mcp.context.tests-brief
  "The Tests paragraph a ling working in a Clojure project starts with, so the
   rule does not depend on a coordinator remembering to paste it (convention
   20261222115619-1d065be0). One text for every spawn path: hive-mcp's own
   spawn calls `with-tests-brief`, and an addon that starts lings itself may."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def paragraph
  "How a ling tests a Clojure project."
  (str "Tests: no cold JVM. Index your worktree first with `code carto auto directory=<your "
       "worktree>`, then find the affected test namespaces with `code carto impact` on each "
       "changed form. 0 dependents or `target-not-indexed` is not proof that there is nothing "
       "to test: index, ask again, and look for the namespace's own test. Add the tests you "
       "wrote, and run only those with `code carto run-tests namespace=<ns> scope=<your "
       "worktree>` (raise `timeout_ms` for a slow one), or in the warm nREPL your worktree "
       "already has. If your tools are sandboxed, `carto auto` and `carto run-tests` are "
       "refused, because they run your files on the host: skip them, try your code with "
       "`clojure_eval` (cljw) and `bash`, and let CI run your tests on the pull request. "
       "Name the tests in your report, and say which ones you did not run yourself. Do not run "
       "the whole suite: CI runs it on the pull request. If the repository has no CI workflow, "
       "say so in your report; the suite was then not run."))

(def clojure-markers
  "Files that make a directory a Clojure project."
  ["deps.edn" "project.clj" "shadow-cljs.edn"])

(defn clojure-project?
  "True when DIRECTORY, or a parent up to its repository root (the first one
   holding `.git`), has one of `clojure-markers`. Reads the filesystem."
  [directory]
  (loop [dir (some-> directory io/file .getAbsoluteFile)]
    (cond
      (nil? dir)                                            false
      (some #(.isFile (io/file dir %)) clojure-markers)     true
      (.exists (io/file dir ".git"))                        false
      :else                                                 (recur (.getParentFile dir)))))

(defn for-directory
  "`paragraph` when DIRECTORY is inside a Clojure project, else nil."
  [directory]
  (when (clojure-project? directory) paragraph))

(defn with-tests-brief
  "TASK with the paragraph for DIRECTORY before it. TASK unchanged when it is
   nil, when it already carries the paragraph, or outside a Clojure project."
  [task directory]
  (let [brief (when (and task (not (str/includes? task paragraph)))
                (for-directory directory))]
    (if brief (str brief "\n\n---\n\n" task) task)))

(m/=> clojure-project? [:=> [:cat [:maybe :string]] :boolean])
(m/=> for-directory [:=> [:cat [:maybe :string]] [:maybe :string]])
(m/=> with-tests-brief [:=> [:cat [:maybe :string] [:maybe :string]] [:maybe :string]])
