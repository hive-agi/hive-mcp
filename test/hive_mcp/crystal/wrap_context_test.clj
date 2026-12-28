(ns hive-mcp.crystal.wrap-context-test
  "Editor-free wrap context: the git and recent-files half of a session wrap
   is gathered on the JVM with no Emacs daemon and no vessel registered.
   Card 20261215211614-2a2573a7."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.crystal.wrap-context :as wc]
            [hive-mcp.crystal.harvest.collect :as collect]
            [hive-mcp.tools.crystal :as crystal]
            [hive-spi.editor.services :as svc]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- temp-repo!
  "A throwaway git repo with one committed file; its canonical path."
  []
  (let [d (.toFile (java.nio.file.Files/createTempDirectory
                    "wrap-context-test" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (io/make-parents (io/file d "src" "a.clj"))
    (spit (io/file d "src" "a.clj") "(ns a)\n")
    (sh/sh "git" "-C" (str d) "init" "-q")
    (sh/sh "git" "-C" (str d) "config" "user.email" "t@example.com")
    (sh/sh "git" "-C" (str d) "config" "commit.gpgsign" "false")
    (sh/sh "git" "-C" (str d) "config" "user.name" "t")
    (sh/sh "git" "-C" (str d) "add" "--all")
    (sh/sh "git" "-C" (str d) "commit" "-q" "-m" "init")
    (sh/sh "git" "-C" (str d) "branch" "-M" "main")
    (.getCanonicalPath d)))

(defn- without-vessel
  "Run F with no :vessel capability registered (a host with no editor)."
  [f]
  (let [prior (get (svc/registered) :vessel)]
    (svc/unregister-services! :vessel)
    (try (f) (finally (when (seq prior) (svc/register-services! :vessel prior))))))

(deftest git-status-reads-a-repo-with-no-editor
  (let [root (temp-repo!)
        st (wc/git-status root)]
    (testing "branch and uncommitted flag come from plain git"
      (is (not (str/blank? (:branch st))))
      (is (false? (:has-uncommitted st)) "a fresh commit leaves nothing uncommitted"))
    (testing "a dirty file flips :has-uncommitted"
      (spit (io/file root "src" "a.clj") "(ns a)\n;; changed\n")
      (is (true? (:has-uncommitted (wc/git-status root)))))
    (testing "unmerged feature branches are listed"
      (sh/sh "git" "-C" (str root) "checkout" "-q" "-b" "feature/x")
      (spit (io/file root "f.txt") "x")
      (sh/sh "git" "-C" (str root) "add" "--all")
      (sh/sh "git" "-C" (str root) "commit" "-q" "-m" "feat")
      (is (some #{"feature/x"} (:unmerged-feature-branches (wc/git-status root))))
      (sh/sh "git" "-C" (str root) "checkout" "-q" "-"))
    (testing "every key is present and of the declared shape"
      (is (every? #(contains? st %) [:branch :has-uncommitted
                                     :unmerged-feature-branches :commits-since-midnight])))))

(deftest git-status-outside-a-repo-is-empty-not-an-error
  (let [d (.toFile (java.nio.file.Files/createTempDirectory
                    "wrap-context-nogit" (make-array java.nio.file.attribute.FileAttribute 0)))
        st (wc/git-status (.getAbsolutePath d))]
    (is (nil? (:branch st)))
    (is (false? (:has-uncommitted st)))
    (is (= [] (:unmerged-feature-branches st)))
    (is (= [] (:commits-since-midnight st)))))

(deftest recent-files-are-the-newest-files-by-mtime
  (let [root (temp-repo!)]
    (spit (io/file root "b.txt") "b")
    (Thread/sleep 20)
    (spit (io/file root "c.txt") "c")
    (let [rs (wc/recent-files root 2)]
      (is (= ["c.txt" "b.txt"] rs)))))

(deftest local-context-it-has-git-and-recent-files
  (let [root (temp-repo!)
        ctx (wc/local-context root)]
    (is (= "local" (:backend ctx)))
    (is (map? (:git ctx)))
    (is (some #{"src/a.clj"} (:recent-files ctx)))))

(deftest merge-context-keeps-editor-data-beside-local
  (let [local {:git {:branch "main"} :recent-files [] :backend "local"}]
    (testing "no editor answer: :editor nil, local context intact"
      (let [m (wc/merge-context local nil)]
        (is (nil? (:editor m)))
        (is (= local (dissoc m :editor)))))
    (testing "editor answer is kept under :editor"
      (let [m (wc/merge-context local {:open-buffers ["a.clj"]})]
        (is (= {:open-buffers ["a.clj"]} (:editor m)))))))

(deftest wrap-gather-carries-local-context-with-no-editor
  (let [root (temp-repo!)]
    (without-vessel
     (fn []
       (with-redefs [collect/harvest-all (fn [_]
                                           {:summary {} :session "s"
                                            :progress-notes [] :completed-tasks []
                                            :git-commits [] :recalls {}
                                            :hivemind-messages [] :kanban-activity {}
                                            :kg-edges-created {} :kanban-movements {}
                                            :memory-ids-created [] :memory-ids-accessed []})]
         (let [resp (crystal/handle-wrap-gather {:directory root})
               data (json/read-str (:text resp) :key-fn keyword)
               ctx (:context data)]
           (testing "the local context is present with no vessel registered"
             (is (some? (:git ctx)))
             (is (= "local" (:backend ctx)))
             (is (nil? (:editor ctx)))
             (is (true? (get-in data [:summary :has-local-context]))))))))))
