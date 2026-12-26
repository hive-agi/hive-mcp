(ns hive-mcp.tools.hive-project-editor-free-test
  "Editor-free .hive-project.edn generation and the implicit-write guard.

   `project generate` used to answer an error with no Emacs daemon, because
   `get-projectile-info` only asked the vessel. Card 20261215211633-44b5383b.
   Card 20261215162546-58414791: the startup scan must never dirty a main
   checkout, so an implicit write happens only when the file is git-ignored
   or the directory is not a git work tree."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.hive-project :as hp]
            [hive-mcp.test.stub.swarm-host :as host]
            [hive-spi.editor.services :as svc]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- temp-project!
  "A throwaway directory holding FILES (a .git entry counts as a dir)."
  [files]
  (let [d (.toFile (java.nio.file.Files/createTempDirectory
                    "hp-editor-free" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (doseq [n files]
      (if (= ".git" n)
        (.mkdirs (io/file d n))
        (spit (io/file d n) "{}")))
    (.getCanonicalPath d)))

(defn- with-project [files f]
  (let [d (temp-project! files)]
    (try (f d)
         (finally (doseq [x (reverse (file-seq (io/file d)))] (.delete ^java.io.File x))))))

(defn- no-vessel [f]
  (let [prior (get (svc/registered) :vessel)]
    (svc/unregister-services! :vessel)
    (try (f) (finally (when (seq prior) (svc/register-services! :vessel prior))))))

(deftest get-projectile-info-falls-back-locally-with-no-vessel
  (with-project [".git" "deps.edn"]
    (fn [d]
      (no-vessel
       (fn []
         (let [info (#'hp/get-projectile-info d)]
           (is (= (.getName (io/file d)) (:name info)))
           (is (= d (:root info)))
           (is (string? (:type info)))))))))

(deftest generate-succeeds-with-no-vessel
  (with-project [".git" "deps.edn"]
    (fn [d]
      (no-vessel
       (fn []
         (let [resp (hp/handle-generate-hive-project {:directory d})
               body (json/read-str (:text resp) :key-fn keyword)]
           (is (true? (:success body)))
           (is (.exists (io/file d ".hive-project.edn")))
           (is (= "clojure-cli" (:project-type body)))))))))

(deftest an-editor-that-answers-still-wins
  (with-project [".git" "package.json"]
    (fn [d]
      (host/with-swarm-host
        [_host (host/answering
                {:project/info {:success true :timed-out false
                                :result (json/write-str
                                         {:name "from-editor" :root d :type "npm"})}})]
        (let [info (#'hp/get-projectile-info d)]
          (is (= "from-editor" (:name info)) "the editor answer is kept"))))))

(deftest implicit-write-verdict-never-dirties-a-checkout
  (is (= {:write? false :reason "would-dirty"}
         (hp/implicit-write-verdict {:in-worktree? true :ignored? false})))
  (is (:write? (hp/implicit-write-verdict {:in-worktree? true :ignored? true})))
  (is (:write? (hp/implicit-write-verdict {:in-worktree? false :ignored? false}))))

(deftest explicit-generation-still-writes
  (with-project [".git" "deps.edn"]
    (fn [d]
      (let [r (hp/generate-hive-project-headless! d)]
        (is (:success r))
        (is (.exists (io/file d ".hive-project.edn")))))))

(deftest startup-scan-skips-a-worktree-it-would-dirty
  (with-project [".git" "deps.edn"]
    (fn [d]
      (sh/sh "git" "-C" d "init" "-q")
      (let [v (#'hp/implicit-write-verdict* d)]
        (is (false? (:write? v)) "a checkout where the file is not ignored")
        (is (= "would-dirty" (:reason v)))))))
