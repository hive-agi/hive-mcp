(ns hive-mcp.tools.project-local-test
  "The project verbs answer with no editor: when no vessel ran the op,
   hive-mcp.tools.projectile falls back to hive-mcp.tools.project-local.
   The vessel is the stub swarm host; no Emacs is contacted."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.context.request :as request]
            [hive-mcp.test.stub.swarm-host :as host]
            [hive-mcp.tools.project-local :as local]
            [hive-mcp.tools.projectile :as projectile]
            [hive-spi.editor.services :as svc]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn- temp-repo!
  "A throwaway git repo with two source files; its canonical path."
  []
  (let [d (.toFile (java.nio.file.Files/createTempDirectory
                    "project-local-test" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (io/make-parents (io/file d "src" "a" "core.clj"))
    (spit (io/file d "src" "a" "core.clj") "(ns a.core)\n(defn needle-fn [] 1)\n")
    (spit (io/file d "deps.edn") "{}\n")
    (sh/sh "git" "init" "-q" :dir d)
    (.getCanonicalPath d)))

(defn- without-vessel
  "Run F with no :vessel capability registered (a host without an editor)."
  [f]
  (let [prior (get (svc/registered) :vessel)]
    (svc/unregister-services! :vessel)
    (try (f) (finally (when (seq prior) (svc/register-services! :vessel prior))))))

(deftest editor-absent-reads-only-never-ran-failures
  (is (true? (projectile/editor-absent? (svc/unavailable :vessel :dispatch))))
  (is (true? (projectile/editor-absent? {:success false :error "can't find socket; start a server"})))
  (is (false? (projectile/editor-absent? {:success true :result "[]"})))
  (is (false? (projectile/editor-absent? {:success false :error "projectile not loaded"}))))

(deftest pure-helpers
  (is (local/matches-pattern? "core" "src/a/core.clj"))
  (is (local/matches-pattern? "src/*.clj" "src/a/core.clj"))
  (is (not (local/matches-pattern? "*.cljs" "src/a/core.clj")))
  (is (= {:file "./x.clj" :line 2 :content "(defn f [])"}
         (local/parse-search-line "./x.clj:2:  (defn f [])")))
  (is (nil? (local/parse-search-line "no hit here"))))

(deftest project-root-climbs-to-git
  (let [root (temp-repo!)]
    (is (= root (local/project-root (str root "/src/a"))))))

(deftest verbs-answer-with-no-editor
  (let [root (temp-repo!)]
    (without-vessel
     (fn []
       (testing "info"
         (let [r (projectile/handle-projectile-info {:directory (str root "/src")})
               m (json/read-str (:text r) :key-fn keyword)]
           (is (not (:isError r)))
           (is (= root (:root m)))
           (is (= "clojure-deps" (:type m)))
           (is (= "local" (:backend m)))
           (is (= 2 (:file-count m)))))
       (with-redefs [request/current-directory (constantly root)]
         (testing "files with a pattern"
           (let [r (projectile/handle-projectile-files {:pattern "core"})]
             (is (= ["src/a/core.clj"] (json/read-str (:text r))))))
         (testing "find"
           (let [r (projectile/handle-projectile-find-file {:filename "core.clj"})
                 [hit] (json/read-str (:text r) :key-fn keyword)]
             (is (= "src/a/core.clj" (:relative hit)))
             (is (= (str root "/src/a/core.clj") (:absolute hit)))))
         (testing "search"
           (let [r (projectile/handle-projectile-search {:pattern "needle-fn"})
                 hits (json/read-str (:text r) :key-fn keyword)]
             (is (= 1 (count hits)))
             (is (str/ends-with? (:file (first hits)) "core.clj"))
             (is (= 2 (:line (first hits))))))
         (testing "recent"
           (let [r (projectile/handle-projectile-recent {})]
             (is (= #{"src/a/core.clj" "deps.edn"} (set (json/read-str (:text r))))))))
       (testing "list answers a JSON vector"
         (is (vector? (json/read-str (:text (projectile/handle-projectile-list-projects {}))))))))))

(deftest an-editor-that-answers-still-wins
  (host/with-swarm-host [_ (fn [_ _] {:success true :result "[\"from-editor\"]"})]
    (is (= {:type "text" :text "[\"from-editor\"]"}
           (projectile/handle-projectile-files {:pattern "x"})))))

(deftest an-editor-error-is-not-masked
  (host/with-swarm-host [_ (fn [_ _] {:success false :error "projectile not loaded"})]
    (let [r (projectile/handle-projectile-recent {})]
      (is (:isError r))
      (is (str/includes? (:text r) "projectile not loaded")))))
