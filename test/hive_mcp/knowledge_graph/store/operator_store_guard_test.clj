(ns hive-mcp.knowledge-graph.store.operator-store-guard-test
  "A test JVM never reaches the operator's live KG stores. Every path here is a
   string or a fresh temp directory: nothing under the operator's data root is
   opened, created or locked."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-mcp.config.core :as config]
            [hive-mcp.config.path :as path]
            [hive-mcp.knowledge-graph.connection.detect :as detect]
            [hive-mcp.knowledge-graph.slots.factory :as factory]
            [hive-mcp.knowledge-graph.store.datahike-config :as dhc]
            [hive-mcp.knowledge-graph.store.datalevin-config :as dlc]
            [hive-mcp.knowledge-graph.connection.store :as store]
            [hive-mcp.knowledge-graph.protocol :as proto]
            [clojure.edn :as edn]
            [hive-mcp.knowledge-graph.versioning :as versioning]
            [clojure.string :as str]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- delete-tree! [^java.io.File f]
  (when (and (.isDirectory f) (not (java.nio.file.Files/isSymbolicLink (.toPath f))))
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(defn- with-temp-dir
  "Calls F with a fresh temp directory and removes the directory afterwards."
  [f]
  (let [d (java.nio.file.Files/createTempDirectory
           "operator-store-guard" (make-array java.nio.file.attribute.FileAttribute 0))]
    (try (f (str d))
         (finally (delete-tree! (.toFile d))))))

(defn- refusal [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo e
         (when (= :store/operator-path-refused (:error (ex-data e)))
           (ex-data e)))))

(deftest a-test-run-is-recognised-by-property-or-runner-main
  (is (path/test-run-from? "true" nil))
  (is (path/test-run-from? nil "clojure.main -m cognitect.test-runner -n a.b-test"))
  (is (path/test-run-from? nil "clojure.main -m hive-mcp.test-runner -e :integration"))
  (is (path/test-run-from? nil "clojure.main -m kaocha.runner"))
  (is (path/test-run-from? nil "clojure.main -i dev/init.clj -m clojure.test"))
  (is (not (path/test-run-from? nil "clojure.main -m hive-mcp.server.core --profile x")))
  (is (not (path/test-run-from? "false" "clojure.main -m nrepl.cmdline --port 7911")))
  (is (not (path/test-run-from? nil nil)))
  (testing "only clojure.main's own -m counts, not a later argument of the program"
    (is (not (path/test-run-from? nil "clojure.main -m hive-mcp.server.core --flag -m clojure.test")))
    (is (not (path/test-run-from? nil "clojure.main -m nrepl.cmdline -m cognitect.test-runner")))
    (is (not (path/test-run-from? nil "clojure.main --report stderr app.core -m kaocha.runner")))))

(deftest this-jvm-is-a-test-run
  (is (path/test-run?)))

(deftest operator-store-path-is-the-data-root-and-below
  (let [root "/srv/op/hive-mcp"]
    (is (path/operator-store-path? root root))
    (is (path/operator-store-path? root "/srv/op/hive-mcp/datahike"))
    (is (path/operator-store-path? root "/srv/op/hive-mcp/x/../datalevin"))
    (is (not (path/operator-store-path? root "/srv/op/hive-mcp-other/datahike")))
    (is (not (path/operator-store-path? root "/tmp/kg")))
    (is (not (path/operator-store-path? root nil)))))

(deftest a-symlink-into-the-operator-root-is-caught
  (with-temp-dir
    (fn [tmp]
      (let [no-attrs (make-array java.nio.file.attribute.FileAttribute 0)
            root (str tmp "/op/hive-mcp")
            elsewhere (str tmp "/work")
            link (str elsewhere "/kg-link")
            p (fn [s] (java.nio.file.Paths/get s (make-array String 0)))]
        (java.nio.file.Files/createDirectories (p (str root "/datahike")) no-attrs)
        (java.nio.file.Files/createDirectories (p elsewhere) no-attrs)
        (java.nio.file.Files/createSymbolicLink (p link) (p root) no-attrs)
        (is (path/operator-store-path? root link) "the link itself")
        (is (path/operator-store-path? root (str link "/datahike")) "an existing store under the link")
        (is (path/operator-store-path? root (str link "/not-yet/created")) "a store not created yet")
        (is (path/operator-store-path? link (str root "/datahike")) "a root reached through a link")
        (is (not (path/operator-store-path? root (str elsewhere "/kg"))))))))

(deftest a-test-run-refuses-the-operator-stores-by-name
  (doseq [[backend p] [[:datahike dhc/default-db-path]
                       [:datalevin dlc/default-db-path]
                       [:datahike path/operator-data-root]]]
    (testing (str backend " " p)
      (let [data (refusal #(path/refuse-operator-store! backend p))]
        (is (some? data) "named refusal")
        (is (= backend (:backend data)))
        (is (= p (:path data))))))
  (with-temp-dir
    (fn [tmp]
      (is (= tmp (path/refuse-operator-store! :datahike tmp)) "a temp store passes"))))

(deftest the-store-opts-refuse-the-operator-path-before-any-store-is-built
  (with-temp-dir
    (fn [tmp]
      (let [dh (fn [db-path backend opts]
                 (with-redefs [dhc/resolve-DatahikeKGConfig
                               (fn [& _] (r/ok {:db-path db-path :backend backend}))]
                   (#'factory/datahike-opts opts)))
            dl (fn [db-path]
                 (with-redefs [dlc/resolve-DatalevinKGConfig
                               (fn [& _] (r/ok {:db-path db-path :cache-limit 8}))]
                   (#'factory/datalevin-opts {})))]
        (is (some? (refusal #(dh dhc/default-db-path :file {}))) "datahike default path refused")
        (is (some? (refusal #(dl dlc/default-db-path))) "datalevin default path refused")
        (is (some? (refusal #(dh tmp :file {:db-path dhc/default-db-path})))
            "a caller-supplied operator path is refused too")
        (is (= tmp (:db-path (dh tmp :file {}))))
        (is (= tmp (:db-path (dl tmp))))
        (is (= :memory (:backend (dh dhc/default-db-path :memory {})))
            "an in-memory datahike store touches no path")))))

(deftest temp-dirs-are-removed
  (let [seen (atom nil)]
    (with-temp-dir (fn [tmp] (reset! seen tmp) (spit (str tmp "/f") "x")))
    (is (not (.exists (java.io.File. ^String @seen))))))

(deftest a-test-run-ignores-the-workspace-kg-backend
  (testing "the hierarchy thunk is never called in a test run"
    (let [asked (atom 0)
          hierarchy (fn [] (swap! asked inc) :datahike)]
      (is (= config/default-kg-backend
             (:backend (detect/backend-from {:test-run? true :hierarchy hierarchy}))))
      (is (zero? @asked))
      (is (= :datahike (:backend (detect/backend-from {:test-run? false :hierarchy hierarchy}))))
      (is (= :datascript (:backend (detect/backend-from {:property :datascript :test-run? true
                                                         :hierarchy hierarchy}))))))
  (testing "detect-backend feeds test-run? in, without touching the JVM's properties"
    (let [asked (atom 0)
          before (System/getProperty "hive.kg.backend")]
      (with-redefs [detect/walk-hierarchy-for-kg-backend (fn [] (swap! asked inc) :datahike)]
        (detect/detect-backend))
      (is (zero? @asked) "the .hive-project.edn hierarchy is not read")
      (is (= before (System/getProperty "hive.kg.backend"))))))

(deftest a-clojure-test-thread-is-a-test-run-without-the-property
  (is (path/in-clojure-test?) "a deftest body runs under clojure.test bindings")
  (is (path/test-run-from? nil "clojure.main -m clojure.run.exec" true)
      "-X through cognitect.test-runner.api: only the clojure.test signal is left")
  (is (not (path/test-run-from? nil "clojure.main -m clojure.run.exec" false)))
  (testing "the stated limit: a thread that inherited no bindings is not seen"
    (let [seen (promise)]
      (doto (Thread. ^Runnable (fn [] (deliver seen (path/in-clojure-test?)))) (.start) (.join))
      (is (false? @seen)))))

(deftest a-redirected-home-still-knows-the-account-store
  (is (= ["/tmp/h/.local/share/hive-mcp" "/srv/u/.local/share/hive-mcp" "/x/data/hive-mcp"]
         (path/operator-data-roots-from "/tmp/h" "/srv/u" "/x/data")))
  (is (= ["/srv/u/.local/share/hive-mcp"]
         (path/operator-data-roots-from "/srv/u" "/srv/u" " ")))
  (with-temp-dir
    (fn [tmp]
      (let [fake-home (str tmp "/redirected")
            account (str tmp "/account/.local/share/hive-mcp")]
        (with-redefs [path/operator-data-roots
                      (path/operator-data-roots-from fake-home (str tmp "/account") nil)]
          (is (some? (refusal #(path/refuse-operator-store! :datahike (str account "/datahike"))))
              "HIVE_KG_DB_PATH into the account's store is refused under -Duser.home=<tmp>")
          (is (= (str tmp "/kg") (path/refuse-operator-store! :datahike (str tmp "/kg")))))))))

(deftest a-refused-datalevin-store-is-not-swapped-for-datascript
  (let [installed (atom [])]
    (with-redefs [store/store-live? (constantly false)
                  proto/store-set? (constantly false)
                  proto/set-store! (fn [s] (swap! installed conj s))
                  detect/detect-backend (constantly :datalevin)
                  factory/backend->store
                  (fn [& _] (path/refuse-operator-store! :datalevin dlc/default-db-path))]
      (binding [store/*test-store* nil]
        (is (some? (refusal store/ensure-store!)) "the refusal reaches the caller")
        (is (empty? @installed) "no fallback store is installed")))))

(deftest the-versioned-store-refuses-the-operator-path
  (is (some? (refusal #(versioning/create-versioned-store {:db-path dhc/default-db-path}))))
  (is (some? (refusal #(versioning/create-versioned-store
                        {:db-path (str path/operator-data-root "/datahike-versioned")})))))

(deftest every-test-alias-marks-the-jvm-and-pins-datascript
  (let [aliases (:aliases (edn/read-string (slurp "deps.edn")))]
    (doseq [[k {:keys [jvm-opts]}] aliases
            :when (str/starts-with? (name k) "test")]
      (testing (str k)
        (is (some #{"-Dhive.test=true"} jvm-opts))
        (is (some #{"-Dhive.kg.backend=datascript"} jvm-opts))))))
