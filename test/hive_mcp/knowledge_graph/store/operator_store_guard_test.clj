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
            [hive-mcp.knowledge-graph.store.datalevin-config :as dlc]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn- temp-dir []
  (str (java.nio.file.Files/createTempDirectory
        "operator-store-guard" (make-array java.nio.file.attribute.FileAttribute 0))))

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
  (is (not (path/test-run-from? nil "clojure.main -m hive-mcp.server.core --profile x")))
  (is (not (path/test-run-from? "false" "clojure.main -m nrepl.cmdline --port 7911")))
  (is (not (path/test-run-from? nil nil))))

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

(deftest a-test-run-refuses-the-operator-stores-by-name
  (doseq [[backend p] [[:datahike dhc/default-db-path]
                       [:datalevin dlc/default-db-path]
                       [:datahike path/operator-data-root]]]
    (testing (str backend " " p)
      (let [data (refusal #(path/refuse-operator-store! backend p))]
        (is (some? data) "named refusal")
        (is (= backend (:backend data)))
        (is (= p (:path data))))))
  (let [tmp (temp-dir)]
    (is (= tmp (path/refuse-operator-store! :datahike tmp)) "a temp store passes")))

(deftest the-store-opts-refuse-the-operator-path-before-any-store-is-built
  (let [dh (fn [db-path backend opts]
             (with-redefs [dhc/resolve-DatahikeKGConfig
                           (fn [& _] (r/ok {:db-path db-path :backend backend}))]
               (#'factory/datahike-opts opts)))
        dl (fn [db-path]
             (with-redefs [dlc/resolve-DatalevinKGConfig
                           (fn [& _] (r/ok {:db-path db-path :cache-limit 8}))]
               (#'factory/datalevin-opts {})))
        tmp (temp-dir)]
    (is (some? (refusal #(dh dhc/default-db-path :file {}))) "datahike default path refused")
    (is (some? (refusal #(dl dlc/default-db-path))) "datalevin default path refused")
    (is (some? (refusal #(dh tmp :file {:db-path dhc/default-db-path})))
        "a caller-supplied operator path is refused too")
    (is (= tmp (:db-path (dh tmp :file {}))))
    (is (= tmp (:db-path (dl tmp))))
    (is (= :memory (:backend (dh dhc/default-db-path :memory {})))
        "an in-memory datahike store touches no path")))

(deftest a-test-run-ignores-the-workspace-kg-backend
  (let [prop (System/getProperty "hive.kg.backend")
        asked (atom 0)]
    (try
      (System/clearProperty "hive.kg.backend")
      (with-redefs [detect/walk-hierarchy-for-kg-backend (fn [] (swap! asked inc) :datahike)
                    config/get-service-value (constantly nil)]
        (when-not (System/getenv "HIVE_KG_BACKEND")
          (is (= config/default-kg-backend (detect/detect-backend))))
        (is (zero? @asked) "the .hive-project.edn hierarchy is not read"))
      (finally
        (when prop (System/setProperty "hive.kg.backend" prop))))))
