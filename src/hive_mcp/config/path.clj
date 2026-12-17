(ns hive-mcp.config.path
  "Where the global config.edn lives. A leaf: no requires, so every config
   reader can depend on it without pulling anything else in."
  (:require [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn resolve-config-path
  "The config.edn path for an HIVE_MCP_CONFIG value and a home directory.
   A non-blank ENV-PATH wins; otherwise HOME/.config/hive-mcp/config.edn."
  [env-path home]
  (if (and (string? env-path) (not (.isBlank ^String env-path)))
    env-path
    (str home "/.config/hive-mcp/config.edn")))
(m/=> resolve-config-path
      [:=> [:cat [:any {:gen/schema [:maybe :string]}]
                  [:any {:gen/schema :string}]] :string])

(def config-path
  "The global config.edn of this process. The hive.mcp.config system property,
   then HIVE_MCP_CONFIG, names another file, so a second instance (or a test
   JVM) runs from its own config."
  (resolve-config-path (or (System/getProperty "hive.mcp.config")
                           (System/getenv "HIVE_MCP_CONFIG"))
                       (System/getProperty "user.home")))

(def operator-config-path
  "The operator's own config.edn, whatever override this process runs under.
   A test JVM must never write it."
  (resolve-config-path nil (System/getProperty "user.home")))

(defn test-jvm?
  "True when this JVM was started by a test alias (-Dhive.test=true)."
  []
  (= "true" (System/getProperty "hive.test")))

(m/=> test-jvm? [:=> [:cat] :boolean])

(def operator-data-root
  "The operator's hive-mcp data directory, where the live KG stores live."
  (str (System/getProperty "user.home") "/.local/share/hive-mcp"))

(defn test-run-from?
  "True when a JVM with hive.test property PROP and main command line CMD
   (sun.java.command) runs tests."
  [prop cmd]
  (boolean
   (or (= "true" prop)
       (and (string? cmd)
            (re-find #"(?:^|\s)-m\s+(?:cognitect\.test-runner|hive-mcp\.test-runner|kaocha\.runner|clojure\.test)(?:\s|$)"
                     cmd)))))

(m/=> test-run-from? [:=> [:cat [:maybe :string] [:maybe :string]] :boolean])

(defn test-run?
  "True when this JVM runs tests (see test-run-from?)."
  []
  (test-run-from? (System/getProperty "hive.test")
                  (System/getProperty "sun.java.command")))

(m/=> test-run? [:=> [:cat] :boolean])

(defn operator-store-path?
  "True when PATH is ROOT or lies under it."
  [root path]
  (boolean
   (when (string? path)
     (let [norm (fn [^String p] (.normalize (.toAbsolutePath (java.nio.file.Paths/get p (make-array String 0)))))]
       (.startsWith ^java.nio.file.Path (norm path) ^java.nio.file.Path (norm root))))))

(m/=> operator-store-path? [:=> [:cat :string [:maybe :string]] :boolean])

(defn refuse-operator-store!
  "PATH, unless this JVM runs tests and PATH lies in the operator's data root."
  [backend path]
  (if (and (test-run?) (operator-store-path? operator-data-root path))
    (throw (ex-info (str "Refused: a test JVM tried to open the operator's " (name backend)
                         " store at " path ". Point the test at a temp directory.")
                    {:error :store/operator-path-refused
                     :backend backend
                     :path path
                     :operator-data-root operator-data-root}))
    path))

(m/=> refuse-operator-store! [:=> [:cat :keyword [:maybe :string]] [:maybe :string]])
