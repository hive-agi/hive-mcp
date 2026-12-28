(ns hive-mcp.config.path
  "Where the global config.edn lives. A leaf: no requires, so every config
   reader can depend on it without pulling anything else in."
  (:require [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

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

(def ^:private test-runner-mains
  #{"cognitect.test-runner" "hive-mcp.test-runner" "kaocha.runner" "clojure.test"})

(defn clojure-main-ns
  "The namespace clojure.main runs for main command line CMD (sun.java.command):
   the argument of the first -m/--main after clojure.main, past any -i/-e init
   options. Nil when CMD does not start clojure.main or its main option is not -m."
  [cmd]
  (when (string? cmd)
    (let [tokens (map str (enumeration-seq (java.util.StringTokenizer. ^String cmd)))
          args (rest (drop-while #(not= "clojure.main" %) tokens))]
      (loop [[t & more] args]
        (cond
          (nil? t) nil
          (#{"-i" "--init" "-e" "--eval"} t) (recur (rest more))
          (#{"-m" "--main"} t) (first more)
          :else nil)))))

(m/=> clojure-main-ns [:=> [:cat [:maybe :string]] [:maybe :string]])

(defn test-run-from?
  "True when a JVM with hive.test property PROP and main command line CMD
   (sun.java.command) runs tests: PROP is \"true\", clojure.main's own -m names a
   test runner, or IN-TEST? (see in-clojure-test?) is true."
  ([prop cmd] (test-run-from? prop cmd false))
  ([prop cmd in-test?]
   (boolean
    (or (= "true" prop)
        (contains? test-runner-mains (clojure-main-ns cmd))
        in-test?))))

(m/=> test-run-from? [:function
                      [:=> [:cat [:maybe :string] [:maybe :string]] :boolean]
                      [:=> [:cat [:maybe :string] [:maybe :string] :any] :boolean]])

(defn in-clojure-test?
  "True when the calling thread runs inside clojure.test: a test var is running
   (*testing-vars*) or a run-tests/test-ns is counting (*report-counters*, bound
   around :once fixtures too). This catches runs that set no -Dhive.test=true:
   -X through cognitect.test-runner.api, -e (clojure.test/run-tests) and REPL
   test commands that go through clojure.test. It reads thread bindings only, so
   a store opened outside a test body on a thread that did not inherit them (a
   namespace load, an agent thread, a plain Thread) is not seen."
  []
  (boolean
   (when-let [ns (find-ns 'clojure.test)]
     (let [v (fn [s] (some-> (ns-resolve ns s) deref))]
       (or (seq (v '*testing-vars*))
           (some? (v '*report-counters*)))))))

(m/=> in-clojure-test? [:=> [:cat] :boolean])

(defn test-run?
  "True when this JVM runs tests (see test-run-from?), or the calling thread runs
   inside clojure.test (see in-clojure-test?)."
  []
  (test-run-from? (System/getProperty "hive.test")
                  (System/getProperty "sun.java.command")
                  (in-clojure-test?)))

(m/=> test-run? [:=> [:cat] :boolean])

(defn operator-data-roots-from
  "The operator data roots for a user.home property USER-HOME, a HOME
   environment value ENV-HOME and an XDG_DATA_HOME value XDG: each non-blank one
   gives a root, so a JVM run under -Duser.home=<tmp> still knows the account's
   own store."
  [user-home env-home xdg]
  (let [blank? (fn [s] (or (not (string? s)) (.isBlank ^String s)))]
    (vec (distinct
          (cond-> []
            (not (blank? user-home)) (conj (str user-home "/.local/share/hive-mcp"))
            (not (blank? env-home))  (conj (str env-home "/.local/share/hive-mcp"))
            (not (blank? xdg))       (conj (str xdg "/hive-mcp")))))))

(m/=> operator-data-roots-from
      [:=> [:cat [:maybe :string] [:maybe :string] [:maybe :string]] [:vector :string]])

(def operator-data-roots
  "Every directory that may hold the operator's live KG stores."
  (operator-data-roots-from (System/getProperty "user.home")
                            (System/getenv "HOME")
                            (System/getenv "XDG_DATA_HOME")))

(defn- real-path
  "P made absolute and normalized, with its longest existing prefix replaced by
   that prefix's real path (symlinks resolved). Reads metadata only."
  ^java.nio.file.Path [^String p]
  (let [abs (.normalize (.toAbsolutePath (java.nio.file.Paths/get p (make-array String 0))))]
    (loop [^java.nio.file.Path prefix abs
           suffix '()]
      (cond
        (nil? prefix) abs
        (java.nio.file.Files/exists prefix (make-array java.nio.file.LinkOption 0))
        (reduce (fn [^java.nio.file.Path acc ^String s] (.resolve acc s))
                (.toRealPath prefix (make-array java.nio.file.LinkOption 0))
                suffix)
        :else (recur (.getParent prefix)
                     (if-let [n (.getFileName prefix)] (cons (str n) suffix) suffix))))))

(defn operator-store-path?
  "True when PATH is ROOT or lies under it, after both are normalized and the
   longest existing prefix of each is resolved to its real path, so a symlink
   into ROOT (or ROOT reached through a symlink) is caught."
  [root path]
  (boolean
   (when (string? path)
     (.startsWith (real-path path) (real-path root)))))

(m/=> operator-store-path? [:=> [:cat :string [:maybe :string]] :boolean])

(defn refuse-operator-store!
  "PATH, unless this JVM runs tests (test-run?) and PATH lies in one of
   operator-data-roots."
  [backend path]
  (if-let [root (and (test-run?)
                     (some #(when (operator-store-path? % path) %) operator-data-roots))]
    (throw (ex-info (str "Refused: a test JVM tried to open the operator's " (name backend)
                         " store at " path ". Point the test at a temp directory.")
                    {:error :store/operator-path-refused
                     :backend backend
                     :path path
                     :operator-data-root root}))
    path))

(m/=> refuse-operator-store! [:=> [:cat :keyword [:maybe :string]] [:maybe :string]])
