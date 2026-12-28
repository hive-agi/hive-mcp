(ns hive-mcp.config.memory-search-test
  "memory-search.query-template: absent is :raw, a known template is read, and
   anything else is refused where the config is read or set, saying why."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.config.core :as config]
            [hive-mcp.config.merge :as merge]
            [hive-mcp.config.schema :as schema]
            [hive-mcp.config.source :as source]
            [hive-mcp.server.config-reload :as config-reload]
            [hive-mcp.tools.consolidated.config :as config-tool]
            [taoensso.timbre :as log]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each (fn [t] (config/reset-config!) (try (t) (finally (config/reset-config!)))))

(defn- template-of [cfg]
  (binding [config/*config-source* (source/static-source cfg)]
    (config/get-memory-search-template)))

(defn- tmp-config [cfg]
  (let [f (doto (java.io.File/createTempFile "hive-memory-search" ".edn") .deleteOnExit)]
    (spit f (pr-str cfg))
    (.getPath f)))

(defn- load-logging
  "Load CFG from a file; [effective template, error lines logged]."
  [cfg]
  (let [lines (atom [])]
    (log/with-merged-config {:min-level :error
                             :appenders {:println {:enabled? false}
                                         :spit    {:enabled? false}
                                         ::seen   {:enabled? true
                                                   :fn (fn [{:keys [msg_]}] (swap! lines conj (force msg_)))}}}
      (config/load-global-config! (tmp-config cfg)))
    [(config/get-memory-search-template) @lines]))

(deftest the-default-is-raw
  (is (= :raw (template-of {})))
  (is (= :raw (template-of merge/default-config)))
  (is (= :raw (template-of {:memory-search nil})))
  (is (= :raw (template-of {:memory-search {}})))
  (is (= :raw (template-of {:memory-search {:query-template nil}})))
  (is (not (contains? merge/default-config :memory-search))
      "a boot writes no new key into the operator's file"))

(deftest a-known-template-is-read
  (is (= :qwen3-retrieval-v1 (template-of {:memory-search {:query-template :qwen3-retrieval-v1}})))
  (is (= [:qwen3-retrieval-v1 []]
         (load-logging {:memory-search {:query-template :qwen3-retrieval-v1}}))))

(deftest an-unknown-template-is-refused-when-the-config-is-read
  (doseq [bad [{:query-template :qwen3-retrieval-v9}
               {:query-template "qwen3-retrieval-v1"}
               {:query-templat :qwen3-retrieval-v1}]]
    (testing (pr-str bad)
      (let [[template lines] (load-logging {:memory-search bad})
            line (str/join "\n" lines)]
        (is (= :raw template))
        (is (str/includes? line (pr-str bad)) "names what was refused")
        (is (str/includes? line ":qwen3-retrieval-v1"))
        (is (str/includes? line ":raw")))
      (is (false? (:valid? (schema/validate-config {:memory-search bad})))))))

(deftest an-unknown-template-is-refused-when-the-config-is-set
  (let [path (tmp-config {:memory-search {:query-template :raw}})]
    (config/load-global-config! path)
    (testing "refused: the message names the value, and neither file nor memory changes"
      (let [e (try (config/set-config-value! "memory-search.query-template" :nope path) nil
                   (catch clojure.lang.ExceptionInfo e e))]
        (is (= :config/value-refused (:error (ex-data e))))
        (is (str/includes? (str (ex-message e)) ":nope"))
        (is (str/includes? (str (ex-message e)) ":qwen3-retrieval-v1")))
      (is (= :raw (config/get-memory-search-template)))
      (is (= {:query-template :raw} (:memory-search (edn/read-string (slurp path))))))
    (testing "a known template takes effect at once, and back"
      (config/set-config-value! "memory-search.query-template" :qwen3-retrieval-v1 path)
      (is (= :qwen3-retrieval-v1 (config/get-memory-search-template)))
      (is (= {:query-template :qwen3-retrieval-v1} (:memory-search (edn/read-string (slurp path)))))
      (config/set-config-value! "memory-search.query-template" :raw path)
      (is (= :raw (config/get-memory-search-template))))))

(deftest the-config-command-reports-the-refusal
  (binding [config/*config-source* (source/atom-source (atom {}) {})]
    (let [resp (config-tool/handle-set {:key "memory-search.query-template" :value ":nope"})]
      (is (:isError resp))
      (is (str/includes? (:text resp) "unknown query template"))
      (is (= :raw (config/get-memory-search-template))))
    (is (not (:isError (config-tool/handle-set {:key "memory-search.query-template"
                                                :value ":qwen3-retrieval-v1"}))))
    (is (= :qwen3-retrieval-v1 (config/get-memory-search-template)))))

(deftest a-reload-re-wires-nothing-for-the-switch
  (is (= [] (config-reload/plan {} {:memory-search {:query-template :qwen3-retrieval-v1}}))))

(deftest hide-superseded-is-on-only-when-it-is-true
  (letfn [(hide? [cfg] (binding [config/*config-source* (source/static-source cfg)]
                         (config/hide-superseded?)))]
    (doseq [cfg [{} merge/default-config {:memory-search nil} {:memory-search {}}
                 {:memory-search {:hide-superseded nil}} {:memory-search {:hide-superseded false}}
                 {:memory-search {:hide-superseded "true"}}
                 {:memory-search {:hide-superseded true :query-templat :raw}}]]
      (is (false? (hide? cfg)) (pr-str (:memory-search cfg))))
    (is (true? (hide? {:memory-search {:hide-superseded true}})))
    (is (true? (hide? {:memory-search {:hide-superseded true :query-template :qwen3-retrieval-v1}})))))

(deftest hide-superseded-is-set-by-the-config-command
  (binding [config/*config-source* (source/atom-source (atom {}) {})]
    (let [put!  (fn [v] (config-tool/handle-set {:key "memory-search.hide-superseded" :value v}))
          resp  (put! "yes")]
      (is (:isError resp))
      (is (str/includes? (:text resp) "hide-superseded"))
      (is (false? (config/hide-superseded?)))
      (is (not (:isError (put! "true"))))
      (is (true? (config/hide-superseded?)))
      (is (not (:isError (put! "false"))))
      (is (false? (config/hide-superseded?))))))
