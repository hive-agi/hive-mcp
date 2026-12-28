(ns hive-mcp.embeddings.query-test
  "The query template of memory search, below the store: what text reaches the
   embedding provider, which space the vectors are said to live in, and what
   the vector cache answers, with the switch absent, :raw and on."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.config.core :as config]
            [hive-mcp.config.source :as source]
            [hive-mcp.embeddings.active :as active]
            [hive-mcp.embeddings.cache :as cache]
            [hive-mcp.embeddings.config :as emb-config]
            [hive-mcp.embeddings.protocol :as proto]
            [hive-mcp.embeddings.query :as query]
            [hive-mcp.embeddings.registry :as registry]
            [hive-mcp.embeddings.resilient :as resilient]
            [hive-mcp.embeddings.role :as role]
            [hive-mcp.embeddings.service :as service]
            [hive-mcp.embeddings.space :as space]
            [hive-mcp.config.schema :as schema]
            [taoensso.timbre :as log]
            [clojure.string :as str]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private sent
  "[model text] of every text that reached a provider, in order."
  (atom []))

(defrecord RecordingProvider [model dim]
  proto/EmbeddingProvider
  (embed-text [_ text]
    (swap! sent conj [model text])
    (vec (repeat dim (double (count text)))))
  (embed-batch [this texts] (mapv #(proto/embed-text this %) texts))
  (embedding-dimension [_] dim))

(def ^:private qwen-coll "hive_mcp_memory_2560d")
(def ^:private nomic-coll "hive_mcp_memory")

(def ^:private base-config
  {:embedder {:default   :qwen
              :routes    {}
              :providers {:qwen  {:impl :ollama :model "qwen3-embedding:4b"
                                  :dimension 2560 :max-tokens 8192}
                          :nomic {:impl :ollama :model "nomic-embed-text"
                                  :dimension 768 :max-tokens 2048}}}})

(def ^:private switch-states
  {:absent base-config
   :raw    (assoc base-config :memory-search {:query-template :raw})
   :on     (assoc base-config :memory-search {:query-template :qwen3-retrieval-v1})})

(defn- with-switch [state f]
  (binding [config/*config-source* (source/static-source (get switch-states state))]
    (f)))

(use-fixtures :each
  (fn [t]
    (reset! sent [])
    (cache/clear!)
    (service/reset-service!)
    (active/reset-embedding-provider!)
    (service/set-digest-resolver! (constantly "sha256:aaa"))
    (registry/register-factory! :ollama (fn [cfg] (->RecordingProvider (:model cfg) (:dimension cfg))))
    (try (t)
         (finally
           (cache/clear!)
           (service/reset-service!)
           (active/reset-embedding-provider!)
           (service/set-digest-resolver! (constantly nil))
           (registry/init!)))))

(defn- embedded
  "The texts the provider saw for one query of COLL under STATE, with the
   template the config names."
  [state coll text]
  (reset! sent [])
  (cache/clear!)
  (with-switch state
    #(query/embed-query-for-collection coll (config/get-memory-search-template) text))
  (mapv second @sent))

(def ^:private odd-texts
  ["milvus timeout" "" " leading and trailing " "ação 漢字 🐝" "a\nb\tc" "Instruct: x\nQuery: y"])

(deftest switch-off-sends-the-query-byte-for-byte
  (doseq [state [:absent :raw], text odd-texts]
    (is (= [text] (embedded state qwen-coll text)) (str state " " (pr-str text)))))

(deftest switch-on-shapes-the-query-with-the-one-template
  (doseq [text odd-texts]
    (is (= [(role/shape-query :qwen3-retrieval-v1 text)] (embedded :on qwen-coll text)))
    (is (not= [text] (embedded :on qwen-coll text)))))

(deftest a-model-the-template-was-not-made-for-stays-raw
  (testing "resolved by the collection's dimension"
    (is (= ["q"] (embedded :on nomic-coll "q"))))
  (testing "resolved by the collection's own config"
    (service/configure-collection! "c-nomic" (emb-config/->EmbeddingConfig :ollama "nomic-embed-text" 768 {}))
    (service/configure-collection! "c-qwen" (emb-config/->EmbeddingConfig :ollama "qwen3-embedding:8b" 4096 {}))
    (is (= ["q"] (embedded :on "c-nomic" "q")))
    (is (= [(role/shape-query :qwen3-retrieval-v1 "q")] (embedded :on "c-qwen" "q"))))
  (testing "a global provider set without a spec names no model"
    (active/set-embedding-provider! (->RecordingProvider "unnamed" 4))
    (is (= ["q"] (embedded :on "elsewhere" "q")))))

(deftest template-for-model-arms
  (doseq [m ["qwen3-embedding:4b" "qwen/qwen3-embedding-8b" "text-embedding-qwen3-8b" "Qwen/Qwen3-Embedding-8B"]]
    (is (= :qwen3-retrieval-v1 (role/template-for-model :qwen3-retrieval-v1 m)) m)
    (is (= :raw (role/template-for-model nil m)) m)
    (is (= :raw (role/template-for-model :raw m)) m))
  (doseq [m [nil "" "nomic-embed-text" "qwen3:8b" "qwen2.5-embed" "text-embedding-3-large"]]
    (is (= :raw (role/template-for-model :qwen3-retrieval-v1 m)) (pr-str m)))
  (testing "an unknown template fails closed, whatever the model"
    (is (thrown? clojure.lang.ExceptionInfo (role/template-for-model :nope "qwen3-embedding:4b")))
    (is (thrown? clojure.lang.ExceptionInfo (role/template-for-model :nope nil))))
  (testing "every template the config accepts is one shape-query knows"
    (doseq [t (keys role/query-templates)]
      (is (string? (role/shape-query t "x"))))))

(deftest the-config-accepts-exactly-the-templates-role-knows
  (is (= (set schema/memory-search-templates) (set (keys role/query-templates)))))

(deftest documents-are-embedded-byte-for-byte-with-the-switch-on-and-off
  (let [doc "Type: note\nContent: the stored text"
        written (fn [state]
                  (reset! sent [])
                  (cache/clear!)
                  (with-switch state
                    (fn []
                      (let [chain (service/resolve-provider-chain-for-type+size "note" doc)
                            e     (resilient/resilient-embedder chain)]
                        (active/embed-text e doc)
                        (active/embed-batch e [doc doc])
                        (service/embed-for-collection qwen-coll doc)
                        (service/embed-batch-for-collection qwen-coll [doc]))))
                  @sent)]
    (is (= (written :absent) (written :raw) (written :on)))
    (is (= #{["qwen3-embedding:4b" doc]} (set (written :on))))))

(deftest a-cached-query-vector-never-answers-for-another-template
  (let [ask (fn [state] (with-switch state
                          #(query/embed-query-for-collection
                            qwen-coll (config/get-memory-search-template) "q")))
        raw (ask :absent)
        on  (ask :on)]
    (is (not= raw on))
    (is (= 2 (count @sent)) "the second template missed the cache")
    (is (= raw (ask :raw)))
    (is (= on (ask :on)))
    (is (= 2 (count @sent)) "and each template hits its own vector")))

(defn- logged
  "[level line] of every log line of the query namespace while F runs, with
   nothing noted before it."
  [f]
  (let [lines (atom [])
        noted @#'query/noted
        saved @noted]
    (reset! noted #{})
    (try
      (log/with-merged-config
        {:min-level :info
         :appenders {:println {:enabled? false}
                     :spit    {:enabled? false}
                     ::seen   {:enabled? true
                               :fn (fn [{:keys [level msg_ ?ns-str]}]
                                     (when (= "hive-mcp.embeddings.query" ?ns-str)
                                       (swap! lines conj [level (force msg_)])))}}}
        (f))
      @lines
      (finally (reset! noted saved)))))

(deftest the-template-used-is-logged-once-per-collection
  (let [ask   (fn [state coll] (with-switch state
                                 #(query/embed-query-for-collection
                                   coll (config/get-memory-search-template) "q")))
        says? (fn [line & parts] (every? #(str/includes? line %) parts))]
    (testing "applied: info, naming the template, the collection and the model"
      (let [[[level line] & more] (logged #(dotimes [_ 3] (ask :on qwen-coll)))]
        (is (= :info level))
        (is (says? line ":qwen3-retrieval-v1" qwen-coll "qwen3-embedding:4b"))
        (is (empty? more))))
    (testing "another model: warn"
      (let [[[level line] & more] (logged #(dotimes [_ 3] (ask :on nomic-coll)))]
        (is (= :warn level))
        (is (says? line "NOT applied" ":raw" nomic-coll "nomic-embed-text"))
        (is (empty? more))))
    (testing "a model nobody can name: warn"
      (active/set-embedding-provider! (->RecordingProvider "unnamed" 4))
      (let [[[level line]] (logged #(ask :on "elsewhere"))]
        (is (= :warn level))
        (is (says? line "NOT applied" "elsewhere" "unknown"))))
    (testing "each collection has its own line"
      (is (= [:info :warn] (mapv first (logged #(do (ask :on qwen-coll) (ask :on nomic-coll)))))))
    (testing "the switch off logs nothing"
      (is (= [] (logged #(do (ask :absent qwen-coll) (ask :raw nomic-coll))))))))

(deftest a-store-that-never-asks-for-the-template-is-logged-once
  (let [[[level line] & more] (logged #(dotimes [_ 3] (query/note-unasked! :qwen3-retrieval-v1)))]
    (is (= :warn level))
    (is (str/includes? line "NOT applied"))
    (is (str/includes? line ":query-template"))
    (is (empty? more)))
  (testing "silent when a collection was resolved, applied or not"
    (doseq [coll [qwen-coll nomic-coll]]
      (is (= 1 (count (logged (fn []
                                (with-switch :on
                                  #(query/embed-query-for-collection coll :qwen3-retrieval-v1 "q"))
                                (query/note-unasked! :qwen3-retrieval-v1)))))))))

;; -----------------------------------------------------------------------------
;; The space of the stored vectors
;; -----------------------------------------------------------------------------

(def ^:private stamp-before-the-switch
  "The stamp a 2560-d collection was given before the switch existed."
  (space/space->metadata
   {:provider :ollama :model "qwen3-embedding:4b" :digest "sha256:aaa"
    :dimension 2560 :query-template-rev "raw" :doc-serializer-rev "memory-to-document/1"}))

(defn- space-now [cfg]
  (binding [config/*config-source* (source/static-source cfg)]
    (service/space-for-resolved {:provider-key :qwen :dimension 2560})))

(deftest a-collection-stamped-before-the-switch-is-admitted-on-and-off
  (doseq [[state cfg] (assoc switch-states
                             :legacy-key (assoc base-config :embeddings {:query-template :qwen3-retrieval-v1}))]
    (testing (str state)
      (let [s (space-now cfg)]
        (is (= (:embed-space-id stamp-before-the-switch) (space/space-id s)))
        (is (= :stamped (:verdict (space/admit qwen-coll s stamp-before-the-switch))))))))
