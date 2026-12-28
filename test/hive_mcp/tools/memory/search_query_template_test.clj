(ns hive-mcp.tools.memory.search-query-template-test
  "The configured query template reaches the store from the `memory search`
   command and from no other search: what the store is asked, per caller, with
   the switch absent, :raw and on."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.agent.hints :as hints]
            [hive-mcp.config.core :as config]
            [hive-mcp.config.source :as source]
            [hive-mcp.events.core :as ev]
            [hive-mcp.events.handlers.memory-read :as memory-read]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.test-support.registry-isolation :as isolation]
            [hive-mcp.tools.consolidated.memory :as memory-tool]
            [hive-mcp.tools.memory.search :as search]
            [hive-mcp.vectordb.facade :as facade]
            [hive-mcp.embeddings.query :as query]
            [taoensso.timbre :as log]
            [clojure.string :as str]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defrecord RecordingStore [asked rows]
  mem-proto/IMemoryStore
  (connect! [_ _])
  (disconnect! [_])
  (connected? [_] true)
  (health-check [_] {:healthy? true})
  (add-entry! [_ _])
  (get-entry [_ _])
  (update-entry! [_ _ _])
  (delete-entry! [_ _])
  (query-entries [_ _] [])
  (search-similar [_ q opts] (swap! asked conj [q opts]) rows)
  (supports-semantic-search? [_] true)
  (cleanup-expired! [_])
  (entries-expiring-soon [_ _ _])
  (find-duplicate [_ _ _ _])
  (store-status [_] {:ok true})
  (reset-store! [_]))

(def ^:private one-row
  [{:id "n-1" :type "note" :tags [] :content "hello" :distance 0.1 :project-id "p"}])

(def ^:private states
  {:absent {}
   :raw    {:memory-search {:query-template :raw}}
   :on     {:memory-search {:query-template :qwen3-retrieval-v1}}})

(defn- asked
  "Every [query opts] the :default store saw while F ran under STATE."
  ([state f] (asked state one-row f))
  ([state rows f]
   (let [seen (atom [])]
     (isolation/with-restored-store-registry
       (fn []
         (mem-proto/register-store! :default (->RecordingStore seen rows))
         (binding [config/*config-source* (source/static-source (get states state))]
           (f))))
     @seen)))

(def ^:private params {:query "milvus timeout" :limit 5 :scope "all" :directory "/tmp"})

(defn- memory-search [] ((:search memory-tool/handlers) params))

(def ^:private opts-today
  {:limit 10 :type nil :project-ids nil :exclude-tags ["carto" "ingestion-chunk"]})

(deftest switch-off-asks-the-store-exactly-what-it-is-asked-today
  (doseq [state [:absent :raw]]
    (is (= [["milvus timeout" opts-today]] (asked state memory-search)) (str state))
    (testing "the retry without excludes too"
      (is (= [["milvus timeout" opts-today]
              ["milvus timeout" (dissoc opts-today :exclude-tags)]]
             (asked state [] memory-search))))))

(deftest switch-on-names-the-template-and-leaves-the-query-alone
  (is (= [["milvus timeout" (assoc opts-today :query-template :qwen3-retrieval-v1)]]
         (asked :on memory-search)))
  (testing "on the retry without excludes too"
    (is (= [:qwen3-retrieval-v1 :qwen3-retrieval-v1]
           (mapv (comp :query-template second) (asked :on [] memory-search)))))
  (testing "through the event handler as well as the direct call"
    (ev/with-clean-registry
      (memory-read/register-handlers!)
      (is (= [:qwen3-retrieval-v1]
             (mapv (comp :query-template second) (asked :on memory-search)))))))

(deftest the-answer-echoes-the-query-of-the-caller
  (let [text (atom nil)]
    (asked :on #(reset! text (:text (memory-search))))
    (is (= "milvus timeout" (:query (json/read-str @text :key-fn keyword))))))

(deftest a-store-that-ignores-the-template-is-logged-and-the-answer-is-unchanged
  (let [noted  @#'query/noted
        saved  @noted
        lines  (atom [])
        answer (fn [state] (let [r (atom nil)] (asked state #(reset! r (memory-search))) @r))]
    (try
      (reset! noted #{})
      (log/with-merged-config
        {:min-level :warn
         :appenders {:println {:enabled? false}
                     :spit    {:enabled? false}
                     ::seen   {:enabled? true
                               :fn (fn [{:keys [level msg_ ?ns-str]}]
                                     (when (= "hive-mcp.embeddings.query" ?ns-str)
                                       (swap! lines conj [level (force msg_)])))}}}
        (is (= (answer :absent) (answer :raw)))
        (is (= [] @lines) "off: nothing to say")
        (is (= (answer :absent) (answer :on) (answer :on)) "no new field in the answer"))
      (is (= [:warn] (mapv first @lines)))
      (is (str/includes? (second (first @lines)) "ignores :query-template"))
      (finally (reset! noted saved)))))

(deftest every-other-search-stays-raw-with-the-switch-on
  (doseq [[caller f] {"the handler kanban get and hive-knowledge call" #(search/handle-search-semantic params)
                      "agent hints"                                   #(hints/execute-hint-queries ["milvus timeout"])
                      "the vectordb facade"                           #(facade/search-similar "milvus timeout" :limit 5)}]
    (testing caller
      (let [on (asked :on f)]
        (is (seq on))
        (is (= (asked :absent f) on))
        (is (not-any? #(contains? (second %) :query-template) on))))))
