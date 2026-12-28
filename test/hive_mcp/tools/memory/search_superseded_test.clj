(ns hive-mcp.tools.memory.search-superseded-test
  "memory-search.hide-superseded through the `memory search` command: a store
   that ranks a list, an in-memory graph, and what the caller is answered."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.config.core :as config]
            [hive-mcp.config.source :as source]
            [hive-mcp.knowledge-graph.edges :as edges]
            [hive-mcp.knowledge-graph.store.harness :as harness]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.test-support.registry-isolation :as isolation]
            [hive-mcp.tools.consolidated.memory :as memory-tool]
            [hive-mcp.tools.memory.search :as search]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; A search records co-access on a future that outlives it and would write into
;; the graph of the next test.
(use-fixtures :once (fn [f] (with-redefs [edges/record-co-access! (constantly nil)] (f))))

(defrecord RankedStore [rows searches gets get-entries-fn]
  mem-proto/IMemoryStore
  (connect! [_ _])
  (disconnect! [_])
  (connected? [_] true)
  (health-check [_] {:healthy? true})
  (add-entry! [_ _])
  (get-entry [_ id] (first (filter #(= id (:id %)) rows)))
  (update-entry! [_ _ _])
  (delete-entry! [_ _])
  (query-entries [_ _] rows)
  (search-similar [_ _ {:keys [limit project-ids] :as opts}]
    (swap! searches conj opts)
    (into [] (comp (remove :unranked)
                   (filter #(or (nil? project-ids) (some #{(:project-id %)} project-ids)))
                   (take limit))
          rows))
  (supports-semantic-search? [_] true)
  (cleanup-expired! [_])
  (entries-expiring-soon [_ _ _])
  (find-duplicate [_ _ _ _])
  (store-status [_] {:ok true})
  (reset-store! [_])
  mem-proto/IMemoryStoreBatch
  (get-entries [_ ids]
    (swap! gets conj (vec ids))
    (get-entries-fn rows ids)))

(defn- by-ids [rows ids] (filterv #(some #{(:id %)} ids) rows))

(defn- row [i id & {:as more}]
  (merge {:id id :type "note" :tags [] :content (str "text of " id) :project-id "p"
          :distance (/ (inc i) 1000.0)}
         more))

(defn- rows [& ids] (vec (map-indexed row ids)))

(def ^:private on {:memory-search {:hide-superseded true}})

(defn- ask
  "Search ROWS with the supersedes EDGES ([new old] ..) in the graph.
   -> {:answer :ids :searches :gets}"
  [{:keys [rows edges config params get-entries-fn command]
    :or   {config on get-entries-fn by-ids}}]
  (let [searches (atom []) gets (atom []) answer (atom nil)]
    (harness/global-datascript-store-fixture
     (fn []
       (doseq [[new old] edges]
         (edges/add-edge! {:from new :to old :relation :supersedes :scope "p" :confidence 1.0}))
       (isolation/with-restored-store-registry
         (fn []
           (mem-proto/register-store! :default (->RankedStore rows searches gets get-entries-fn))
           (binding [config/*config-source* (source/static-source config)]
             (let [response ((or command (:search memory-tool/handlers))
                             (merge {:query "q" :limit 2 :scope "all" :directory "/tmp"} params))]
               (is (not (:isError response)) (:text response))
               (reset! answer (json/read-str (:text response) :key-fn keyword)))))))
     :sync-writes? true)
    {:answer @answer :ids (mapv :id (:results @answer)) :searches @searches :gets @gets}))

(deftest off-is-what-it-was
  (doseq [config [{} {:memory-search {:hide-superseded false}} {:memory-search {}}]]
    (let [{:keys [ids answer searches gets]} (ask {:rows (rows "old" "new" "x") :edges [["new" "old"]]
                                                   :config config :params {:include_superseded true}})]
      (is (= ["old" "new"] ids))
      (is (not (contains? answer :superseded)))
      (is (= [4] (mapv :limit searches)))
      (is (= [] gets)))))

(deftest the-old-entry-is-left-out-and-the-limit-is-filled
  (let [{:keys [ids answer searches gets]} (ask {:rows (rows "old" "new" "x" "y") :edges [["new" "old"]]})]
    (is (= ["new" "x"] ids))
    (is (= 2 (:count answer)))
    (is (= {:status "filtered" :left-out 1} (:superseded answer)))
    (is (= [4] (mapv :limit searches)) "no extra store search")
    (is (= [] gets) "the newer entry was among the hits"))
  (testing "nothing superseded"
    (is (= {:status "filtered" :left-out 0}
           (get-in (ask {:rows (rows "a" "b")}) [:answer :superseded])))))

(deftest the-caller-can-bring-them-back
  (doseq [yes [true "true"]]
    (let [{:keys [ids answer]} (ask {:rows (rows "old" "new" "x") :edges [["new" "old"]]
                                     :params {:include_superseded yes}})]
      (is (= ["old" "new"] ids))
      (is (= {:status "included"} (:superseded answer)))))
  (is (= ["new" "x"] (:ids (ask {:rows (rows "old" "new" "x") :edges [["new" "old"]]
                                 :params {:include_superseded false}})))))

(deftest only-a-live-and-visible-newer-entry-hides
  (testing "outside the hits: read once, for all of them, and named in the answer"
    (let [{:keys [ids gets answer]} (ask {:rows (conj (rows "o1" "o2" "x" "y") (row 8 "n1" :unranked true) (row 9 "n2" :unranked true))
                                   :edges [["n1" "o1"] ["n2" "o2"]]})]
      (is (= ["x" "y"] ids))
      (is (= [#{"n1" "n2"}] (mapv set gets)))
      (is (= {:status "filtered" :left-out 2
              :newer-not-shown [{:id "n1" :replaces "o1"} {:id "n2" :replaces "o2"}]}
             (:superseded answer)))))
  (testing "ranked, but below the limit"
    (is (= [{:id "new" :replaces "old"}]
           (get-in (ask {:rows (rows "old" "x" "y" "new") :edges [["new" "old"]]})
                   [:answer :superseded :newer-not-shown]))))
  (testing "deleted, expired, out of scope"
    (is (= ["old" "x"] (:ids (ask {:rows (rows "old" "x" "y") :edges [["gone" "old"]]}))))
    (is (= ["old" "x"] (:ids (ask {:rows (conj (rows "old" "x")
                                               (row 9 "new" :unranked true :expires "2020-01-01T00:00:00Z"))
                                   :edges [["new" "old"]]}))))
    (is (= ["old" "x"] (:ids (ask {:rows (conj (rows "old" "x") (row 9 "new" :project-id "q"))
                                   :edges [["new" "old"]]
                                   :params {:scope "p"}}))))))

(deftest a-cycle-is-shown-and-reported
  (let [{:keys [ids answer]} (ask {:rows (rows "a" "b" "x") :edges [["a" "b"] ["b" "a"]]})]
    (is (= ["a" "b"] ids))
    (is (= {:status "filtered" :left-out 0 :cycles [["a" "b"]]} (:superseded answer)))))

(deftest a-window-full-of-superseded-entries-is-widened
  (let [olds (mapv #(str "o" %) (range 6))]
    (let [{:keys [ids answer searches]} (ask {:rows (apply rows (concat olds ["new" "x"]))
                                              :edges (map #(vector "new" %) olds)})]
      (is (= ["new" "x"] ids))
      (is (= [4 16] (mapv :limit searches)))
      (is (= {:status "filtered" :left-out 6} (:superseded answer))))
    (testing "a bounded number of times, and the answer says it is short"
      (let [many (mapv #(str "m" %) (range 300))
            {:keys [ids answer searches]} (ask {:rows (apply rows (concat many ["new"]))
                                                :edges (map #(vector "new" %) many)})]
        (is (= [] ids))
        (is (= [4 16 64] (mapv :limit searches)))
        (is (= 64 (get-in answer [:superseded :left-out])))
        (is (= [{:id "new" :replaces "m0"}] (get-in answer [:superseded :newer-not-shown]))
            "once, however many it replaces")
        (is (re-find #"fewer than 2 results" (first (get-in answer [:superseded :warnings]))))))))

(deftest a-graph-that-does-not-answer-does-not-fail-the-search
  (doseq [[why newer-of] {"throws" (fn [_ _] (throw (ex-info "graph is down" {})))
                          "hangs"  (fn [_ _] (Thread/sleep 5000) {})}]
    (testing why
      (binding [search/*timeout-budgets* (assoc search/*timeout-budgets* :superseded 200)]
        (with-redefs [edges/batch-get-sources newer-of]
          (let [{:keys [ids answer]} (ask {:rows (rows "old" "new" "x") :edges [["new" "old"]]})]
            (is (= ["old" "new"] ids))
            (is (= "unavailable" (get-in answer [:superseded :status])))
            (is (= 1 (count (get-in answer [:superseded :warnings]))))))))))

(deftest a-store-that-cannot-confirm-the-newer-entry-says-so
  (let [{:keys [ids answer]} (ask {:rows (rows "old" "x") :edges [["new" "old"]]
                                   :get-entries-fn (fn [_ _] {:error :milvus/read-incomplete :failed [] :partial []})})]
    (is (= ["old" "x"] ids))
    (is (= "filtered" (get-in answer [:superseded :status])))
    (is (re-find #"could not read every newer entry" (first (get-in answer [:superseded :warnings]))))))

(deftest required-tags-still-apply
  (let [tagged (fn [i id] (row i id :tags ["t"]))]
    (is (= ["new" "x"]
           (:ids (ask {:rows [(tagged 0 "old") (row 1 "no-tag") (tagged 2 "new") (tagged 3 "x")]
                       :edges [["new" "old"]] :params {:tags ["t"]}}))))))

(deftest no-other-read-changes
  (let [base {:rows (rows "old" "new" "x") :edges [["new" "old"]]}]
    (is (= ["old" "new"] (:ids (ask (assoc base :command search/handle-search-semantic))))
        "a direct caller of the handler")
    (is (= "old" (:id (:answer (ask (assoc base :command (:get memory-tool/handlers) :params {:id "old"})))))
        "memory get by id")))
