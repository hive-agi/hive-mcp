(ns hive-mcp.tools.memory.entry-writes-test
  "Every tool that writes an entry back holds the entry's lock and announces
   the write, so no writer loses another's change and no cached catchup block
   outlives a decision."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.crystal.core :as crystal]
            [hive-mcp.events.write-events :as write-events]
            [hive-mcp.knowledge-graph.edges :as kg-edges]
            [hive-mcp.protocols.memory :as proto]
            [hive-mcp.test-support.registry-isolation :as isolation]
            [hive-mcp.tools.catchup.block-cache :as block-cache]
            [hive-mcp.tools.memory.analytics :as analytics]
            [hive-mcp.tools.memory.core :as core]
            [hive-mcp.tools.memory.crud.edit :as edit]
            [hive-mcp.tools.memory.crud.retrieve :as retrieve]
            [hive-mcp.tools.memory.crud.write :as write]
            [hive-mcp.tools.memory.lifecycle :as lifecycle]
            [hive-mcp.tools.memory.promotion :as promotion]
            [hive-mcp.tools.memory.review :as review]
            [clojure.string :as str]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- whole-row-store
  "A store over the atom `state` that writes like a vector store: it reads the
   row, takes `pause-ms`, and puts the whole merged row back."
  [state pause-ms]
  (reify proto/IMemoryStore
    (connect! [_ _] {:success? true})
    (disconnect! [_] nil)
    (connected? [_] true)
    (health-check [_] {:healthy? true})
    (add-entry! [_ entry] (:id entry))
    (get-entry [_ id] (when (= id (:id @state)) @state))
    (update-entry! [_ _ updates]
      (let [row @state]
        (when (pos? pause-ms) (Thread/sleep (long pause-ms)))
        (reset! state (merge row updates))))
    (delete-entry! [_ _] nil)
    (query-entries [_ _] [])
    (search-similar [_ _ _] [])
    (supports-semantic-search? [_] false)
    (cleanup-expired! [_] {:cleaned 0})
    (entries-expiring-soon [_ _ _] [])
    (find-duplicate [_ _ _ _] nil)
    (store-status [_] {})
    (reset-store! [_] nil)))

(defn- entry []
  {:id "e1" :type "principle" :content "body" :duration "short"
   :tags ["emerged" "emerged-pending"] :project-id "p"})

(defn- with-entry-store
  "Run (f state) with `whole-row-store` over a fresh `entry` as the store."
  [pause-ms f]
  (let [state (atom (entry))]
    (isolation/with-restored-store-registry
      (fn []
        (proto/set-store! (whole-row-store state pause-ms))
        (f state)))))

(defn- announced
  "The writes announced while `f` runs."
  [f]
  (let [seen (atom [])]
    (write-events/register-listener! ::seen #(swap! seen conj %))
    (try (f) @seen
         (finally (write-events/unregister-listener! ::seen)))))

(deftest writers-of-one-entry-never-lose-a-change
  (with-entry-store 2
    (fn [state]
      (let [new-tags (mapv #(str "t" %) (range 8))
            calls    (concat
                      (map (fn [t] #(retrieve/handle-update-tags {:id "e1" :add_tags [t]})) new-tags)
                      (repeat 8 #(analytics/handle-feedback {:id "e1" :feedback "helpful"}))
                      (repeat 4 #(analytics/handle-log-access {:id "e1"}))
                      (repeat 2 #(lifecycle/handle-promote {:id "e1"}))
                      [#(edit/handle-edit {:id "e1" :find "body" :replace "text"})])
            running  (doall (map (fn [f] (future (f))) (shuffle calls)))]
        (run! #(is (not= ::late (deref % 20000 ::late))) running)
        (is (= (into #{"emerged" "emerged-pending"} new-tags) (set (:tags @state))))
        (is (= 8 (:helpful-count @state)))
        (is (= 4 (:access-count @state)))
        (is (= "long" (:duration @state)))
        (is (= "text" (:content @state)))))))

(deftest every-write-back-is-announced
  (doseq [[label f fields]
          [["tags" #(retrieve/handle-update-tags {:id "e1" :add_tags ["x"]}) [:tags]]
           ["promote" #(lifecycle/handle-promote {:id "e1"}) [:duration :expires]]
           ["demote" #(lifecycle/handle-demote {:id "e1"}) [:duration :expires]]
           ["duration" #(lifecycle/handle-set-duration {:id "e1" :duration "long"}) [:duration :expires]]
           ["tier promotion" #(promotion/promote-entry-by-tiers! (entry) 1) [:duration :expires]]]]
    (testing label
      (with-entry-store 0
        (fn [_]
          (let [[write & more] (announced f)]
            (is (nil? more))
            (is (= {:op :updated :id "e1" :memory-type "principle" :project-id "p"}
                   (select-keys write [:op :id :memory-type :project-id])))
            (is (= (set fields) (set (:fields write))))))))))

(defn- with-stale-scan
  "`store`, whose scan still answers `row` as it was before."
  [store row]
  (reify proto/IMemoryStore
    (connected? [_] true)
    (get-entry [_ id] (proto/get-entry store id))
    (update-entry! [_ id updates] (proto/update-entry! store id updates))
    (query-entries [_ _] [row])))

(deftest a-tier-promotion-counts-from-the-duration-the-entry-has-now
  (with-redefs [crystal/scope-eligible? (constantly true)
                crystal/scope-tiers     (constantly 1)]
    (doseq [[label promote!] [["cycle" #(promotion/run-xpoll-cycle! {})]
                              ["tool" #(promotion/handle-xpoll-promote {})]]]
      (testing label
        (with-entry-store 0
          (fn [state]
            (proto/set-store! (with-stale-scan (proto/get-store) @state))
            (lifecycle/handle-set-duration {:id "e1" :duration "long"})
            (promote!)
            (is (= "permanent" (:duration @state))
                "raised from long, not from the short the scan saw")))))))

(deftest a-write-that-changes-nothing-is-not-announced
  (with-entry-store 0
    (fn [state]
      (swap! state assoc :duration "permanent")
      (is (= [] (announced #(lifecycle/handle-promote {:id "e1"}))))
      (is (= [] (announced #(retrieve/handle-update-tags {:id "e1"}))))
      (is (= [] (announced #(lifecycle/handle-set-duration {:id "absent" :duration "long"})))))))

(def ^:private outage
  "What a store answers when it could not do what it was asked."
  {:success? false :errors ["connection refused"]})

(defn- refusing-store
  "A store that reads `row` under every id, answers `answer` to every write,
   and counts the writes and deletes it is sent in the atom `asked`."
  [row answer asked]
  (reify proto/IMemoryStore
    (connected? [_] true)
    (get-entry [_ _] row)
    (find-duplicate [_ _ _ _] row)
    (update-entry! [_ _ _] (swap! asked inc) answer)
    (delete-entry! [_ _] (swap! asked inc) answer)))

(defn- with-refusing-store
  "Run (f asked) with `refusing-store` as the store."
  [row answer f]
  (isolation/with-restored-store-registry
    (fn []
      (let [asked (atom 0)]
        (proto/set-store! (refusing-store row answer asked))
        (f asked)))))

(deftest an-entry-the-store-could-not-read-is-left-alone
  (doseq [[label f] [["tags" #(retrieve/handle-update-tags {:id "e1" :add_tags ["x"]})]
                     ["promote" #(lifecycle/handle-promote {:id "e1"})]
                     ["demote" #(lifecycle/handle-demote {:id "e1"})]
                     ["duration" #(lifecycle/handle-set-duration {:id "e1" :duration "long"})]
                     ["expire" #(lifecycle/handle-expire {:id "e1"})]
                     ["access" #(analytics/handle-log-access {:id "e1"})]
                     ["feedback" #(analytics/handle-feedback {:id "e1" :feedback "helpful"})]
                     ["ratio" #(analytics/handle-helpfulness-ratio {:id "e1"})]
                     ["review" #(review/handle-review {:id "e1" :verdict "approve"})]]]
    (testing label
      (with-refusing-store outage outage
        (fn [asked]
          (let [answer (atom nil)
                seen   (announced #(reset! answer (f)))]
            (is (:isError @answer))
            (is (str/includes? (str (:text @answer)) "FAILED (connection refused)"))
            (is (= [] seen))
            (is (zero? @asked) "nothing is written or deleted")))))))

(deftest a-write-the-store-refused-is-answered-and-not-announced
  (doseq [[why refusal said] [["a failure" outage "connection refused"]
                              ["an error Result" {:error :store/down :message "store is down"} "store is down"]
                              ["the entry is gone" nil "Entry not found"]]
          [label f text] [["tags" #(retrieve/handle-update-tags {:id "e1" :add_tags ["x"]})
                           #(when (:isError %) (:text %))]
                          ["duration" #(lifecycle/handle-set-duration {:id "e1" :duration "long"})
                           #(when (:isError %) (:text %))]
                          ["access" #(analytics/handle-log-access {:id "e1"})
                           #(when (:isError %) (:text %))]
                          ["feedback" #(analytics/handle-feedback {:id "e1" :feedback "helpful"})
                           #(when (:isError %) (:text %))]
                          ["add of a known content" #(write/handle-add {:type "note" :content "body"})
                           #(when (:isError %) (:text %))]
                          ["tier promotion" #(promotion/promote-entry-by-tiers! (entry) 1)
                           #(when (false? (:promoted %)) (:error %))]]]
    (testing (str label ", " why)
      (with-refusing-store (entry) refusal
        (fn [asked]
          (let [answer (atom nil)
                seen   (announced #(reset! answer (f)))]
            (is (= 1 @asked))
            (is (str/includes? (str (text @answer)) said))
            (is (= [] seen))))))))

(deftest an-entry-the-store-did-not-delete-keeps-its-edges
  (let [cleaned (atom [])]
    (with-redefs [kg-edges/remove-edges-for-node! (fn [id] (swap! cleaned conj id) 1)]
      (with-refusing-store (entry) outage
        (fn [asked]
          (let [answer (atom nil)
                seen   (announced #(reset! answer (lifecycle/handle-expire {:id "e1"})))]
            (is (= 1 @asked))
            (is (:isError @answer))
            (is (str/includes? (:text @answer) "Deletion of e1 not confirmed"))
            (is (str/includes? (:text @answer) "connection refused"))
            (is (= [] seen))
            (is (= [] @cleaned)))))
      (with-refusing-store (entry) true
        (fn [_]
          (is (= [:deleted] (map :op (announced #(lifecycle/handle-expire {:id "e1"})))))
          (is (= ["e1"] @cleaned)))))))

(defn- deleting-store
  "A store that reads the entry in the atom `state`, drops it on a delete, and
   then answers what the function `answer` does."
  [state answer]
  (reify proto/IMemoryStore
    (connected? [_] true)
    (get-entry [_ _] @state)
    (delete-entry! [_ _] (reset! state nil) (answer))))

(defn- expire-with
  "The answer of `memory expire` over a `deleting-store`, read as JSON, and the
   writes it announced."
  [answer]
  (isolation/with-restored-store-registry
    (fn []
      (proto/set-store! (deleting-store (atom (entry)) answer))
      (let [said (atom nil)
            seen (announced #(reset! said (lifecycle/handle-expire {:id "e1"})))]
        (is (not (:isError @said)))
        [(json/read-str (:text @said) :key-fn keyword) (map :op seen)]))))

(deftest a-deletion-that-landed-is-never-an-error
  (testing "the store's answer was lost, and the entry is gone when read again"
    (with-redefs [kg-edges/remove-edges-for-node! (constantly 2)]
      (is (= [{:expired "e1" :kg_edges_removed 2} [:deleted]]
             (expire-with (constantly outage))
             (expire-with #(throw (ex-info "timed out" {})))))))
  (testing "the graph failed after the entry was deleted"
    (with-redefs [kg-edges/remove-edges-for-node! (fn [_] (throw (ex-info "graph is down" {})))]
      (is (= [{:expired "e1" :kg_edges_removed 0 :kg_edges_error "graph is down"} [:deleted]]
             (expire-with (constantly true)))))))

(deftest a-deletion-that-threw-and-did-not-land-is-not-confirmed
  (let [state (atom (entry))]
    (isolation/with-restored-store-registry
      (fn []
        (proto/set-store! (deleting-store state #(do (reset! state (entry))
                                                     (throw (ex-info "timed out" {})))))
        (let [answer (lifecycle/handle-expire {:id "e1"})]
          (is (:isError answer))
          (is (= "Deletion of e1 not confirmed; store said timed out" (:text answer))))))))

(deftest an-add-whose-duplicate-lookup-failed-stores-and-claims-nothing
  (with-refusing-store outage outage
    (fn [asked]
      (let [answer (atom nil)
            seen   (announced #(reset! answer (write/handle-add {:type "note" :content "body"})))]
        (is (:isError @answer))
        (is (str/includes? (str (:text @answer)) "This add wrote nothing"))
        (is (str/includes? (str (:text @answer)) "connection refused"))
        (is (not (str/includes? (str (:text @answer)) "already stored")))
        (is (= [] seen))
        (is (zero? @asked))))))

(defn- read-as-columns
  "ENTRY as a store with typed columns reads it back: the duration is a
   keyword, a blank expiry is none, and there is no column for the last
   access."
  [entry]
  (some-> entry
          (dissoc :last-accessed)
          (update :duration keyword)
          (update :expires not-empty)))

(defn- late-store
  "`store`, which saves every update and then answers `answer`, like a store
   whose reply was lost. An entry reads back through `read-as-columns`."
  [store answer]
  (reify proto/IMemoryStore
    (connected? [_] true)
    (get-entry [_ id] (read-as-columns (proto/get-entry store id)))
    (find-duplicate [_ _ _ _] (proto/get-entry store "e1"))
    (update-entry! [_ id updates] (proto/update-entry! store id updates) answer)))

(deftest a-write-that-landed-behind-a-failed-answer-is-a-write
  (doseq [[label f] [["tags" #(retrieve/handle-update-tags {:id "e1" :add_tags ["x"]})]
                     ["promote" #(lifecycle/handle-promote {:id "e1"})]
                     ["duration" #(lifecycle/handle-set-duration {:id "e1" :duration "permanent"})]
                     ["access" #(analytics/handle-log-access {:id "e1"})]
                     ["feedback" #(analytics/handle-feedback {:id "e1" :feedback "helpful"})]
                     ["add of a known content" #(write/handle-add {:type "note" :content "body" :tags ["x"]})]]]
    (testing label
      (with-entry-store 0
        (fn [state]
          (let [before @state]
            (proto/set-store! (late-store (proto/get-store) {:error :store/timeout}))
            (is (not (:isError (f))))
            (is (not= before @state))))))))

(deftest a-refusal-names-the-reason-and-never-says-nothing-was-written
  (doseq [[answer text]
          [[{:error :store/timeout} "Tags of e1 not confirmed; store said :store/timeout"]
           [{:error :store/down :message "gone"} "Tags of e1 not confirmed; store said :store/down: gone"]
           [{:error :store/size :detail {:message "too long"}} "Tags of e1 not confirmed; store said :store/size: too long"]
           [outage "Tags of e1 not confirmed; store said connection refused"]
           [nil "Entry not found"]
           [(entry) nil]]]
    (is (= text (core/write-refusal "Tags" "e1" answer)))))

(deftest a-refused-tier-promotion-is-named-in-the-answer
  (with-redefs [crystal/scope-eligible? (constantly true)
                crystal/scope-tiers     (constantly 1)]
    (with-refusing-store (entry) outage
      (fn [_]
        (proto/set-store! (with-stale-scan (proto/get-store) (entry)))
        (let [tool  (json/read-str (:text (promotion/handle-xpoll-promote {})) :key-fn keyword)
              cycle (promotion/run-xpoll-cycle! {})]
          (doseq [answer [tool cycle]]
            (is (zero? (:promoted answer)))
            (is (= [["e1" false]] (map (juxt :id :promoted) (:entries answer))))
            (is (str/includes? (str (:error (first (:entries answer)))) "connection refused"))))))))

(deftest a-removed-tag-is-named
  (doseq [f [#(retrieve/handle-update-tags {:id "e1" :remove_tags ["emerged-pending"]})
             #(edit/handle-edit {:id "e1" :tags ["emerged"]})]]
    (with-entry-store 0
      (fn [_]
        (is (= [{:tags ["emerged"] :tags-removed ["emerged-pending"]}]
               (map #(select-keys % [:tags :tags-removed]) (announced f))))))))

(deftest a-decision-drops-the-cached-block
  (block-cache/reset-cache!)
  (try
    (with-entry-store 0
      (fn [state]
        (let [policy {:fresh-ms 60000 :max-age-ms 600000 :drop-tags #{"emerged-pending"}}
              read!  #(block-cache/cached [:block :waiting "p"] policy
                                          (fn [] (count (filter #{"emerged-pending"} (:tags @state)))))]
          (is (= 1 (read!)))
          (retrieve/handle-update-tags {:id "e1" :remove_tags ["emerged-pending"]})
          (is (= 0 (read!)) "the block is computed again, not served from the cache"))))
    (finally (block-cache/reset-cache!))))

(deftest the-lock-is-reentrant-and-lets-a-throw-out
  (is (= :inner (core/with-entry-lock "e1" (core/with-entry-lock "e1" :inner))))
  (is (= "boom" (try (core/with-entry-lock "e1" (throw (ex-info "boom" {})))
                     (catch Exception e (ex-message e)))))
  (is (= :free (deref (future (core/with-entry-lock "e1" :free)) 2000 :held))))

(deftest the-tags-answer-is-unchanged
  (with-entry-store 0
    (fn [_]
      (is (= {:id "e1" :tags ["emerged" "x"]}
             (json/read-str (:text (retrieve/handle-update-tags
                                    {:id "e1" :add_tags ["x"] :remove_tags ["emerged-pending"]}))
                            :key-fn keyword))))))
