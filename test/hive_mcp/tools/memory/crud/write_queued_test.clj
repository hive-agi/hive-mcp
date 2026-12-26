(ns hive-mcp.tools.memory.crud.write-queued-test
  "A memory add that outruns a stage budget must not leave the caller guessing.

   - :kg-edges over budget answers `queued` (edges parked in the durable edge
     queue, entry id as idempotency key), not an error row per edge; the drain
     writes each edge once however often it runs.
   - A timed-out or over-budget add names the entry id it reserved, and a retry
     carrying that id as :reserved_id is answered from the stored entry rather
     than written again."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is use-fixtures]]
            [hive-mcp.crystal.recall]
            [hive-mcp.knowledge-graph.edges :as kg-edges]
            [hive-mcp.knowledge-graph.store.fixtures :as fixtures]
            [hive-mcp.protocols.memory :as proto]
            [hive-mcp.test-support.registry-isolation :as isolation]
            [hive-mcp.tools.memory.crud.edge-outcome :as eo]
            [hive-mcp.tools.memory.crud.edge-queue :as eq]
            [hive-mcp.tools.memory.crud.write :as wr]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- temp-queue-dir []
  (str (java.nio.file.Files/createTempDirectory
        "kg-edge-queue-test" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- with-isolated-queue [f]
  (let [dir (temp-queue-dir)]
    (try
      (binding [eq/*queue-dir* dir] (f))
      (finally
        (doseq [file (reverse (file-seq (io/file dir)))] (.delete file))))))

(use-fixtures :each with-isolated-queue)

(defn- store
  "IMemoryStore stub. `entries` is an atom of id->entry; `adds` records every
   add-entry! call; `updates` records every update-entry!."
  [entries adds updates]
  (reify proto/IMemoryStore
    (connect! [_ _] {:success? true}) (disconnect! [_] nil) (connected? [_] true)
    (health-check [_] {:healthy? true})
    (add-entry! [_ e] (swap! adds conj e) (swap! entries assoc (:id e) e) (:id e))
    (get-entry [_ id] (get @entries id))
    (update-entry! [_ id u] (swap! updates conj [id u])
      (swap! entries update id merge u) (get @entries id))
    (delete-entry! [_ _] nil) (query-entries [_ _] [])
    (search-similar [_ _ _] []) (supports-semantic-search? [_] false)
    (cleanup-expired! [_] {}) (entries-expiring-soon [_ _ _] [])
    (find-duplicate [_ _ _ _] nil) (store-status [_] {}) (reset-store! [_] nil)))

(defn- with-store [entries adds updates f]
  (isolation/with-restored-store-registry
   (fn []
     (proto/unregister-store! :default)
     (proto/register-store! :default (store entries adds updates))
     (f))))

;;; --- :kg-edges over budget -> queued -------------------------------------

(def ^:private entry {:id "queued-entry-1" :type "note" :content "kept" :tags ["note"]})

(defn- finalize-over-budget []
  (with-redefs [wr/create-kg-edges! (fn [& _] (Thread/sleep 1500) ["never"])]
    (binding [wr/*stage-budgets-ms* (assoc wr/default-stage-budgets-ms :kg-edges 100)]
      (let [resp (#'wr/finalize-entry!
                  "queued-entry-1" {:kg_depends_on ["tgt-aaaa1111"] :kg_refines ["tgt-bbbb2222"]}
                  "test" nil {:tags-with-scope ["note"] :type "note"})]
        {:resp resp :body (json/read-str (:text resp) :key-fn keyword)}))))

(deftest kg-edges-over-budget-answers-queued-not-error
  (fixtures/global-datascript-fixture
   (fn []
     (with-store (atom {"queued-entry-1" entry}) (atom []) (atom [])
       (fn []
         (let [{:keys [resp body]} (finalize-over-budget)
               queued (:kg_edges_queued body)]
           (is (not (:isError resp)) "the entry is stored, so the add is not an error")
           (is (= "queued-entry-1" (:id body)))
           (is (= "queued" (:status queued)))
           (is (= "queued-entry-1" (:idempotency_key queued)))
           (is (= #{"tgt-aaaa1111" "tgt-bbbb2222"} (set (map :to (:edges queued)))))
           (is (not (contains? body :kg_edge_errors)) "no per-edge error rows")
           (is (not (contains? body :kg_check)))
           (is (= ["queued-entry-1"] (eq/pending-ids)) "the intent is on disk")))))))

(deftest a-failed-park-keeps-the-edges-as-errors
  (fixtures/global-datascript-fixture
   (fn []
     (with-store (atom {"queued-entry-1" entry}) (atom []) (atom [])
       (fn []
         (with-redefs [eq/park! (fn [_] (throw (ex-info "disk full" {})))]
           (let [{:keys [body]} (finalize-over-budget)]
             (is (not (contains? body :kg_edges_queued))
                 "never say queued when nothing was written to the queue")
             (is (= 2 (count (:kg_edge_errors body)))))))))))

(deftest a-plain-edge-failure-is-still-an-error
  (fixtures/global-datascript-fixture
   (fn []
     (with-store (atom {"queued-entry-1" entry}) (atom []) (atom [])
       (fn []
         (with-redefs [wr/create-kg-edges! (fn [& _] (throw (ex-info "kg down" {})))]
           (let [resp (#'wr/finalize-entry! "queued-entry-1" {:kg_refines ["tgt-bbbb2222"]}
                                            "test" nil {:tags-with-scope ["note"] :type "note"})
                 body (json/read-str (:text resp) :key-fn keyword)]
             (is (= 1 (count (:kg_edge_errors body))))
             (is (not (contains? body :kg_edges_queued)))
             (is (empty? (eq/pending-ids))))))))))

(deftest attempt-edges-flags-only-a-budget-overrun
  (let [reqs [{:relation "refines" :to "t"}]
        over (eo/attempt-edges #(throw (ex-info "over" {:type :stage-budget-exceeded})) reqs "e")
        bad  (eo/attempt-edges #(throw (ex-info "bad" {})) reqs "e")]
    (is (true? (:over-budget? over)))
    (is (not (:over-budget? bad)))
    (is (nil? (eo/queued-status "e" [])))
    (is (= "queued" (:status (eo/queued-status "e" reqs))))))

;;; --- queue + drain idempotency -------------------------------------------

(deftest parking-twice-merges-instead-of-duplicating
  (eq/park! {:entry-id "e-merge-0001" :edges [{:relation "refines" :to "a"}]})
  (eq/park! {:entry-id "e-merge-0001"
             :edges [{:relation "refines" :to "a"} {:relation "depends-on" :to "b"}]})
  (is (= ["e-merge-0001"] (eq/pending-ids)))
  (is (= [{:relation "refines" :to "a"} {:relation "depends-on" :to "b"}]
         (:edges (eq/lookup "e-merge-0001")))))

(deftest drain-writes-each-edge-once-however-often-it-runs
  (fixtures/global-datascript-fixture
   (fn []
     (let [entries (atom {"queued-entry-1" entry})
           updates (atom [])]
       (with-store entries (atom []) updates
         (fn []
           (eq/park! {:entry-id "queued-entry-1" :store-key :default :project-id "test"
                      :edges [{:relation "refines" :to "tgt-bbbb2222"}]})
           (let [first-run (wr/drain-queued-edges!)
                 edge-ids  (:kg-outgoing (get @entries "queued-entry-1"))
                 _         (eq/park! {:entry-id "queued-entry-1" :store-key :default
                                      :project-id "test"
                                      :edges [{:relation "refines" :to "tgt-bbbb2222"}]})
                 second-run (wr/drain-queued-edges!)]
             (is (= 1 (:applied first-run)))
             (is (= 1 (count edge-ids)))
             (is (= 1 (:applied second-run)))
             (is (= 1 (count (filter #(= "tgt-bbbb2222" (:kg-edge/to %))
                            (kg-edges/get-edges-from "queued-entry-1"))))
                 "the replay found the edge and did not write a second")
             (is (= edge-ids (:kg-outgoing (get @entries "queued-entry-1"))))
             (is (empty? (eq/pending-ids)) "an applied record leaves the queue"))))))))

(deftest drain-leaves-a-record-queued-while-the-entry-is-not-visible
  (fixtures/global-datascript-fixture
   (fn []
     (with-store (atom {}) (atom []) (atom [])
       (fn []
         (eq/park! {:entry-id "not-there-0001" :store-key :default
                    :edges [{:relation "refines" :to "x"}]})
         (let [res (wr/drain-queued-edges!)]
           (is (= ["not-there-0001"] (:stuck res)))
           (is (= 1 (:attempts (eq/lookup "not-there-0001"))))))))))

;;; --- reserved id ----------------------------------------------------------

(defn- ids-seen [adds] (mapv :id @adds))

(deftest timeout-names-the-reserved-id
  (let [entered (promise) release (promise)
        pool (java.util.concurrent.Executors/newSingleThreadExecutor)
        adds (atom [])
        base (store (atom {}) adds (atom []))
        slow (reify proto/IMemoryStore
               (connect! [_ c] (proto/connect! base c)) (disconnect! [_] nil)
               (connected? [_] true) (health-check [_] {})
               (add-entry! [_ e] (proto/add-entry! base e))
               (get-entry [_ _] nil)
               (update-entry! [_ id u] (proto/update-entry! base id u))
               (delete-entry! [_ _] nil) (query-entries [_ _] [])
               (search-similar [_ _ _] []) (supports-semantic-search? [_] false)
               (cleanup-expired! [_] {}) (entries-expiring-soon [_ _ _] [])
               (find-duplicate [_ _ _ _] (deliver entered true) @release nil)
               (store-status [_] {}) (reset-store! [_] nil))]
    (isolation/with-restored-store-registry
     (fn []
       (proto/unregister-store! :default)
       (proto/register-store! :default slow)
       (try
         (let [res (binding [wr/*write-timeout-ms* 300
                             wr/*stage-budgets-ms* {}
                             wr/*write-pool* pool
                             wr/*await-write!*
                             (fn [^java.util.concurrent.ExecutorService p ^Callable f {:keys [fallback]}]
                               (let [fut (.submit p f)]
                                 (deref entered 60000 nil)
                                 (Thread/sleep 350)
                                 (.cancel fut true)
                                 fallback))]
                     (wr/handle-add {:type "note" :content (str "stall-" (random-uuid))
                                     :tags ["t"] :directory "/tmp"}))
               [_ id] (re-find #"reserved_id=([A-Za-z0-9_-]+)\." (:text res))]
           (is (:isError res))
           (is (some? id) "the timeout answer names the reserved id")
           (is (wr/valid-reserved-id? id))
           (is (str/includes? (:text res) (str "memory get id=" id)) "and how to poll it")
           (is (str/includes? (:text res) (str ":reserved-id \"" id "\""))))
         (finally (deliver release true) (.shutdownNow pool)))))))

(deftest index-over-budget-names-the-reserved-id-and-writes-under-it
  (let [adds (atom [])
        slow (reify proto/IMemoryStore
               (connect! [_ _] nil) (disconnect! [_] nil) (connected? [_] true)
               (health-check [_] {})
               (add-entry! [_ e] (swap! adds conj e) (Thread/sleep 1200) (:id e))
               (get-entry [_ _] nil) (update-entry! [_ _ _] nil) (delete-entry! [_ _] nil)
               (query-entries [_ _] []) (search-similar [_ _ _] [])
               (supports-semantic-search? [_] false) (cleanup-expired! [_] {})
               (entries-expiring-soon [_ _ _] []) (find-duplicate [_ _ _ _] nil)
               (store-status [_] {}) (reset-store! [_] nil))]
    (isolation/with-restored-store-registry
     (fn []
       (proto/unregister-store! :default)
       (proto/register-store! :default slow)
       (let [rid "20261214112233-abcd1234"
             res (binding [wr/*stage-budgets-ms* (assoc wr/default-stage-budgets-ms :index 200)]
                   (wr/handle-add {:type "note" :content (str "slow-" (random-uuid))
                                   :tags ["t"] :directory "/tmp" :reserved_id rid}))]
         (is (:isError res))
         (is (str/includes? (:text res) (str "reserved_id=" rid)))
         (is (= [rid] (ids-seen adds)) "the entry is written under the id the error names")
         (is (re-find #"reserved_id=" (:text
                                       (binding [wr/*stage-budgets-ms*
                                                 (assoc wr/default-stage-budgets-ms :index 200)]
                                         (wr/handle-add {:type "note" :content (str "gen-" (random-uuid))
                                                         :tags ["t"] :directory "/tmp"}))))
             "an add with no reserved_id still reserves a generated one"))))))

(deftest retry-with-the-reserved-id-does-not-duplicate
  (let [rid "20261214112233-abcd1234"
        entries (atom {rid {:id rid :type "note" :content "landed" :tags ["t"]}})
        adds (atom [])]
    (with-store entries adds (atom [])
      (fn []
        (let [res (wr/handle-add {:type "note" :content "landed" :tags ["t"]
                                  :directory "/tmp" :reserved_id rid})
              body (json/read-str (:text res) :key-fn keyword)]
          (is (not (:isError res)))
          (is (= rid (:id body)) "the entry that landed is answered")
          (is (empty? @adds) "nothing is written a second time"))))))

(deftest invalid-reserved-id-is-ignored
  (is (not (wr/valid-reserved-id? "short")))
  (is (not (wr/valid-reserved-id? "has space in it 12345")))
  (is (not (wr/valid-reserved-id? "../../etc/passwd-padding")))
  (is (not (wr/valid-reserved-id? nil)))
  (is (wr/valid-reserved-id? "20261214112233-abcd1234")))
