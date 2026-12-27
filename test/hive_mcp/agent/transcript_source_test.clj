(ns hive-mcp.agent.transcript-source-test
  "Facets for the transcript sources: a trifecta on the pure `entry-turn`,
   and goldens over `composite` with injected TranscriptSource stubs and
   over the JSONL / Datalevin layouts in a temp directory, the Datalevin
   reader injected as its `read-dir` fn."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-mcp.agent.transcript-source :as ts]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden-fn]]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(deftrifecta-from-schema entry-turn-trifecta
  hive-mcp.agent.transcript-source/entry-turn
  {:in          [:maybe [:map
                         [:turn {:optional true} [:maybe [:int {:min 0 :max 50}]]]
                         [:transcript/turn {:optional true} [:maybe [:int {:min 0 :max 50}]]]
                         [:role {:optional true} [:enum "user" "assistant"]]]]
   :out         :int
   :rel         (fn [e out] (= out (or (:turn e) (:transcript/turn e) 0)))
   :num-tests   300
   :n-cases     12
   :golden-path "test/golden/agent/transcript-source-entry-turn.edn"})

;; read-dir-with: never open a store a writer holds (the `transcript list`
;; SIGSEGV). The store fns are injected and the opener counted.

(defn- counting-ops
  "Store fns with a counted opener, plus the probes of `store-decision`."
  [probes]
  (let [opens (atom 0)]
    {:opens opens
     :ops   (merge {:make  (fn [_] (swap! opens inc) (r/ok ::store))
                    :query (fn [_ _] (r/ok [{:turn 1}]))
                    :close (fn [_] nil)}
                   probes)}))

(def ^:private tmp-store (str (System/getProperty "java.io.tmpdir") "/tsrc-x/global/ag"))

(deftest unknown-or-held-stores-are-never-opened-test
  (doseq [[why probes err]
          [["no counts, no swarm registry" {} :transcript/store-unknown]
           ["no counts, swarm registry unreadable" {:live-writers (fn [_] nil)} :transcript/store-unknown]
           ["no counts, a running writer on the dir" {:live-writers (fn [_] [{:slave/id "ag"}])} :transcript/store-busy]
           ["legacy counts hold the dir" {:legacy-holds (fn [_] 1) :live-writers (fn [_] [])} :transcript/store-busy]
           ["hot reload: empty registry beside a live writer"
            {:registry-holds (fn [_] 0) :live-writers (fn [_] [{:slave/id "ag"}])} :transcript/store-busy]
           ["hot reload: old writer counted beside a registry entry"
            {:registry-holds (fn [_] 1) :legacy-holds (fn [_] 1)} :transcript/store-busy]]]
    (let [{:keys [opens ops]} (counting-ops probes)
          res (ts/read-dir-with ops tmp-store "ag")]
      (is (= err (:error res)) why)
      (is (zero? @opens) why))))

(deftest free-or-shared-stores-open-once-test
  (doseq [[why probes want]
          [["no running writer" {:live-writers (fn [aid] (filterv #(= aid (:slave/id %)) [{:slave/id "other"}]))} :free]
           ["registry holds the dir" {:registry-holds (fn [_] 1) :live-writers (fn [_] [{:slave/id "ag"}])} :shared]]]
    (let [{:keys [opens ops]} (counting-ops probes)]
      (is (= want (ts/store-decision ops tmp-store)) why)
      (is (= [{:turn 1}] (:ok (ts/read-dir-with ops tmp-store "ag"))) why)
      (is (= 1 @opens) why))))

(deftest a-writer-starting-before-the-open-is-caught-test
  (let [calls (atom 0)
        {:keys [opens ops]} (counting-ops {:live-writers (fn [_] (if (> (swap! calls inc) 1) [{:slave/id "ag"}] []))})]
    (is (= :transcript/store-busy (:error (ts/read-dir-with ops tmp-store "ag"))))
    (is (zero? @opens) "the re-check right before the open refuses")))

;; A live ling is read through the store its writer registered: hive-agent's
;; registry (handlers/get-store) is stubbed by :registered; nothing opens,
;; nothing closes, and the store-decision probes that would answer busy are
;; never consulted.

(defn- registry-ops
  "counting-ops whose probes say a live writer holds the dir (busy), plus a
   stub registry `reg` {agent-id store}; :queried counts reads through it."
  [reg]
  (let [{:keys [opens ops]} (counting-ops {:live-writers (fn [_] [{:slave/id "ag"}])})
        queried (atom [])
        closes  (atom 0)]
    {:opens   opens
     :closes  closes
     :queried queried
     :ops     (assoc ops
                     :registered (fn [aid] (get reg aid))
                     ;; a stub store says what it is under :kind
                     :store-kind :kind
                     :close (fn [_] (swap! closes inc))
                     :query (fn [store aid]
                              (swap! queried conj [store aid])
                              (if (= ::closed (:state store))
                                (throw (ex-info "store closed" {}))
                                (r/ok [{:turn 7 :via :registered}]))))}))

(deftest a-live-ling-reads-through-its-registered-store-test
  (let [store {:kind :datalevin :dir tmp-store}
        {:keys [opens closes queried ops]} (registry-ops {"ag" store})]
    (is (= :busy (ts/store-decision ops tmp-store)) "without the registry this store is busy")
    (is (= [{:turn 7 :via :registered}] (:ok (ts/read-dir-with ops tmp-store "ag"))))
    (is (zero? @opens) "nothing is opened")
    (is (zero? @closes) "the writer's store is never closed")
    (is (= [[store "ag"]] @queried))))

;; B1: a dark ling's registered store is hive-darkmatter's SealingStore, a
;; record {:inner :key :nonce-fn :dropped} with no :dir that DECRYPTS on read.
;; It must never be queried: any caller would get the plaintext.

(defrecord SealingStoreShape [inner key nonce-fn dropped])

(deftest a-sealing-wrapper-is-never-queried-test
  (let [inner   {:kind :datalevin :dir tmp-store}
        sealing (->SealingStoreShape inner (byte-array 32) (constantly (byte-array 12)) (atom 0))
        {:keys [opens queried ops]} (registry-ops {"ag" sealing})
        ops     (assoc ops
                       :store-kind ts/store-kind
                       :query (fn [store aid]
                                (swap! queried conj [store aid])
                                (r/ok [{:transcript/content "PLAINTEXT SECRET"}])))
        res     (ts/read-dir-with ops tmp-store "ag")]
    (is (nil? (ts/store-kind sealing)) "the real store-kind admits no sealing wrapper")
    (is (empty? @queried) "the sealing store is never queried")
    (is (= :transcript/store-busy (:error res)) "the old decided path answers instead")
    (is (not (re-find #"PLAINTEXT" (pr-str res))) "its plaintext never appears")
    (is (zero? @opens))))

(deftest only-structural-datalevin-stores-are-admitted-test
  (doseq [[why store]
          [["no dir" {:kind :datalevin}]
           ["a JSONL fallback" {:kind :jsonl :dir tmp-store}]
           ["an unknown record" {:dir tmp-store}]
           ["a split store whose structural half is not Datalevin" {:kind :split :structural {:kind :jsonl :dir tmp-store}}]
           ["a split store whose structural half names no dir" {:kind :split :structural {:kind :datalevin}}]]]
    (let [{:keys [queried ops]} (registry-ops {"ag" store})]
      (is (= :transcript/store-busy (:error (ts/read-dir-with ops tmp-store "ag"))) why)
      (is (empty? @queried) why)))
  (testing "a store with no dir is used for no dir at all"
    (doseq [dir [tmp-store (str tmp-store "-elsewhere") "/tmp/x/global/ag"]]
      (is (nil? (ts/admitted-store :kind {:kind :datalevin} dir)) dir)))
  (testing "the real store-kind reads hive-agent's classes only"
    (is (nil? (ts/store-kind {:dir tmp-store})))
    (is (nil? (ts/store-kind nil)))))

(deftest a-split-store-is-matched-by-its-structural-dir-test
  (let [structural {:kind :datalevin :dir tmp-store}
        {:keys [queried ops]} (registry-ops {"ag" {:kind :split :structural structural :index {}}})]
    (is (= tmp-store (ts/store-dir-of {:structural {:dir tmp-store} :index {}})))
    (is (= [{:turn 7 :via :registered}] (:ok (ts/read-dir-with ops tmp-store "ag"))))
    (is (= [[structural "ag"]] @queried) "the structural half is what is read")))

(deftest two-dirs-of-one-agent-are-each-read-once-test
  (let [root   (str (System/getProperty "java.io.tmpdir") "/tsrc-two-" (random-uuid))
        dir-a  (io/file root "proj-a" "ag")
        dir-b  (io/file root "proj-b" "ag")
        _      (doseq [d [dir-a dir-b]] (.mkdirs d) (spit (io/file d "data.mdb") ""))
        reads  (atom [])
        {:keys [ops]} (registry-ops {"ag" {:kind :datalevin :dir (str dir-a)}})
        ops    (assoc ops
                      :live-writers (fn [_] [])
                      :make  (fn [{:keys [dir]}] (r/ok {:opened dir}))
                      :query (fn [store aid]
                               (let [d (or (:dir store) (:opened store))]
                                 (swap! reads conj (str d))
                                 (r/ok [{:transcript/turn (if (= (str d) (str dir-a)) 1 2) :agent aid}]))))
        src    (ts/->DatalevinSource root (fn [dir aid] (ts/read-dir-with ops dir aid)))
        res    (ts/read-entries src "ag")]
    (is (= [1 2] (map :transcript/turn (:ok res))) "each dir answers its own entries")
    (is (= #{(str dir-a) (str dir-b)} (set @reads)))
    (is (= 2 (count @reads)) "each dir is read exactly once")))

(deftest the-registry-falls-back-to-store-decision-test
  (doseq [[why reg]
          [["the registry holds no store for the agent" {}]
           ["the registered store writes another dir" {"ag" {:kind :datalevin :dir (str tmp-store "-elsewhere")}}]
           ["the registered store was closed before the query" {"ag" {:kind :datalevin :dir tmp-store :state ::closed}}]]]
    (let [{:keys [opens ops]} (registry-ops reg)]
      (is (= :transcript/store-busy (:error (ts/read-dir-with ops tmp-store "ag"))) why)
      (is (zero? @opens) why)))
  (testing "no registry at all (hive-agent absent): the decision alone answers"
    (let [{:keys [opens ops]} (counting-ops {:live-writers (fn [_] [])})]
      (is (= [{:turn 1}] (:ok (ts/read-dir-with (assoc ops :registered nil) tmp-store "ag"))))
      (is (= 1 @opens)))))

(deftest registered-store-fn-is-soft-test
  (let [f (ts/registered-store-fn)]
    (is (or (nil? f) (ifn? f)) "nil without hive-agent, a lookup fn with it")
    (when f (is (nil? (f (str "no-such-agent-" (random-uuid))))))))

(defrecord StubSource [label listing entries]
  ts/TranscriptSource
  (list-transcripts [_] listing)
  (read-entries [_ agent-id]
    (if-let [es (get entries agent-id)]
      es
      (r/err :transcript/not-found {:agent-id agent-id :source label}))))

(deftest-golden-fn composite-golden
  "test/golden/agent/transcript-source-composite.edn"
  (fn []
    (let [a   (->StubSource :a (r/ok [{:agent-id "x" :source :a}]) {"x" (r/ok [{:turn 1}])})
          b   (->StubSource :b (r/err :boom {}) {"y" (r/ok [{:turn 2}]) "x" (r/ok [{:turn 9}])})
          bad (->StubSource :bad (r/ok [{:agent-id "z" :source :bad}]) {"z" (r/err :io/failed {:why "disk"})})
          c   (ts/composite [a b bad])]
      {:listing      (ts/list-transcripts c)
       :first-wins   (ts/read-entries c "x")
       :second       (ts/read-entries c "y")
       :error-passes (ts/read-entries c "z")
       :not-found    (ts/read-entries c "nobody")
       :empty        (ts/read-entries (ts/composite []) "x")})))

(defn- temp-dir []
  (doto (io/file (System/getProperty "java.io.tmpdir") (str "f02-transcripts-" (random-uuid))) .mkdirs))

(deftest-golden-fn on-disk-sources-golden
  "test/golden/agent/transcript-source-on-disk.edn"
  (fn []
    (let [jdir (temp-dir)
          droot (temp-dir)
          _ (spit (io/file jdir "ling-a.jsonl") "{\"turn\":1,\"role\":\"user\"}\n\n{\"turn\":2,\"role\":\"assistant\"}\n")
          _ (doseq [[proj agent] [["hive" "ling-b"] ["other" "ling-b"] ["tmp" "ling-skip"]]]
              (let [d (doto (io/file droot proj agent) .mkdirs)]
                (spit (io/file d "data.mdb") "")))
          read-dir (fn [dir agent-id]
                     (r/ok [{:transcript/turn (if (.contains (str dir) "/other/") 3 1) :agent agent-id}]))
          jsonl (ts/->JsonlSource (str jdir))
          dl    (ts/->DatalevinSource (str droot) read-dir)
          strip (fn [res] (update res :ok (fn [rows] (sort-by (juxt :agent-id :project-id)
                                                              (map #(dissoc % :modified :size-kb) rows)))))]
      {:jsonl-list     (strip (ts/list-transcripts jsonl))
       :jsonl-read     (ts/read-entries jsonl "ling-a")
       :jsonl-missing  (:error (ts/read-entries jsonl "nope"))
       :dl-list        (strip (ts/list-transcripts dl))
       :dl-read        (ts/read-entries dl "ling-b")
       :dl-skipped     (:error (ts/read-entries dl "ling-skip"))
       :dl-read-fails  (:error (ts/read-entries (ts/->DatalevinSource (str droot) (fn [_ _] (r/err :x {})))
                                                "ling-b"))})))

(deftest default-wiring-test
  (is (string? (ts/hive-agent-datalevin-root)))
  (is (satisfies? ts/TranscriptSource (ts/default-source)))
  (is (satisfies? ts/ParentIndex (ts/default-parent-index))))

(deftest row-parent-reads-both-registry-spellings
  (is (= "coordinator:1" (ts/row-parent {:slave/parent "coordinator:1"})))
  (is (= "coordinator:1" (ts/row-parent {:slave/parent {:slave/id "coordinator:1"}})))
  (is (= "coordinator:1" (ts/row-parent {:slave/parent nil :slave/parent-id "coordinator:1"}))
      "a restored row whose parent has no row keeps the parent in :slave/parent-id only")
  (is (= "coordinator:1" (ts/row-parent {:slave/parent "coordinator:1" :slave/parent-id "coordinator:2"})))
  (is (nil? (ts/row-parent {:slave/id "orphan"})))
  (is (nil? (ts/row-parent nil))))
