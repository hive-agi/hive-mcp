(ns hive-mcp.await.verb-test
  "`swarm await create|arm|list|cancel|fire` over a temp registry, and the
   pure create-request parse (including the successor-inheritance keys)."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-mcp.await.ports :as ports]
            [hive-mcp.await.registry :as registry]
            [hive-mcp.tools.consolidated.await :as await-tool]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private woken (atom []))

(defmethod ports/open-resumer :verb-stub
  [_owner]
  (fn [req] (swap! woken conj (get-in req [:awaiter :id])) :resumed))

(def ^:private gate
  "Released by the test: the :verb-gated stub blocks on it, holding the
   resume inside the window between the wake starting and :woken."
  (atom (promise)))

(def ^:private at-the-gate
  "Delivered when the :verb-gated stub is called."
  (atom (promise)))

(defmethod ports/open-resumer :verb-gated
  [_owner]
  (fn [req]
    (deliver @at-the-gate true)
    (deref @gate 30000 :gate-timeout)
    (swap! woken conj (get-in req [:awaiter :id]))
    :resumed))

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))

(defn- with-temp-registry [f]
  (let [d   (.toFile (java.nio.file.Files/createTempDirectory
                      "await-verb" (make-array java.nio.file.attribute.FileAttribute 0)))
        reg (registry/make-registry (str (io/file d "registry.edn")))]
    (registry/init! reg)
    (reset! woken [])
    (try (with-redefs [await-tool/current-registry (constantly reg)] (f reg))
         (finally (registry/shutdown! reg)))))

(defn- drain-resumes!
  "Block until every resume already queued on `reg`'s resume executor has
   finished. That executor is single-threaded and FIFO, so a no-op submitted
   after the wake runs only once resume! (stub call, :woken swap, persist!)
   has returned. Deterministic: no sleep and no polling. The 30 s bound only
   turns a hung resume into a failure instead of a hung run."
  [reg]
  (.get (.submit ^java.util.concurrent.ExecutorService (:resume-executor reg)
                 ^Callable (fn [] :drained))
        30 java.util.concurrent.TimeUnit/SECONDS))

(deftest create-request-parse
  (testing "flat owner params and string keys become the registry request"
    (is (= {:owner {:kind :hive-agent-run :run-id "r" :cwd "/w"}
            :subscription {:type :manual :filter {:sha "a"} :dedup-key :sha}
            :prompt "p" :timeout-ms 500}
           (:ok (await-tool/create-request {:owner_kind "hive-agent-run" :run_id "r" :cwd "/w"
                                            :filter {"sha" "a"} :dedup_key "sha"
                                            :prompt "p" :timeout_ms 500})))))
  (testing "the successor-inheritance keys travel into the owner (review B5)"
    (let [ok (:ok (await-tool/create-request
                   {:owner_kind "hive-agent-run" :cwd "/w" :ling_id "L1"
                    :parent "coord-1" :spawned_by "coord-1" :project_id "hive"
                    :kanban_task_id "20261109131615-774a3498" :sandbox true
                    :presets ["ling"] :token_budget 40000 :time_budget_ms 900000
                    :max_budget_usd 2.5
                    :grant {"tools" ["bash"]} :turn_budget {"initial" 50}}))]
      (is (= {:kind :hive-agent-run :cwd "/w" :ling-id "L1" :parent "coord-1"
              :spawned-by "coord-1" :project-id "hive"
              :kanban-task-id "20261109131615-774a3498" :sandbox true
              :presets ["ling"] :token-budget 40000 :time-budget-ms 900000
              :max-budget-usd 2.5 :grant {:tools ["bash"]}
              :turn-budget {:initial 50}}
             (:owner ok)))))
  (testing "a hive-agent-run owner needs no run_id at create: it binds at arm"
    (let [ok (:ok (await-tool/create-request {:owner_kind "hive-agent-run" :cwd "/w"}))]
      (is (= :hive-agent-run (get-in ok [:owner :kind])))
      (is (not (contains? (:owner ok) :run-id)))))
  (testing "no owner is a bad request"
    (is (r/err? (await-tool/create-request {:prompt "p"}))))
  (testing "a non-positive timeout is a bad request"
    (is (r/err? (await-tool/create-request {:owner_kind "x" :timeout_ms 0})))))

(deftest verbs-create-arm-list-fire-cancel
  (with-temp-registry
    (fn [reg]
      (let [c (await-tool/handle-create {:id "v1" :owner {"kind" "verb-stub"}
                                         :filter {"ci" "green"} :prompt "next"})]
        (is (not (:isError c)))
        (is (= "pending" (get-in (body c) [:awaiter :status]))
            "create leaves the awaiter pending, not armed"))
      (await-tool/handle-create {:id "v2" :owner_kind "verb-stub"})
      (is (= 2 (:count (body (await-tool/handle-list {:status "pending"})))))
      (testing "a fire while pending is recorded and resumes nothing"
        (let [f (body (await-tool/handle-fire {:id "v1" :data {"ci" "green"}}))]
          (is (= ["v1"] (:offered f)))
          (is (= [] (:woke f)))
          (is (= ["v1"] (mapv :id (:pending f))))
          (is (= [] @woken))))
      (testing "arm fires the recorded wake"
        (let [a (body (await-tool/handle-arm {:id "v1" :run_id "run-v1"}))]
          (is (true? (:fired? a)))
          (is (= "armed" (get-in a [:awaiter :status])))
          (is (= "run-v1" (get-in a [:awaiter :owner :run-id]))))
        ;; The wake runs on the resume executor (launch-wake!), and the stub
        ;; is called BEFORE resume! marks the row :woken. Drain the executor,
        ;; then read: the stub call and the :woken status are both settled.
        (is (= :drained (drain-resumes! reg)))
        (is (= ["v1"] @woken))
        (is (= "woken" (:status (get-in (body (await-tool/handle-list {:status "woken"}))
                                         [:awaiters 0])))))
      (testing "cancel stops v2 for good"
        (is (= "cancelled" (get-in (body (await-tool/handle-cancel {:id "v2"})) [:awaiter :status])))
        (await-tool/handle-fire {:data {}})
        (is (= ["v1"] @woken)))
      (testing "refusals are MCP errors naming the reason"
        (is (:isError (await-tool/handle-cancel {:id "nope"})))
        (is (:isError (await-tool/handle-arm {:id "nope"})))
        (is (:isError (await-tool/handle-arm {})))
        (is (:isError (await-tool/handle-create {:owner_kind "no-such-kind"})))))))

(deftest list-is-bounded-by-default
  ;; friction 20261207093637-6371f7f3: an unfiltered list answered every
  ;; awaiter ever made (880 rows, over 1 MB).
  (with-temp-registry
    (fn [_reg]
      (doseq [i (range 5)]
        (await-tool/handle-create {:id (str "l" i) :owner_kind "verb-stub" :ling_id (str "ling-" (mod i 2))}))
      (await-tool/handle-cancel {:id "l0"})
      (testing "live only, with total and truncated?"
        (let [b (body (await-tool/handle-list {}))]
          (is (= 4 (:count b)))
          (is (= 4 (:total b)))
          (is (false? (:truncated? b)))
          (is (not-any? #{"cancelled"} (map :status (:awaiters b))))))
      (testing "include_done lifts the live-only default"
        (is (= 5 (:count (body (await-tool/handle-list {:include_done true}))))))
      (testing "an explicit status names it"
        (is (= ["l0"] (mapv :id (:awaiters (body (await-tool/handle-list {:status "cancelled"})))))))
      (testing "limit truncates and says so"
        (let [b (body (await-tool/handle-list {:limit 2}))]
          (is (= 2 (:count b)))
          (is (= 4 (:total b)))
          (is (true? (:truncated? b)))))
      (testing "ling_id narrows by owner"
        (is (= #{"l1" "l3"}
               (set (map :id (:awaiters (body (await-tool/handle-list {:ling_id "ling-1"}))))))))
      (testing "newest first"
        (let [as [{:id "a" :created 1 :status :armed} {:id "b" :created 3 :status :armed}
                  {:id "c" :created 2 :status :armed}]]
          (is (= ["b" "c" "a"] (mapv :id (:awaiters (await-tool/list-selection as {}))))))))))

(deftest fire-with-no-address-is-refused
  ;; friction 20261120023517-4c10b52a: a fire naming neither an awaiter nor
  ;; any data was a broadcast to every filtered awaiter on the host.
  (with-temp-registry
    (fn [_reg]
      (await-tool/handle-create {:id "o1" :owner_kind "verb-stub" :ling_id "other-lane"})
      (await-tool/handle-arm {:id "o1" :run_id "run-o1"})
      (testing "agent_id names the caller, not an awaiter: refused, nothing offered"
        (let [r (await-tool/handle-fire {:agent_id "my-lander-awaiter"})]
          (is (:isError r))
          (is (re-find #"name the awaiter" (:text r)))))
      (testing "awaiter_id is an alias of id"
        (let [r (await-tool/handle-fire {:awaiter_id "o1"})]
          (is (not (:isError r)))
          (is (= ["o1"] (:offered (body r))))))
      (testing "a broadcast with data still works"
        (is (not (:isError (await-tool/handle-fire {:data {"to" "nobody"}}))))))))

(deftest a-list-says-what-became-of-an-attempt-whose-wait-was-cancelled
  (reset! gate (promise))
  (reset! at-the-gate (promise))
  (with-temp-registry
    (fn [reg]
      (doseq [id ["k1" "k2"]]
        (await-tool/handle-create {:id id :owner_kind "verb-gated"}))
      (await-tool/handle-arm {:id "k1" :run_id "run-k1"})
      (await-tool/handle-fire {:id "k1"})
      (is (deref @at-the-gate 30000 false))
      (await-tool/handle-cancel {:id "k1"})
      (await-tool/handle-cancel {:id "k2"})
      (deliver @gate :go)
      (is (= :drained (drain-resumes! reg)))
      (let [{:strs [k1 k2]} (into {} (map (juxt :id identity))
                                  (:awaiters (body (await-tool/handle-list {:status "cancelled"}))))]
        (is (re-find #"cancelled during the attempt" (str (get-in k1 [:resume :error]))))
        (is (not (contains? k2 :resume)) "no attempt ran")))))

(deftest arm-answers-before-the-wake-is-woken
  ;; CI flake 2026-11-25 (verb_test.clj:93): arm! hands the wake to the
  ;; resume executor and returns, so a list read right after arm can see the
  ;; row :waking. The gated stub holds the resume open to pin that window,
  ;; then drain-resumes! closes it with no sleep.
  (reset! gate (promise))
  (with-temp-registry
    (fn [reg]
      (await-tool/handle-create {:id "g1" :owner_kind "verb-gated" :filter {"ci" "green"}})
      (await-tool/handle-fire {:id "g1" :data {"ci" "green"}})
      (try
        (is (true? (:fired? (body (await-tool/handle-arm {:id "g1" :run_id "run-g1"})))))
        (testing "while the resume runs the row is :waking, not :woken"
          (is (= 0 (:count (body (await-tool/handle-list {:status "woken"})))))
          (is (= "waking" (get-in (body (await-tool/handle-list {:status "waking"}))
                                  [:awaiters 0 :status]))))
        (finally (deliver @gate :go)))
      (testing "after the drain the wake is delivered and recorded :woken"
        (is (= :drained (drain-resumes! reg)))
        (is (= ["g1"] @woken))
        (is (= "woken" (get-in (body (await-tool/handle-list {:status "woken"}))
                               [:awaiters 0 :status])))))))
