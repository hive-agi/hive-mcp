(ns hive-mcp.server.warmup-test
  "The warm-up gate: a call during boot either waits for readiness within its
   deadline or answers a typed `warming-up` payload that names `retry-in-s`.

   Every case drives the gate through `mark-warming!`/`mark-ready!` and a
   STUBBED SLOW BOOT: a thread that holds the gate closed for N ms and then
   opens it, which is what a real Integrant boot looks like from a caller's
   side. No server is started and nothing is spawned."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [malli.core :as m]
            [hive-mcp.server.warmup :as warmup]
            [hive-mcp.server.routes.middleware :as mw]
            [hive-mcp.agent.executor :as executor]
            [hive-mcp.agent.registry :as registry]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each
  (fn [f]
    (warmup/reset-warmup!)
    (try (f) (finally (warmup/reset-warmup!)))))

(defn- slow-boot!
  "STUB of a slow boot: close the gate, then open it after `ms` on another
   thread. Returns the thread."
  [ms]
  (warmup/mark-warming! {:reason :boot})
  (doto (Thread. ^Runnable
                 (fn []
                   (try (Thread/sleep (long ms))
                        (catch InterruptedException _ nil))
                   (warmup/mark-ready!)))
    (.setDaemon true)
    (.start)))

;; =============================================================================
;; The gate itself
;; =============================================================================

(deftest an-unrecorded-process-is-ready
  (testing "nothing has closed the gate: a REPL and a test see a serving server"
    (is (true? (warmup/ready?)))
    (is (false? (warmup/warming?)))
    (let [s (warmup/snapshot)]
      (is (m/validate warmup/WarmupReport s))
      (is (= true (:ready? s)))
      (is (str/includes? (:summary s) "no boot recorded")))))

(deftest warming-and-ready-are-observable
  (let [w (warmup/mark-warming! {:reason :boot :now 1000})]
    (is (m/validate warmup/Gate w))
    (is (true? (warmup/warming?)))
    (is (false? (warmup/ready?)))
    (let [s (warmup/snapshot 4000)]
      (is (m/validate warmup/WarmupReport s))
      (is (false? (:ready? s)))
      (is (true? (:warming? s)))
      (is (= 3000 (:elapsed-ms s)))
      (is (= (warmup/retry-after-s) (:retry-in-s s)))
      (is (str/includes? (:summary s) "warming up"))))
  (testing "mark-ready! opens it and keeps the boot duration"
    (let [s (do (warmup/mark-ready! {:now 26000})
                (warmup/snapshot 30000))]
      (is (true? (:ready? s)))
      (is (false? (:warming? s)))
      (is (= 25000 (:boot-ms s)))
      (is (= 4000 (:elapsed-ms s)))
      (is (m/validate warmup/WarmupReport s)))))

(deftest a-second-mark-keeps-the-first-start-instant
  (warmup/mark-warming! {:now 1000})
  (let [w (warmup/mark-warming! {:now 9000})]
    (is (= 1000 (:since-ms w)) "elapsed time stays honest for a slow boot")))

;; =============================================================================
;; Waiting inside the call's own deadline
;; =============================================================================

(deftest a-call-waits-for-readiness-inside-its-budget
  (let [boot (slow-boot! 300)
        t0   (System/currentTimeMillis)
        r    (warmup/wait-for-ready 5000)
        took (- (System/currentTimeMillis) t0)]
    (.join boot 5000)
    (is (true? (:ready? r)) "the gate opened inside the budget")
    (is (< took 4000) (str "the wait ended when the gate opened, not at the budget: " took " ms"))))

(deftest a-call-whose-budget-is-spent-gets-the-typed-answer
  (let [boot (slow-boot! 600)]
    (try
      (let [p (warmup/await-or-answer 100)]
        (is (map? p) "the budget was too short: a payload, never the handler")
        (is (= "warming-up" (:error p)))
        (is (pos? (:retry-in-s p)))
        (is (str/includes? (:message p) "warming up")))
      (finally (.join boot 5000)))))

(deftest a-zero-budget-probes-without-blocking
  (warmup/mark-warming! {:reason :boot})
  (let [t0 (System/currentTimeMillis)
        r  (warmup/wait-for-ready 0)]
    (is (false? (:ready? r)))
    (is (< (- (System/currentTimeMillis) t0) 200) "budget 0 reads the gate once")))

(deftest an-open-gate-costs-no-wait
  (let [t0 (System/currentTimeMillis)]
    (is (nil? (warmup/await-or-answer 5000)) "open gate: nil, so the handler runs")
    (is (< (- (System/currentTimeMillis) t0) 100))))

(deftest the-budget-is-the-calls-own-deadline-when-smaller
  (is (= 100 (warmup/budget-for {:timeout_ms 100}))
      "a call that declared a 100 ms deadline is not held longer")
  (is (= 100 (warmup/budget-for {:timeout-ms 100})))
  (is (= 100 (warmup/budget-for {"timeout_ms" "100"})))
  (is (= (warmup/wait-budget-ms) (warmup/budget-for {}))
      "a call that declared none gets the server's warm-up budget")
  (is (= (warmup/wait-budget-ms) (warmup/budget-for {:timeout_ms 0}))
      "a non-positive deadline is not a budget")
  (is (<= (warmup/budget-for {}) (warmup/wait-budget-ms))))

;; =============================================================================
;; The typed payload
;; =============================================================================

(deftest the-mcp-content-is-typed-json
  (let [[item :as content] (warmup/warming-up-content {:retry-in-s 7 :elapsed-ms 25000})
        body (json/read-str (:text item) :key-fn keyword)]
    (is (= 1 (count content)))
    (is (= "text" (:type item)))
    (is (true? (:isError item)))
    (is (= "warming-up" (:error body)))
    (is (= 7 (:retry-in-s body)))
    (is (= 25000 (:elapsed-ms body)))
    (is (string? (:message body)))))

(deftest the-delegation-answer-is-typed-data
  (let [r (warmup/warming-up-result {:retry-in-s 3 :elapsed-ms 1000})]
    (is (false? (:success r)))
    (is (string? (:error r)))
    (is (= "warming-up" (:error (:warming-up r))))
    (is (= 3 (get-in r [:warming-up :retry-in-s])))
    (is (m/validate [:map [:error [:= "warming-up"]] [:retry-in-s :int]] (:warming-up r)))))

;; =============================================================================
;; The middleware wrapper
;; =============================================================================

(defn- content-text
  "The text of a chain response, whether bare content or {:content ...}."
  [resp]
  (let [items (if (map? resp) (:content resp) resp)]
    (->> items (keep :text) (str/join "\n"))))

(deftest a-tool-call-during-warmup-waits-or-answers-warming-up
  (let [calls (atom 0)
        h     (-> (fn [_] (swap! calls inc) [{:type "text" :text "served"}])
                  (mw/wrap-handler-warmup))]
    (testing "open gate: the handler runs, one call, no wait"
      (is (= [{:type "text" :text "served"}] (h {:command "x"})))
      (is (= 1 @calls)))
    (testing "warming with a spent budget: typed answer, handler never runs"
      (warmup/mark-warming! {:reason :boot})
      (let [resp (h {:command "x" :timeout_ms 50})
            body (json/read-str (content-text resp) :key-fn keyword)]
        (is (= 1 @calls) "the handler was not run")
        (is (= "warming-up" (:error body)))
        (is (pos? (:retry-in-s body)))
        (is (true? (:isError (first (:content resp)))))))
    (testing "warming but the gate opens inside the budget: the handler runs"
      (warmup/reset-warmup!)
      (let [boot (slow-boot! 250)
            resp (h {:command "x" :timeout_ms 5000})]
        (.join boot 5000)
        (is (= "served" (content-text resp)) "the call waited and then served")
        (is (= 2 @calls))))))

;; =============================================================================
;; The delegation lane (headless lings)
;; =============================================================================

(deftest a-delegated-call-during-warmup-answers-warming-up
  (let [ran (atom 0)]
    (registry/register! [{:name "warmup-probe"
                          :handler (fn [_] (swap! ran inc) {:ok true})}])
    (try
      (testing "open gate: the registered handler runs"
        (is (= true (:success (executor/execute-tool "warmup-probe" {}))))
        (is (= 1 @ran)))
      (testing "warming: the typed answer, never the handler"
        (warmup/mark-warming! {:reason :boot})
        (let [r (executor/execute-tool "warmup-probe" {:timeout_ms 50})]
          (is (false? (:success r)))
          (is (= "warming-up" (:error (:warming-up r))))
          (is (pos? (:retry-in-s (:warming-up r))))
          (is (= 1 @ran) "the handler was not run")))
      (finally
        (swap! registry/registry dissoc "warmup-probe")))))
