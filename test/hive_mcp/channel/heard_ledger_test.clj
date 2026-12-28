(ns hive-mcp.channel.heard-ledger-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-mcp.channel.heard-ledger :as heard]
            [hive-mcp.delivery.fanout :as fanout]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each (fn [t] (heard/reset-ledger!) (t) (heard/reset-ledger!)))

(deftest-contract-coverage heard-ledger-contracts-gate
  {:paths ["src/hive_mcp/channel/heard_ledger.clj"]})

(deftest every-fanned-out-event-is-heard
  (fanout/fanout! {:agent-id "local" :event-type :progress :via :local-origin})
  (fanout/fanout! {:agent-id "remote" :event-type :progress :via :nats-inbound})
  (fanout/fanout! {:event-type :progress})
  (is (false? (:remote? (heard/last-heard "local"))))
  (is (true? (:remote? (heard/last-heard "remote"))))
  (is (< (- (System/currentTimeMillis) (:at (heard/last-heard "local"))) 60000))
  (is (nil? (heard/last-heard "never")))
  (is (nil? (heard/last-heard ""))))

(deftest the-last-time-counts-however-old-the-first
  (heard/record! {:agent-id "a" :event-type :progress} 0)
  (heard/record! {:agent-id "a" :event-type :progress} 90000000)
  (is (= 90000000 (:at (heard/last-heard "a")))))

(deftest an-id-once-heard-over-the-backbone-stays-remote
  (heard/record! {:agent-id "a" :event-type :progress :via :nats-inbound} 1)
  (heard/record! {:agent-id "a" :event-type :progress :via :local-origin} 2)
  (is (true? (:remote? (heard/last-heard "a")))))

(deftest past-the-limit-the-id-heard-longest-ago-is-forgotten
  (let [hear @#'heard/hear]
    (is (= #{"a" "c"}
           (set (keys (-> {}
                          (hear "a" 1 false nil false 2)
                          (hear "b" 2 false nil false 2)
                          (hear "a" 3 false nil false 2)
                          (hear "c" 4 false nil false 2))))))))

(deftest a-terminal-exit-records-the-end-of-the-run
  (doseq [etype [:completed :truncated :error :context-death :aborted]]
    (heard/reset-ledger!)
    (heard/record! {:agent-id "a" :event-type etype :data {:termination etype}} 100)
    (is (= {:ended-at 100 :how etype} (heard/end-of "a")) (name etype))))

(deftest parking-or-a-deliberate-shout-records-no-end
  (heard/record! {:agent-id "a" :event-type :parked
                  :data {:termination :parked :awaiter-id "aw"}} 100)
  (is (nil? (heard/end-of "a")) "a parked run is not ended")
  (heard/record! {:agent-id "a" :event-type :completed :deliberate? true
                  :data {:termination :completed}} 200)
  (is (nil? (heard/end-of "a")) "a deliberate mid-run shout is not an exit")
  (heard/record! {:agent-id "a" :event-type :completed} 300)
  (is (nil? (heard/end-of "a")) "a terminal shout without :termination is no exit"))

(deftest a-later-start-clears-the-recorded-end
  (heard/record! {:agent-id "a" :event-type :completed :data {:termination :completed}} 100)
  (is (= 100 (:ended-at (heard/end-of "a"))))
  (heard/record! {:agent-id "a" :event-type :progress} 150)
  (is (= 100 (:ended-at (heard/end-of "a"))) "progress keeps the recorded end")
  (heard/record! {:agent-id "a" :event-type :started} 200)
  (is (nil? (heard/end-of "a")) "a new start clears the end"))
