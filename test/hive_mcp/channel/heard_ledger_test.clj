(ns hive-mcp.channel.heard-ledger-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-mcp.channel.heard-ledger :as heard]
            [hive-mcp.delivery.fanout :as fanout]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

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
  (heard/record! {:agent-id "a"} 0)
  (heard/record! {:agent-id "a"} 90000000)
  (is (= 90000000 (:at (heard/last-heard "a")))))

(deftest an-id-once-heard-over-the-backbone-stays-remote
  (heard/record! {:agent-id "a" :via :nats-inbound} 1)
  (heard/record! {:agent-id "a" :via :local-origin} 2)
  (is (= {:at 2 :remote? true} (heard/last-heard "a"))))

(deftest past-the-limit-the-id-heard-longest-ago-is-forgotten
  (is (= #{"a" "c"}
         (set (keys (-> {}
                        (heard/hear "a" 1 false 2)
                        (heard/hear "b" 2 false 2)
                        (heard/hear "a" 3 false 2)
                        (heard/hear "c" 4 false 2)))))))
