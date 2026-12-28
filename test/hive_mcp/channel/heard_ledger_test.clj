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
  (doseq [id ["local" "remote"]]
    (is (< (- (System/currentTimeMillis) (:at (heard/last-heard id))) 60000) id))
  (is (nil? (heard/last-heard "never")))
  (is (nil? (heard/last-heard ""))))

(deftest the-last-time-counts-however-old-the-first
  (heard/record! {:agent-id "a" :event-type :progress} 0)
  (heard/record! {:agent-id "a" :event-type :progress} 90000000)
  (is (= 90000000 (:at (heard/last-heard "a")))))

(deftest past-the-limit-the-id-heard-longest-ago-is-forgotten
  (with-redefs [heard/max-ids 2]
    (doseq [[id at] [["a" 1] ["b" 2] ["a" 3] ["c" 4]]]
      (heard/record! {:agent-id id :event-type :progress} at))
    (is (= {"a" 3 "b" nil "c" 4}
           (into {} (map (juxt identity (comp :at heard/last-heard))) ["a" "b" "c"])))))

(deftest a-terminal-exit-records-the-end-of-the-run
  (doseq [etype [:completed :truncated :error :context-death :aborted :killed]]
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

(deftest the-end-of-another-run-is-no-end-of-this-one
  (let [start (fn [run] {:agent-id "a" :event-type :started :data (when run {:run-id run})})
        end   (fn [run] {:agent-id "a" :event-type :completed
                         :data (cond-> {:termination :completed} run (assoc :run-id run))})
        ended-after (fn [& events]
                      (heard/reset-ledger!)
                      (doseq [[at event] (map-indexed vector events)] (heard/record! event at))
                      (some? (heard/end-of "a")))]
    (is (not (ended-after (start "r1") (start "r2") (end "r1")))
        "the late end of the predecessor")
    (is (not (ended-after (start "r2") {:agent-id "a" :event-type :progress} (end "r1")))
        "the run of the last start is remembered over other events")
    (is (ended-after (start "r2") (end "r2")))
    (is (ended-after (start "r2") (end "r2") (end "r1")) "nor does it erase the end of this one")
    (is (ended-after (start "r2") (end nil)) "an end that names no run")
    (is (ended-after (start nil) (end "r1")) "a start that named no run")
    (is (ended-after (start "r1") (start nil) (end "r2")) "a new start forgets the old run")))

(deftest whatever-is-heard-after-an-end-erases-it
  (doseq [event [{:event-type :started}
                 {:event-type :progress}
                 {:event-type :parked :data {:termination :parked}}
                 {:event-type :completed :deliberate? true :data {:termination :completed}}
                 {:event-type :completed}]]
    (heard/reset-ledger!)
    (heard/record! {:agent-id "a" :event-type :completed :data {:termination :completed}} 100)
    (is (= 100 (:ended-at (heard/end-of "a"))))
    (heard/record! (assoc event :agent-id "a") 150)
    (is (nil? (heard/end-of "a")) (str "a ling that speaks is alive: " event))))
