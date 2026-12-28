(ns hive-mcp.tools.swarm.channel-contract-test
  "Contract facets for the JVM event journal and dispatched-task registry:
   what is recorded reads back by (str task-id), and a clear forgets it."
  (:require [clojure.test :refer [deftest is]]
            [hive-mcp.tools.swarm.channel :as ch]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :as golden]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn journal-round-trip
  "Subject: record RESULT for TASK-ID, read it back by the string id."
  [[task-id result]]
  (ch/clear-event-journal!)
  (ch/record-task-result! task-id result)
  (let [read (ch/check-event-journal (str task-id))]
    (ch/clear-event-journal!)
    read))

(deftrifecta-from-schema recorded-results-read-back-by-string-id
  #'journal-round-trip
  {:in [:tuple [:or [:enum "t-1" "t-2"] [:int {:min 0 :max 9}] [:enum :k1]]
        [:map [:status [:enum "completed" "error"]] [:n [:int {:min 0 :max 5}]]]]
   :out :map
   :rel (fn [[_ result] out] (= result out))
   :num-tests 60})

(golden/deftest-golden channel-registry-golden
  "test/golden/hive-mcp/tools/swarm/channel-registry.edn"
  (do (ch/clear-dispatched-tasks!)
      (let [before (ch/dispatched-task? "golden-1")
            _      (ch/record-dispatched-task! "golden-1")
            after  (ch/dispatched-task? "golden-1")
            _      (ch/clear-dispatched-tasks!)
            gone   (ch/dispatched-task? "golden-1")]
        {:before before :after after :cleared gone
         :unknown-journal (ch/check-event-journal "never-recorded")})))

(deftest expiry-keeps-a-result-inside-its-ttl
  (let [task-id (str "task-kept-" (random-uuid))]
    (ch/record-task-result! task-id {:status "completed" :result "kept"})
    (is (zero? (:evicted-count (ch/expire-event-journal!))))
    (is (= "kept" (:result (ch/check-event-journal task-id))))))

(deftest a-dispatched-task-remembers-its-ling
  (let [ling  (str "ling-" (random-uuid))
        first-task (str "task-1-" ling)
        next-task  (str "task-2-" ling)
        anonymous  (str "task-0-" ling)]
    (ch/record-dispatched-task! anonymous)
    (ch/record-dispatched-task! first-task ling)
    (ch/record-dispatched-task! next-task ling)
    (is (nil? (ch/dispatched-ling anonymous)))
    (is (= ling (ch/dispatched-ling first-task)))
    (is (= #{first-task next-task} (set (map :task/id (ch/dispatched-rows ling)))))
    (is (= #{ling} (set (map :task/slave (ch/dispatched-rows ling)))))
    (is (every? inst? (map :task/started-at (ch/dispatched-rows ling))))
    (is (= [] (ch/dispatched-rows "nobody")))))

(deftest stopping-without-subscriptions-is-a-noop
  (is (nil? (ch/stop-channel-subscriptions!))))
