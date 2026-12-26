(ns hive-mcp.tools.agent.status-contract-test
  "Contract facets for agent status: a trifecta over annotate-liveness with
   the status function injected (only a non-negative number is copied, order
   kept, a throwing or unknown backend leaves the row untouched), a golden
   over backend-status-fn with a stub backend registry, and the handlers'
   error envelopes in a unit JVM without hive-datascript."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [hive-mcp.tools.agent.status :as st]
            [hive-mcp.hivemind.state]
            [hive-mcp.swarm.digest]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-spi.addon.headless :as headless]
            [hive-test.golden :as golden]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private ages
  "The age the injected status function reports, by row id."
  {"a" 0 "b" 1500 "c" -5 "d" nil "e" :throw})

(defn- status-of
  "Status port: answers each row from `ages`; \"e\" throws."
  [row]
  (let [age (get ages (:slave/id row))]
    (if (= :throw age) (throw (ex-info "boom" {})) {:liveness-age-ms age})))

;; No :golden-path: the input holds the status function, which has no EDN
;; form; status-golden pins literal annotations.
(deftrifecta-from-schema annotate-liveness-copies-only-valid-ages
  #'st/annotate-liveness
  {:in [:cat [:fn {:gen/elements [status-of]} ifn?]
        [:vector {:max 5} [:map [:slave/id [:enum "a" "b" "c" "d" "e" "z"]]]]]
   :out [:vector st/AnnotatedRow]
   :rel (fn [[_ rows] out]
          (and (= (map :slave/id rows) (map :slave/id out))
               (every? (fn [[in o]]
                         (let [a (get ages (:slave/id in))]
                           (if (and (number? a) (not (neg? a)))
                             (= a (:slave/liveness-age-ms o))
                             (= in o))))
                       (map vector rows out))))
   :num-tests 100})

(defn- stub-backend [age]
  (reify headless/IHeadlessBackend
    (headless-id [_] :stub)
    (headless-spawn! [_ _ _] nil)
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ ctx _] {:slave/id (:id ctx) :liveness-age-ms age})
    (headless-kill! [_ _] {:killed? true})
    (headless-interrupt! [_ _] {:success? false})))

(golden/deftest-golden status-golden
  "test/golden/hive-mcp/tools/agent/status-backend.edn"
  (let [f (st/backend-status-fn {:stub (stub-backend 42)})]
    {:stub        (f {:slave/id "x" :ling/spawn-mode :stub})
     :unknown     (f {:slave/id "x" :ling/spawn-mode :claude})
     :no-mode     (f {:slave/id "x"})
     :annotated   (st/annotate-liveness status-of (mapv #(hash-map :slave/id %) ["a" "b" "c" "d" "e" "z"]))
     :not-found   (st/handle-status {:agent_id "nope"})
     :digest-keys (sort (keys (st/handle-digest {})))}))

(deftest default-backend-status-fn-is-a-port
  (is (ifn? (st/backend-status-fn)))
  (is (nil? ((st/backend-status-fn) {:slave/id "x"}))))

;; =============================================================================
;; agent digest: the LIVE shout ring, not a load-time snapshot
;; =============================================================================

(defn- ring
  "A bounded-atom-shaped registry holding one working ling's shout ring."
  []
  {:atom (atom {"ling-1" {:data {:messages
                                 [{:timestamp 1000 :event-type :progress
                                   :message "bb-ling turn 3" :data {:turn 3}}]}}})})

(deftest digest-reads-the-registry-on-every-call
  (testing "shout-ring resolves per call: a registry written after load is seen"
    (let [r (ring)]
      (with-redefs [hive-mcp.hivemind.state/current-agent-registry (fn [] r)]
        (is (= {"ling-1" {:data {:messages [{:timestamp 1000 :event-type :progress
                                             :message "bb-ling turn 3" :data {:turn 3}}]}}}
               (st/shout-ring)))))
    (with-redefs [hive-mcp.hivemind.state/current-agent-registry (constantly nil)]
      (is (nil? (st/shout-ring)) "no swarm addon: nil, never a throw"))))

(deftest a-working-lings-progress-appears-in-the-digest
  (let [r (ring)
        seen (atom nil)
        row  {:a "ling-1" :e "progress" :m "bb-ling turn 3" :turn 3 :idle-s 1 :shouts 1}]
    (with-redefs [hive-mcp.hivemind.state/current-agent-registry (constantly r)
                  ;; the projection itself lives in the addon (hive-agent.swarm.digest);
                  ;; what this tree owns is handing it the LIVE ring
                  hive-mcp.swarm.digest/roster
                  (fn [_now registry _opts] (reset! seen registry) [row])]
      (let [out (json/read-str (:text (st/handle-digest {})))]
        (is (= [{"a" "ling-1" "e" "progress" "m" "bb-ling turn 3" "turn" 3
                 "idle-s" 1 "shouts" 1}]
               (get out "agents"))
            "a working ling's row is in the digest")
        (is (= 1 (get out "count")))
        (is (= 1 (get out "active")) "idle 1 s counts as active")
        (is (= {"ling-1" {:data {:messages [{:timestamp 1000 :event-type :progress
                                             :message "bb-ling turn 3" :data {:turn 3}}]}}}
               @seen)
            "the LIVE ring is what the roster projected, not a load-time snapshot")))))

(deftest digest-passes-only-children-of-through
  (let [seen (atom nil)]
    (with-redefs [hive-mcp.hivemind.state/current-agent-registry (constantly (ring))
                  hive-mcp.swarm.digest/roster (fn [_now _registry opts] (reset! seen opts) [])]
      (st/handle-digest {:agent_id "coordinator:7"})
      (is (= {:only-children-of "coordinator:7"} @seen)))))
