(ns hive-mcp.tools.consolidated.agent-turn-budget-schema-test
  "The spawn `turn_budget` schema advertises the lease hive-agent's budget
   reads: the four judges (vitals first, the default) and the vitals keys
   ceiling and judge_to, every property typed, on the agent tool and on the
   folded `swarm` root."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.consolidated.agent :as agent]
            [hive-mcp.tools.consolidated.swarm :as swarm]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- turn-budget-props [tool-def]
  (get-in tool-def [:inputSchema :properties "turn_budget" :properties]))

(deftest judge-enum-lists-every-kernel-judge-vitals-first
  (let [judge (get (turn-budget-props agent/tool-def) "judge")]
    (is (= "string" (:type judge)))
    (is (= ["vitals" "policy" "llm" "hivemind"] (:enum judge)))
    (is (re-find #"vitals \(default\)" (:description judge)))))

(deftest the-vitals-lease-keys-are-advertised-and-typed
  (let [props (turn-budget-props agent/tool-def)]
    (is (= {:type "integer"} (select-keys (get props "ceiling") [:type])))
    (testing "judge_to is a typed array of strings, never an untyped anyOf"
      (is (= "array" (get-in props ["judge_to" :type])))
      (is (= {:type "string"} (get-in props ["judge_to" :items])))
      (is (not (contains? (get props "judge_to") :anyOf))))
    (is (= #{"initial" "hard_cap" "ceiling" "max_extensions" "judge" "judge_to"
             "wrap_up" "judge_model"}
           (set (keys props))))
    (testing "every property carries a :type"
      (doseq [[k p] props]
        (is (string? (:type p)) (str k " has no :type"))))))

(deftest the-swarm-root-carries-the-same-lease-shape
  (let [props (turn-budget-props swarm/tool-def)]
    (is (= ["vitals" "policy" "llm" "hivemind"] (get-in props ["judge" :enum])))
    (is (= "array" (get-in props ["judge_to" :type])))
    (is (= "integer" (get-in props ["ceiling" :type])))))
