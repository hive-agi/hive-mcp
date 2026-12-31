(ns hive-mcp.server.approval-surface-test
  "The two prompts that ask for human approval take a yes only from a reply
   whose :human-surface? is true. Coordinator review (tier 2) does not read it.

   The ask is a stub: nothing is shown to anyone."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.agent.executor :as executor]
            [hive-mcp.hivemind.core :as hivemind]
            [hive-mcp.server.permissions :as perm]
            [hive-test.mutation :refer [deftest-mutations]]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private other-surfaces
  "Reply keys that do not make a human answer."
  [{} {:human-surface? false} {:human-surface? nil} {:human-surface? "true"} {:human-surface? 1}
   {:by "human"} {:by "coordinator:ab12cd34" :human-surface? false}])

(defn- escalate [tool args reply]
  (perm/escalate! "ling-1" tool args {:ask! (fn [& _] reply) :emit! (fn [& _] nil)}))

(defn- tier-3 [reply] (escalate "bash" {"command" "rm x"} reply))

(defn- request [reply]
  (with-redefs [hivemind/ask! (fn [& _] reply)]
    (executor/request-approval! "ling-1" "bash" {"command" "ls"})))

(defn- approvals []
  (testing "a yes given on a human surface approves"
    (is (= {:approved true :tier :tier-3 :reviewer :human :reason nil}
           (tier-3 {:decision "approve" :human-surface? true})))
    (is (true? (request {:decision "yes" :human-surface? true}))))
  (testing "the same yes from anywhere else does not"
    (doseq [who other-surfaces]
      (is (= {:approved false :tier :tier-3 :reviewer :human
              :reason "Not answered on a human surface"}
             (tier-3 (assoc who :decision "approve")))
          (pr-str who))
      (is (false? (request (assoc who :decision "yes"))) (pr-str who))))
  (testing "a no, or no answer, is a denial"
    (is (= "Human denied" (:reason (tier-3 {:decision "deny" :human-surface? true}))))
    (is (false? (:approved (tier-3 {:timeout true}))))
    (is (false? (request {:decision "no" :human-surface? true})))
    (is (false? (request {:timeout true})))))

(deftest human-approval-needs-a-human-surface
  (approvals))

(deftest-mutations human-approval-mutants
  hive-mcp.server.permissions/human-chose?
  [["the surface is ignored" (fn [reply option] (= option (:decision reply)))]
   ["any truthy flag passes"
    (fn [reply option] (boolean (and (:human-surface? reply) (= option (:decision reply)))))]
   [":by human is enough"
    (fn [reply option] (and (or (= "human" (:by reply)) (true? (:human-surface? reply)))
                            (= option (:decision reply))))]
   ["the decision is ignored" (fn [reply _] (true? (:human-surface? reply)))]]
  approvals)

(deftest coordinator-review-takes-a-coordinators-yes
  (is (= {:approved true :tier :tier-2 :reviewer :coordinator :reason nil}
         (escalate "file_edit" {"file_path" "src/core.clj"}
                   {:decision "yes" :by "coordinator:ab12cd34" :human-surface? false}))))
