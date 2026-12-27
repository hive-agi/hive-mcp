(ns hive-mcp.tools.kanban.attest-mutants-test
  "The five mutants the 2026-12-21 review found surviving, each now killed:
   the :closed-by-claimant pin, the verified claim owner in claim-params,
   the ancestor-of-holder refusal on signed card records, the credential
   :agent-id comparison, and the stripping of caller-supplied records."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.context.request :as req]
            [hive-mcp.tools.kanban.attest-policy :as policy]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.kanban.triple-attest :as attest]
            [hive-mcp.tools.memory.evidence-provenance :as provenance]
            [hive-mcp.tools.memory-kanban :as mk]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(deftest the-closed-by-claimant-pin-is-written-on-a-guarded-close
  (let [entry {:id "card-m1" :tags ["kanban" "review"] :content {:task-type "kanban"}
               :status "review"}
        ctx   {:enabled? true :basis "s1" :closing-claimant "coordinator:holder"}
        out   (triple/close-content {:task-type "kanban" :status "review"} ctx)]
    (is (= "s1" (:closed-sha out)))
    (is (= "coordinator:holder" (:closed-by-claimant out))
        "the pin survives the claim being cleared on the close")
    (is (= {:task-type "kanban" :status "review"}
           (triple/close-content {:task-type "kanban" :status "review"} triple/off-ctx))
        "off, nothing is pinned")))

(deftest the-claim-owner-is-the-verified-caller-never-the-argument
  (binding [triple/*enabled?* true]
    (req/with-request-context {:agent-id "ling-a" :caller-id "ling-r:12345"
                               :identity {:caller-id "ling-r:12345" :verified? true :claimant :spawned
                                          :claims {:agent-id "ling-a"}}}
      (is (= "ling-a" (:owner (mk/claim-params {:agent_id "ling-z" :steal_claim true})))
          "the credential's agent-id wins; a model-supplied agent_id changes nothing"))))

(deftest an-ancestor-of-a-holder-never-counts-as-independent
  (let [holders [{:id "ling-a" :ancestors ["ling-p" "coordinator:c"]}]]
    (is (false? (policy/permits? {:act :attest-close
                                  :record {:writer "ling-p"}
                                  :holders holders :card-id "card-m2"}))
        "the holder's parent is refused, not just the holder itself")
    (is (false? (policy/permits? {:act :attest-close
                                  :record {:writer "ling-r" :ancestors ["ling-a"]}
                                  :holders holders :card-id "card-m2"}))
        "a descendant of the holder is refused at any depth")
    (is (true? (policy/permits? {:act :attest-close
                                 :record {:writer "ling-r" :ancestors ["coordinator:c"]}
                                 :holders holders :card-id "card-m2"}))
        "a child of the coordinator that held the card is independent (ruling 3)")))

(deftest the-credential-agent-id-is-compared-not-the-transport-id
  (req/with-request-context {:agent-id "ling-a" :caller-id "ling-a:12345"
                             :identity {:caller-id "ling-a:12345" :verified? true :claimant :spawned
                                        :claims {:agent-id "ling-a"}}}
    (is (= "ling-a" (attest/verified-agent))
        "a bb-mcp transport caller (ling-a:12345) folds to the credential's agent-id"))
  (req/with-request-context {:caller-id "ling-a:12345"
                             :identity {:caller-id "ling-a:12345" :verified? true :claimant :spawned}}
    (is (= "ling-a" (attest/verified-agent))
        "with no credential claim the id's instance suffix is dropped"))
  (is (nil? (attest/verified-agent))
      "an unverified request names no agent"))

(deftest caller-supplied-records-are-stripped
  (is (= ["check:unit" "sha:s1"]
         (vec (provenance/strip-records ["check:unit" "hive-evidence-writer:v1:abc" "sha:s1"])))
      "a record copied from another entry, or forged, is stripped on add")
  (testing "a holder record cannot gain an ancestor by copying tags"
    (is (= ["x"]
           (vec (provenance/strip-records ["x" "hive-evidence-writer:v1:whatever"]))))))
