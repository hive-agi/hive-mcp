(ns hive-mcp.tools.memory-kanban.transcript-card-test
  "The card selection is pure: a card's tags, claim and the chat-point runs
   spawned on it name its agents and runs; a coordinator's entries are
   clipped to the card's window; entries and runs without the RS2-I4a card
   keys still select."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.memory-kanban.transcript-card :as tc]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private since "2026-12-06T15:39:40-0300")
(def ^:private since-ms (tc/parse-time since))

(def ^:private card
  {:id     "card-1"
   :status "review"
   :tags   ["kanban" "review" "ling:rs2-ling" "chat-run:run-tag"
            "agent-session:coordinator:b453dc4c" "scope:project:hive"]
   :claim  {:owner "coordinator:b453dc4c" :since since}
   :closed-at (+ since-ms 60000)})

(def ^:private runs
  [{:run-id "run-tag" :agent-id "rs2-ling"}
   {:run-id "run-meta" :agent-id "meta-ling" :kanban-task-id "card-1" :parent-id "coordinator:b453dc4c"}
   {:run-id "run-other" :agent-id "other-ling" :kanban-task-id "card-2"}
   {:run-id "run-old" :agent-id "rs2-ling"}
   {:agent-id "no-run-id"}])

(deftest parse-time-reads-kanban-and-iso-stamps
  (is (= 1796582380000 (tc/parse-time "2026-12-06T15:39:40-0300")))
  (is (= 1796582380000 (tc/parse-time "2026-12-06T18:39:40Z")))
  (is (= 1796582380000 (tc/parse-time "2026-12-06T15:39:40-03:00")))
  (is (= 42 (tc/parse-time 42)))
  (is (nil? (tc/parse-time "yesterday")))
  (is (nil? (tc/parse-time nil))))

(deftest coordinator-agent-is-the-first-eight-of-the-session
  (is (= "coordinator:b453dc4c" (tc/coordinator-agent "coordinator:b453dc4c")))
  (is (= "coordinator:b453dc4c" (tc/coordinator-agent "coordinator:b453dc4c-1234-5678")))
  (is (= "coordinator:b453dc4c" (tc/coordinator-agent "coordinator:b453dc4c9f00")))
  (is (nil? (tc/coordinator-agent "coordinator")))
  (is (nil? (tc/coordinator-agent "rs2-ling"))))

(deftest card-selection-names-tags-claim-and-meta-runs
  (let [sel (tc/card-selection card runs)]
    (is (= "card-1" (:card sel)))
    (is (= ["coordinator:b453dc4c" "meta-ling" "rs2-ling"] (:agents sel))
        "ling: tag, coordinator tag and claim, and the agent of the meta-matched run; never other-ling")
    (is (= #{"coordinator:b453dc4c"} (:coordinators sel)))
    (is (= [{:run-id "run-meta" :agent-id "meta-ling" :via [:meta]}
            {:run-id "run-tag" :agent-id "rs2-ling" :via [:tag]}]
           (:runs sel))
        "exactly the tagged run and the run spawned on the card, not the agent's other runs")
    (is (= {:from since-ms :to (+ since-ms 60000)} (:window sel)))))

(deftest card-selection-tolerates-old-runs-and-bare-cards
  (testing "runs without :kanban-task-id select only through the card's tags"
    (is (= [{:run-id "run-tag" :agent-id "rs2-ling" :via [:tag]}]
           (:runs (tc/card-selection card (map #(dissoc % :kanban-task-id) runs))))))
  (testing "a tagged run the store does not list keeps its row, agent unknown"
    (is (= [{:run-id "run-tag" :agent-id nil :via [:tag]}] (:runs (tc/card-selection card [])))))
  (testing "a card with no tags, claim or runs selects nothing and has an open window"
    (is (= {:card "bare" :agents [] :coordinators #{} :runs [] :window {:from nil :to nil}}
           (tc/card-selection {:id "bare"} nil))))
  (testing "a ling owner is an agent; the window falls back to :started-at"
    (let [sel (tc/card-selection {:id "c" :claim {:owner "some-ling"} :started-at 5} [])]
      (is (= ["some-ling"] (:agents sel)))
      (is (= {:from 5 :to nil} (:window sel)))))
  (testing "a run tagged and spawned on the card is listed once with both ways"
    (is (= [{:run-id "r" :agent-id "a" :via [:tag :meta]}]
           (:runs (tc/card-selection {:id "c" :tags ["chat-run:r"]}
                                     [{:run-id "r" :agent-id "a" :kanban-task-id "c"}]))))))

(deftest coordinator-entries-are-clipped-to-the-window
  (let [sel (tc/card-selection card runs)
        at  (fn [ms] {:transcript/timestamp ms :transcript/content "x"})]
    (is (tc/card-entry? sel "coordinator:b453dc4c" (at since-ms)))
    (is (tc/card-entry? sel "coordinator:b453dc4c" (at (+ since-ms 60000))))
    (is (not (tc/card-entry? sel "coordinator:b453dc4c" (at (dec since-ms)))) "before the claim")
    (is (not (tc/card-entry? sel "coordinator:b453dc4c" (at (+ since-ms 60001)))) "after the move to review")
    (is (tc/card-entry? sel "coordinator:b453dc4c" {:transcript/content "no time"})
        "an entry with no timestamp cannot be clipped")
    (is (tc/card-entry? sel "rs2-ling" (at 1)) "a ling's unstamped entries are not clipped")))

(deftest stamped-entries-belong-to-their-card-only
  (let [sel (tc/card-selection card runs)]
    (is (tc/card-entry? sel "rs2-ling" {:transcript/kanban-task-id "card-1"}))
    (is (not (tc/card-entry? sel "rs2-ling" {:transcript/kanban-task-id "card-2"}))
        "a ling's entries recorded on another card are left out")
    (is (tc/card-entry? sel "coordinator:b453dc4c"
                        {:transcript/kanban-task-id "card-1" :transcript/timestamp 1})
        "a stamp outranks the window")
    (is (= [{:transcript/turn 1} {:transcript/turn 3 :transcript/kanban-task-id "card-1"}]
           (tc/card-entries sel "rs2-ling" [{:transcript/turn 1}
                                            {:transcript/turn 2 :transcript/kanban-task-id "card-9"}
                                            {:transcript/turn 3 :transcript/kanban-task-id "card-1"}])))))

(deftest card-facts-from-a-kanban-entry
  (let [content {:status "review" :started "2026-12-06T15:39:40-0300"
                 :completed nil
                 :claim {:owner "coordinator:b453dc4c" :since since}}
        entry   {:id "card-1" :tags ["kanban" "review" "ling:x" 7]}]
    (testing "the move into review comes from the timeline, the first one after the claim"
      (is (= {:id "card-1" :status "review" :tags ["kanban" "review" "ling:x"]
              :claim {:owner "coordinator:b453dc4c" :since since}
              :started-at since-ms :closed-at (+ since-ms 2000)}
             (tc/entry->card-facts "card-1" entry content
                                   [{:at (- since-ms 9000) :kind :moved :to :review}
                                    {:at (+ since-ms 1000) :kind :moved :to :doing}
                                    {:at (+ since-ms 2000) :kind :moved :to :review}]))))
    (testing "no timeline: done falls back to :completed"
      (is (= 1796582440000
             (:closed-at (tc/entry->card-facts "card-1" entry
                                               (assoc content :status "done" :completed "2026-12-06T15:40:40-0300")
                                               [])))))
    (testing "an open card has no closing time; string-keyed content reads too"
      (is (nil? (:closed-at (tc/entry->card-facts "card-1" entry {"status" "doing"} []))))
      (is (= {:owner "o"} (:claim (tc/entry->card-facts "c" {} {"claim" {"owner" "o"}} [])))))))
