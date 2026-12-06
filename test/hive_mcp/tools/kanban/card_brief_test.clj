(ns hive-mcp.tools.kanban.card-brief-test
  "The card renderer: the full card brief of a spawn with a card and no task
   (with and without requires/establishes, the 10000-char cap cutting the
   description last), the plan-rules section reader, and the DAG prompt,
   which must stay byte-identical to the one dag-waves built before the
   renderer moved here for a card that declares no triple."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.kanban.card-brief :as cb]
            [hive-test.golden :as golden]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn- legacy-dag-prompt
  "The task-prompt dag-waves carried until the renderer was extracted, copied
   verbatim as the oracle of the byte-identity law."
  [task-id title description rules]
  (str (when-not (str/blank? rules)
         (str "Rules for every card of this plan (follow them):\n" rules "\n\n"))
       title
       "\n\nKanban card " task-id ": read it in full with"
       " `project kanban get id=" task-id "` before starting."
       (when-not (str/blank? description) (str "\n\n" description))))

(def ^:private plan-md
  (str "# PLAN X\n\nIntro.\n\n## State\n- a\n\n"
       "## Rules for every card of this plan\n"
       "- Port 7910 is the operator's.\n- Read code through carto.\n\n"
       "### a sub-heading stays inside\n- detail\n\n"
       "## Next section\n- not a rule\n"))

(def ^:private card
  {:id "20261206143627-77e4f3e0"
   :title "[RS2-I2] card as brief"
   :description "Do, in order:\n1. worktree\n2. renderer"})

(def ^:private triple-card
  (assoc card
         :requires ["20261206143625-2539ffa3" {:check "claim-model-test" :sha "abc123"}]
         :establishes [{:check "card-brief-test" :kind :test-ns} {:check "review" :kind :verdict}]))

(def ^:private opts
  {:linked ["20261206143613-0dd38bc2" "20261206150550-69620ad8" "20261206143613-0dd38bc2"]
   :plan-id "20261206143613-0dd38bc2"
   :rules (cb/rules-section plan-md)})

(deftest dag-prompt-is-byte-identical-without-a-triple
  (doseq [[id title desc rules] [["t-1" "Do A" "details" "Work in your own worktree."]
                                 ["t-2" "Do B" nil nil]
                                 ["t-3" "Do C" "  " ""]
                                 ["t-4" "Do D" "multi\nline" "r1\nr2"]]]
    (is (= (legacy-dag-prompt id title desc rules)
           (cb/dag-prompt {:task-id id :title title :description desc :rules rules}))
        id)))

(deftest dag-prompt-renders-a-declared-triple-before-the-description
  (let [p (cb/dag-prompt {:task-id "t" :title "T" :description "D"
                          :requires ["c-1"] :establishes []})]
    (is (str/includes? p "before starting.\n\nRequires:\n- c-1\nEstablishes: none declared\n\nD"))))

(deftest rules-section-reads-the-plan-section-only
  (is (= (str "- Port 7910 is the operator's.\n- Read code through carto.\n\n"
              "### a sub-heading stays inside\n- detail")
         (cb/rules-section plan-md)))
  (is (nil? (cb/rules-section "# Plan\nno rules here")))
  (is (nil? (cb/rules-section nil)))
  (is (nil? (cb/rules-section "## Rules for every card\n\n## Next\n"))))

(deftest render-orders-its-sections
  (let [b (cb/render card opts)]
    (is (str/starts-with? b "[RS2-I2] card as brief\n\nKanban card 20261206143627-77e4f3e0 is your brief."))
    (is (str/includes? b "Requires: none declared\nEstablishes: none declared"))
    (is (str/includes? b "Linked memories: 20261206143613-0dd38bc2, 20261206150550-69620ad8\n"))
    (is (str/includes? b "Workspace: 20261206143627-77e4f3e0"))
    (is (str/includes? b "append_description=\"REPORT: <memory id>\""))
    (is (str/includes? b "(kg_refines 20261206143613-0dd38bc2)"))
    (is (str/ends-with? b "- detail"))
    (is (< (str/index-of b "Do, in order") (str/index-of b "Requires:")
           (str/index-of b "Linked memories") (str/index-of b "Workspace:")
           (str/index-of b "Report:") (str/index-of b "Rules for every card")))))

(deftest render-with-no-links-and-no-plan
  (let [b (cb/render {:id "c-9"})]
    (is (str/starts-with? b "Card c-9\n\nKanban card c-9 is your brief."))
    (is (str/includes? b "Linked memories: none"))
    (is (not (str/includes? b "Rules for every card")))
    (is (not (str/includes? b "kg_refines")))))

(deftest render-caps-the-brief-cutting-the-description-last
  (let [long-desc (str "HEAD " (apply str (repeat 12000 "x")) " TAIL")
        b (cb/render (assoc card :description long-desc) opts)]
    (is (<= (count b) cb/max-chars))
    (is (str/includes? b "HEAD "))
    (is (not (str/includes? b " TAIL")))
    (is (str/includes? b "truncated"))
    (testing "every other section survives the cut"
      (is (str/includes? b "Workspace: 20261206143627-77e4f3e0"))
      (is (str/includes? b "Report: write ONE hive memory"))
      (is (str/includes? b "- Read code through carto.")))))

(deftest render-caps-even-when-the-rest-alone-is-too-long
  (let [b (cb/render card (assoc opts :rules (apply str (repeat 11000 "r"))))]
    (is (<= (count b) cb/max-chars))
    (is (str/includes? b "truncated"))))

(golden/deftest-golden card-brief-golden
  "test/golden/hive-mcp/agent/card-brief.edn"
  {:plain       (cb/render card opts)
   :triple      (cb/render triple-card opts)
   :bare        (cb/render {:id "c-9"})
   :dag-plain   (cb/dag-prompt {:task-id "t-1" :title "Do A" :description "details"
                                :rules "Work in your own worktree."})
   :dag-triple  (cb/dag-prompt (assoc (select-keys triple-card [:requires :establishes])
                                      :task-id "t-1" :title "Do A" :description "details"))
   :truncated   (let [b (cb/render (assoc card :description (apply str (repeat 12000 "x"))) opts)]
                  {:count (count b) :tail (subs b (- (count b) 400))})})
