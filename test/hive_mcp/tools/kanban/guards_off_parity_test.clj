(ns hive-mcp.tools.kanban.guards-off-parity-test
  "With the card-triple guards OFF the merge must not change what is written:
   the stored content and tags of kanban create, claim, move, steal, release,
   transfer and of memory add with `check:` and `sha:` tags are the entries
   origin/staging wrote. One test per verb, comparing the whole stored entry,
   timestamps aside (defect D of the 2026-12-27 review)."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.walk :as walk]
            [hive-mcp.test.stub.evidence-world :as w]
            [hive-mcp.test.stub.memory-store :as ms]
            [hive-mcp.tools.memory.crud :as crud]
            [hive-mcp.tools.memory-kanban :as mk]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private ts-re #"\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}[+-]\d{4}")

(defn- parsed
  "Kanban content is stored as JSON text; read it back so the entry compares
   as data. Anything else is returned as it is."
  [c]
  (if (and (string? c) (str/starts-with? (str/triml c) "{"))
    (json/read-str c :key-fn keyword)
    c))

(defn- stored
  "The stored entry as it is compared here: the clock and hash fields dropped,
   JSON content read back, every kanban timestamp the placeholder `<ts>`."
  [entry]
  (walk/postwalk (fn [v] (if (and (string? v) (re-matches ts-re v)) "<ts>" v))
                 (-> (dissoc entry :created :updated :expires :content-hash)
                     (update :content parsed)
                     (update :tags vec))))



(deftest off-create-writes-the-staging-entry
  (w/with-world (w/ling "ling-a") {:on? false}
    (fn [store]
      (w/as "ling-a" (fn [] (mk/handle-mem-kanban-create
                             {:title "T" :description "D" :directory "/tmp" :project_id "p"
                              :reserved_id "20261227000000-cccc0001"})))
      (is (= {:id              "20261227000000-cccc0001"
              :type            "note"
              :project-id      "p"
              :tags            ["kanban" "todo" "priority-medium" "scope:project:p"
                                "agent:ling-a" "agent-session:ling-a" "agent-verified"]
              :content         {:task-type "kanban" :title "T" :status "todo" :priority "medium"
                                :created "<ts>" :started nil :context nil :description "D"}
              :duration        "permanent"
              :abstraction-level 2
              :knowledge-gaps  []}
             (stored (get (ms/entries store) "20261227000000-cccc0001")))))))

(deftest off-claim-writes-the-staging-entry
  (w/with-world (w/ling "ling-a") {:on? false}
    (fn [store]
      (w/seed-card! store "card-p1")
      (w/as "ling-a" #(w/take! "card-p1"))
      (is (= {:id         "card-p1"
              :type       "note"
              :project-id "p"
              :tags       ["kanban" "doing" "priority-medium" "scope:project:p"]
              :content    {:task-type "kanban" :title "card-p1" :status "doing" :priority "medium"
                           :sha "s1" :establishes [{:check "unit"}]
                           :started "<ts>"
                           :claim {:owner "ling-a" :since "<ts>"}}}
             (stored (get (ms/entries store) "card-p1")))))))

(deftest off-move-writes-the-staging-entry
  (w/with-world (w/ling "ling-a") {:on? false}
    (fn [store]
      (w/seed-card! store "card-m1")
      (w/as "ling-a" #(w/take! "card-m1"))
      (w/as "ling-a" #(w/update! {:task_id "card-m1" :new_status "review"}))
      (is (= {:id         "card-m1"
              :type       "note"
              :project-id "p"
              :tags       ["kanban" "review" "priority-medium" "scope:project:p"]
              :content    {:task-type "kanban" :title "card-m1" :status "review" :priority "medium"
                           :sha "s1" :establishes [{:check "unit"}]
                           :started "<ts>"
                           :claim {:owner "ling-a" :since "<ts>"}}}
             (stored (get (ms/entries store) "card-m1")))))))

(deftest off-steal-writes-the-staging-entry
  (w/with-world (merge (w/ling "ling-a") (w/ling "ling-b")) {:on? false}
    (fn [store]
      (w/seed-card! store "card-s1")
      (w/as "ling-a" #(w/take! "card-s1"))
      (w/as "ling-b" #(w/update! {:task_id "card-s1" :new_status "inprogress" :steal_claim true}))
      (is (= {:id         "card-s1"
              :type       "note"
              :project-id "p"
              :tags       ["kanban" "doing" "priority-medium" "scope:project:p"]
              :content    {:task-type "kanban" :title "card-s1" :status "doing" :priority "medium"
                           :sha "s1" :establishes [{:check "unit"}]
                           :started "<ts>"
                           :claim {:owner "ling-b" :since "<ts>"}}}
             (stored (get (ms/entries store) "card-s1")))))))

(deftest off-release-writes-the-staging-entry
  (w/with-world (w/ling "ling-a") {:on? false}
    (fn [store]
      (w/seed-card! store "card-r1" :status "doing" :claim {:owner "ling-a" :since "t0"})
      (w/as "ling-a" #(mk/handle-mem-kanban-release {:task_id "card-r1" :expected_owner "ling-a"}))
      (is (= {:id         "card-r1"
              :type       "note"
              :project-id "p"
              :tags       ["kanban" "doing" "priority-medium" "scope:project:p"]
              :content    {:task-type "kanban" :title "card-r1" :status "doing" :priority "medium"
                           :sha "s1" :establishes [{:check "unit"}]}}
             (stored (get (ms/entries store) "card-r1")))))))

(deftest off-transfer-writes-the-staging-entry
  (w/with-world (merge (w/ling "ling-a") (w/ling "ling-b")) {:on? false}
    (fn [store]
      (w/seed-card! store "card-t1" :status "doing" :claim {:owner "ling-a" :since "t0"})
      (w/as "ling-a" #(mk/handle-mem-kanban-transfer {:task_id "card-t1" :expected_owner "ling-a"
                                                      :new_owner "ling-b"}))
      (is (= {:id         "card-t1"
              :type       "note"
              :project-id "p"
              :tags       ["kanban" "doing" "priority-medium" "scope:project:p"]
              :content    {:task-type "kanban" :title "card-t1" :status "doing" :priority "medium"
                           :sha "s1" :establishes [{:check "unit"}]
                           :claim {:owner "ling-b" :since "<ts>"}}}
             (stored (get (ms/entries store) "card-t1")))))))

(deftest off-memory-add-with-check-and-sha-tags-writes-the-staging-entry
  (w/with-world (w/ling "ling-a") {:on? false}
    (fn [store]
      (w/as "ling-a" (fn [] (crud/handle-add
                             {:type "note" :reserved_id "20261227000000-dddd0001"
                              :content "report" :directory "/tmp"
                              :tags ["check:unit" "sha:s1" "scope:project:p"]})))
      (is (= {:id                "20261227000000-dddd0001"
              :type              "note"
              :project-id        "p"
              :tags              ["check:unit" "sha:s1" "scope:project:p" "agent:ling-a"
                                  "agent-session:ling-a" "agent-verified"]
              :content           "report"
              :duration          "long"
              :abstraction-level 2
              :knowledge-gaps    []}
             (stored (get (ms/entries store) "20261227000000-dddd0001")))))))
