(ns hive-mcp.crystal.wrap-status-attribution-test
  "Kanban 20261214102140-0d437abb: frictions 20261111164758-6e898c22 (list the
   cards the wrap moved), 20261128020801-2dbd2b4a (wrap correlation id with a
   non-consuming status) and 20261112112124-11ce1405 (the synthesis describes
   the calling session, not another live one). Everything here runs on fakes:
   no real session wrap, no store."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [hive-mcp.crystal.harvest.collect :as collect]
            [hive-mcp.events.handlers.crystal :as handler]
            [hive-mcp.tools.consolidated.session :as session]
            [hive-mcp.tools.crystal :as crystal]
            [hive-mcp.tools.memory.scope :as scope]))

(def ^:private lineage #{"coordinator:AAA" "ling-a1"})

;; --- friction 11ce1405: attribution -----------------------------------------

(deftest authored-by-lineage-reads-agent-and-session-tags
  (is (true? (collect/authored-by-lineage? {:tags ["note" "agent:ling-a1"]} lineage)))
  (is (true? (collect/authored-by-lineage?
              {:tags ["agent:coordinator" "agent-session:coordinator:AAA"]} lineage)))
  (is (false? (collect/authored-by-lineage?
               {:tags ["agent:coordinator" "agent-session:coordinator:BBB"]} lineage))
      "the shared coordinator role attributes nothing; the session tag decides")
  (is (false? (collect/authored-by-lineage? {:tags []} lineage)))
  (is (false? (collect/authored-by-lineage? nil lineage))))

(deftest scope-helpers-drop-other-sessions-rows
  (let [mv (fn [id agent to] {:kanban-movement/id id :kanban-movement/task-id id
                              :kanban-movement/agent-id agent :kanban-movement/to to
                              :kanban-movement/from "todo"})
        h  {:movements [(mv "c1" "coordinator:AAA" "done")
                        (mv "c2" "coordinator:BBB" "done")
                        (mv "c3" nil "done")
                        (mv "c4" "ling-a1" "inprogress")]
            :count 4 :transitions {}}]
    (testing "movements: only the lineage's, count and transitions recomputed"
      (let [r (collect/scope-kanban-movements h lineage)]
        (is (= ["c1" "c4"] (mapv :kanban-movement/id (:movements r))))
        (is (= 2 (:count r)))
        (is (= {"todo->done" 1 "todo->inprogress" 1} (:transitions r)))))
    (testing "a nil lineage is no scoping"
      (is (= h (collect/scope-kanban-movements h nil))))
    (testing "completed tasks: DataScript rows by agent, Chroma notes by tag"
      (let [t {:tasks [{:id "d1" :agent-id "ling-a1" :source :datascript}
                       {:id "d2" :agent-id "coordinator:BBB" :source :datascript}
                       {:id "k1" :tags ["agent-session:coordinator:AAA"] :source :chroma}
                       {:id "k2" :tags ["agent:coordinator"] :source :chroma}]
               :count 4}
            r (collect/scope-task-harvest t lineage)]
        (is (= #{"d1" "k1"} (set (map :id (:tasks r)))))
        (is (= 2 (:count r)))
        (is (= 0 (:count (collect/scope-task-harvest t #{"nobody"}))))))
    (testing "kanban activity"
      (let [r (collect/scope-kanban-activity
               {:tasks-completed [{:id "a" :agent-id "ling-a1"} {:id "b" :agent-id "x"}]
                :completed-count 2}
               lineage)]
        (is (= 1 (:completed-count r)))))))

;; --- friction 6e898c22: cards moved ------------------------------------------

(deftest moved-cards-lists-what-the-count-counts
  (is (= [{:id "c1" :from "todo" :to "done" :title "T1"}
          {:id "c9" :from nil :to "todo" :title nil}]
         (collect/moved-cards
          {:movements [{:kanban-movement/task-id "c1" :kanban-movement/from "todo"
                        :kanban-movement/to "done" :kanban-movement/title "T1"}
                       {:kanban-movement/task-id "c9" :kanban-movement/to "todo"}]})))
  (is (= [] (collect/moved-cards nil))))

(deftest wrap-notify-carries-and-shouts-the-cards
  (let [cards [{:id "c1" :from "todo" :to "done"} {:id "c2" :from nil :to "todo"}]
        data  (crystal/wrap-notify-data "coordinator:AAA" {:cards-moved cards}
                                        {:summary-id "s1"} "proj-a" {})
        fx    (handler/handle-crystal-wrap-notify
               {} [:crystal/wrap-notify (assoc data :stats {:kanban-closures 1})])]
    (is (= cards (:cards-moved data)))
    (is (= cards (get-in fx [:shout :data :cards-moved])))
    (is (re-find #"\[kanban moved: c1 todo->done, c2 new->todo\]"
                 (get-in fx [:shout :data :message])))
    (testing "no movement, no suffix"
      (is (nil? (handler/cards-moved-suffix []))))))

;; --- friction 2dbd2b4a: correlation id + non-consuming status ----------------

(defn- parse [r] (json/read-str (:text r) :key-fn keyword))

(deftest wrap-answers-an-id-and-status-reads-without-consuming
  (let [done (promise)]
    (with-redefs [scope/get-current-project-id (fn ([] "global") ([_] "proj-a"))
                  crystal/handle-wrap-crystallize
                  (fn [_] (deliver done true)
                    {:type "text"
                     :text (json/write-str {:summary-id "sum-9" :project-id "proj-a"
                                            :cards-moved [{:id "c1" :to "done"}]})})]
      (let [r (parse (session/handle-wrap {:directory "/tmp/x" :agent_id "ling-7"}))
            id (:wrap-id r)]
        (is (= "wrap-started" (:status r)))
        (is (re-matches #"wrap-[0-9a-f]{12}" id))
        (is (true? (deref done 3000 false)))
        (loop [n 0]
          (when (and (< n 50) (not= "done" (some-> (parse (session/handle-wrap-status {:wrap_id id}))
                                                   :state)))
            (Thread/sleep 50) (recur (inc n))))
        (let [s1 (parse (session/handle-wrap-status {:wrap_id id}))
              s2 (parse (session/handle-wrap-status {:wrap_id id}))]
          (is (true? (:found? s1)))
          (is (= "done" (:state s1)))
          (is (= "sum-9" (:summary-id s1)))
          (is (= [{:id "c1" :to "done"}] (:cards-moved s1)))
          (is (= s1 s2) "reading twice changes nothing: status does not consume"))))))

(deftest wrap-status-of-unknown-or-missing-id
  (is (false? (:found? (parse (session/handle-wrap-status {:wrap_id "wrap-nope"})))))
  (is (:isError (session/handle-wrap-status {}))))

(deftest wrap-outcome-never-throws-on-a-malformed-body
  (is (= {:error? true :message "boom"}
         (session/wrap-outcome {:isError true :text "boom"})))
  (is (false? (:error? (session/wrap-outcome {:text "{}"}))))
  (is (false? (:error? (session/wrap-outcome nil)))))
