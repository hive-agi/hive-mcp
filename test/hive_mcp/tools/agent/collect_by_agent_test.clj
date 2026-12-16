(ns hive-mcp.tools.agent.collect-by-agent-test
  "agent collect with agent_id alone collects that agent's latest task.
   Task lookup is a stub port; the result comes from the JVM journal."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [hive-mcp.tools.agent.lifecycle :as lifecycle]
            [hive-mcp.tools.swarm.channel :as channel]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))

(deftest latest-task-id-is-the-newest-started
  (is (nil? (lifecycle/latest-task-id [])))
  (is (= "t2" (lifecycle/latest-task-id
               [{:task/id "t1" :task/started-at (java.util.Date. 10)}
                {:task/id "t2" :task/started-at (java.util.Date. 30)}
                {:task/id "t3" :task/started-at (java.util.Date. 20)}]))))

(deftest agent-id-alone-collects-the-latest-task
  (let [older (str "task-old-" (random-uuid))
        newer (str "task-new-" (random-uuid))
        tasks {"ling-1" [{:task/id older :task/started-at (java.util.Date. 1)}
                         {:task/id newer :task/started-at (java.util.Date. 2)}]}
        tasks-for #(get tasks %)]
    (channel/record-task-result! newer {:status "completed" :result "done"})
    (testing "agent_id alone resolves to the newest task"
      (is (= newer (:task_id (body (lifecycle/handle-collect tasks-for {:agent_id "ling-1"}))))))
    (testing "task_id still wins"
      (channel/record-task-result! older {:status "completed" :result "older"})
      (is (= older (:task_id (body (lifecycle/handle-collect tasks-for {:agent_id "ling-1" :task_id older}))))))
    (testing "an agent with no task, and no ids at all, are MCP errors"
      (is (:isError (lifecycle/handle-collect tasks-for {:agent_id "ghost"})))
      (is (:isError (lifecycle/handle-collect tasks-for {}))))))

(deftest current-run-tasks-bounds-by-spawn-time
  (let [old (java.util.Date. 1000)
        at-spawn (java.util.Date. 5000)
        after (java.util.Date. 6000)
        tasks [{:task/id "old" :task/started-at old}
               {:task/id "at-spawn" :task/started-at at-spawn}
               {:task/id "after" :task/started-at after}
               {:task/id "undated"}]]
    (testing "only tasks started at or after the spawn time are current"
      (is (= ["at-spawn" "after"]
             (mapv :task/id (lifecycle/current-run-tasks tasks at-spawn)))))
    (testing "a nil spawn time does not bound (legacy rows without the timestamp)"
      (is (= ["old" "at-spawn" "after" "undated"]
             (mapv :task/id (lifecycle/current-run-tasks tasks nil)))))
    (testing "no spawn time matches a task that is nil"
      (is (= [] (lifecycle/current-run-tasks nil at-spawn))))))

(deftest a-reused-name-does-not-collect-the-previous-runs-task
  (let [old-task (str "task-old-" (random-uuid))
        tasks {"ling-reused" [{:task/id old-task :task/started-at (java.util.Date. 1000)}]}
        tasks-for #(get tasks %)
        spawned-at-for (constantly (java.util.Date. 5000))]
    (channel/record-task-result! old-task {:status "completed" :result "stale"})
    (testing "a newer spawn with no task yet answers no task for the current run, not the old result"
      (let [resp (lifecycle/handle-collect tasks-for spawned-at-for {:agent_id "ling-reused"})
            b (body resp)]
        (is (not (:isError resp)) (:text resp))
        (is (nil? (:task_id b)) (str "must not collect the old run's task: " (:text resp)))
        (is (= "no task yet for the current run of ling-reused" (:message b)) (:text resp))))))

(def ^:private row-spawn-time
  "The private registry-row spawn-time reading, driven directly so the
   restored-row rule is tested without a registry."
  (var-get #'lifecycle/row-spawn-time))

(deftest a-restored-row-without-created-at-does-not-hide-the-current-task
  (testing "a ling restored by swarm.sync carries the RESTORE time as
            :slave/created-at (or none), so the bound must come from
            :slave/spawned-at, else an unbounded lookup"
    (let [restored-no-created {:slave/id "ling-r1" :slave/restored-at (java.util.Date. 9000)
                               :slave/created-at (java.util.Date. 9000)}
          restored-with-spawn {:slave/id "ling-r2" :slave/restored-at (java.util.Date. 9000)
                               :slave/created-at (java.util.Date. 9000)
                               :slave/spawned-at 4000}
          plain {:slave/id "ling-p" :slave/created-at (java.util.Date. 3000)}]
      (is (nil? (row-spawn-time restored-no-created))
          "a restored row with no spawned-at is unbounded, never the restore time")
      (is (= 4000 (row-spawn-time restored-with-spawn))
          "spawned-at wins over both created-at and restored-at")
      (is (= (java.util.Date. 3000) (row-spawn-time plain))
          "a plain row still bounds by created-at")))
  (testing "the restored ling's real task, started before the restore, is collected"
    (let [task (str "task-restored-" (random-uuid))
          tasks {"ling-r1" [{:task/id task :task/started-at (java.util.Date. 5000)}]}
          tasks-for #(get tasks %)
          ;; row-spawn-time of a restored row without spawned-at is nil →
          ;; handle-collect is unbounded and finds the task.
          spawned-at-for (fn [_] (row-spawn-time {:slave/id "ling-r1"
                                                  :slave/restored-at (java.util.Date. 9000)
                                                  :slave/created-at (java.util.Date. 9000)}))]
      (channel/record-task-result! task {:status "completed" :result "survived"})
      (let [resp (lifecycle/handle-collect tasks-for spawned-at-for {:agent_id "ling-r1"})]
        (is (not (:isError resp)) (:text resp))
        (is (= task (:task_id (body resp))) (:text resp))))))
