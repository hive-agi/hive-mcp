(ns hive-mcp.tools.agent.nested-registry-harness-test
  "Nested ownership through the REAL registry and REAL Sixth Sense routing.

   card 20261127234343-21b60677, friction 20261127230827-379a2870.

   The earlier harness proved the bridge binding with an executor recorder. That
   does not cover the registry or the SS path, so this file does: it feeds a
   headless ToolContext through the REAL executor (execute-tool) into the REAL
   single and batch spawn handlers, and reads back the ACTUAL registered row.

   Seams, no with-redefs (axiom 20260823190001-79e1534b):
   - the registry is the injectable spawn-store port (`set-store!`), so the row
     is read through the same port the spawner wrote it through;
   - the provider is inert because the terminal stub is registered and
     `agent-type-defaults` is not consulted for a pinned claude mode;
   - SS routing is `hive-mcp.channel.audience/addressed-to?`, which is pure over
     an already-read row, so no broker or daemon is involved.

   Nothing here touches live Hive: the store is per-test and reset, and no
   process is started."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.data.json :as json]
            [hive-mcp.agent.executor :as executor]
            [hive-mcp.agent.ling.spawn-store :as ss]
            [hive-mcp.channel.audience :as aud]
            [hive-mcp.context.request :as request-ctx]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.swarm.logic :as logic]
            [hive-mcp.test.stub.terminal-addon :as term-stub]
            [hive-spi.swarm.guards :as guards]
            [hive-mcp.tools.swarm.core :as swarm-core]))

(defn- headless-fixture
  "A fresh registry per test, spawn guard open, a stub terminal so the spawn
   reaches a backend without a provider or an editor."
  [f]
  (logic/reset-db!)
  (with-redefs [swarm-core/swarm-addon-available? (constantly false)
                guards/child-ling? (constantly false)]
    (try (ss/reset-store!)
         (term-stub/with-terminal f)
         (finally
           (ss/reset-store!)
           (logic/reset-db!)))))

(use-fixtures :each headless-fixture)

(defn- row [id]
  (queries/get-slave id))

(defn- spawn-as!
  "Call the REAL `agent spawn` handler as CALLER, through the REAL executor, the
   way a headless ling reaches it. Returns the parsed spawn response."
  [caller params]
  (let [res (executor/execute-tool
             "agent"
             (merge {:command "spawn" :type "ling" :cwd "/tmp/project"
                     :spawn_mode "claude"}
                    params)
             caller)]
    (is (:success res) (str "spawn via executor failed: " (:error res)))
    (let [r (:result res)]
      (cond
        (map? r) r
        (string? r) (json/read-str r :key-fn keyword)
        :else r))))

(deftest single-spawn-registers-its-trusted-parent-test
  (testing "a headless ToolContext's agent id becomes the child's registered parent and spawner"
    (spawn-as! "lead-a" {:name "lead-row-a"})
    (let [res (spawn-as! "lead-a" {:name "child-a"})
          r (row "child-a")]
      (is (= "lead-a" (:parent res)) "response reports the lead")
      (is (= "lead-a" (:slave/parent r)) "REGISTERED parent is the lead")
      (is (= "lead-a" (:slave/spawned-by r)) "REGISTERED spawner is the lead"))))

(deftest batch-spawn-registers-its-trusted-parent-test
  (testing "the batch handler parents every child to the lead, not to null"
    (spawn-as! "lead-b" {:name "lead-row-b"})
    (let [res (executor/execute-tool
               "agent"
               {:command "batch-spawn"
                :operations [{:type "ling" :name "batch-c1" :cwd "/tmp/project"
                              :spawn_mode "claude"}
                             {:type "ling" :name "batch-c2" :cwd "/tmp/project"
                              :spawn_mode "claude"}]}
               "lead-b")]
      (is (:success res) (str "batch failed: " (:error res)))
      (doseq [id ["batch-c1" "batch-c2"]]
        (testing id
          (is (= "lead-b" (:slave/parent (row id)))
              (str id " registered under the lead, not null"))
          (is (= "lead-b" (:slave/spawned-by (row id)))))))))

(deftest sixth-sense-routing-test
  (testing "the lead observes its child, the ancestor observes transitively, siblings do not"
    (spawn-as! "coordinator:777" {:name "lead-c"})
    (spawn-as! "lead-c" {:name "kid-1"})
    (spawn-as! "lead-c" {:name "kid-2"})
    (let [kid-1 {:agent-id "kid-1" :parent-id (:slave/parent (row "kid-1"))}
          kid-2 {:agent-id "kid-2" :parent-id (:slave/parent (row "kid-2"))}
          lead {:agent-id "lead-c" :parent-id (:slave/parent (row "lead-c"))}]
      (is (aud/addressed-to? "lead-c" kid-1) "direct: the lead sees kid-1")
      (is (aud/addressed-to? "lead-c" kid-2) "direct: the lead sees kid-2")
      (is (not (aud/addressed-to? "kid-2" kid-1))
          "sibling exclusion: kid-2 does not receive ki-1's shout")
      (is (aud/addressed-to? "coordinator:777" lead) "ancestor: coordinator sees its lead")
      (testing "and the lead is rooted at the coordinator session that spawned it"
        (is (= "coordinator:777" (:slave/parent (row "lead-c"))))))))

(deftest root-and-absent-caller-test
  (testing "no trusted caller: the child is root-level and records the empty spawner"
    (let [res (spawn-as! nil {:name "orphan"})
          r (row "orphan")]
      (is (nil? (:parent res)) "root-level, nothing invented")
      (is (nil? (:slave/parent r)))
      (is (= "" (:slave/spawned-by r)))))
  (testing "a stale ambient context is not adopted when no caller is trusted"
    (let [res (binding [request-ctx/*request-ctx*
                        {:agent-id "coordinator-hive"
                         :caller-id "coordinator:1904350"}]
                (spawn-as! nil {:name "orphan2"}))]
      (is (nil? (:parent res))
          "a stale coordinator lane does not become the parent"))))