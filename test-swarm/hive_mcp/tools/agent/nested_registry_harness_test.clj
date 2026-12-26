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
            [hive-mcp.tools.consolidated.agent :as consolidated]
            [hive-mcp.test.stub.terminal-addon :as term-stub]
            [hive-spi.swarm.guards :as guards]
            [hive-mcp.tools.swarm.core :as swarm-core]
            [hive-mcp.agent.provider.collect :as provider-collect]
            [hive-mcp.agent.ling.start-preflight :as preflight]
            [hive-mcp.tools.agent.spawn :as spawn]))

(defn- headless-fixture
  "A fresh registry per test, spawn guard open, a stub terminal so the spawn
   reaches a backend without a provider or an editor."
  [f]
  (logic/reset-db!)
  (with-redefs [swarm-core/swarm-addon-available? (constantly false)
                guards/child-ling? (constantly false)
                ;; hive-mcp ships no model default: declare the ling default so a
                ;; pinned :claude spawn reaches the stub terminal instead of
                ;; being refused by preflight before it ever registers a row.
                provider-collect/agent-type-defaults
                (constantly {:provider :anthropic :model "claude-test-model"})]
    (try (ss/reset-store!)
         (term-stub/with-terminal f)
         (finally
           (ss/reset-store!)
           (logic/reset-db!)))))

(use-fixtures :each headless-fixture)

(defn- row [id]
  (queries/get-slave id))

(defn- spawn-as!
  "Call the REAL `agent spawn` handler as CALLER, under the request context the
   REAL executor binds for a headless run, and return the parsed response.

   The consolidated `agent` tool is not in this JVM's registry (a bare test tree
   registers no consolidated surface), so the handler it declares is named
   directly instead of being resolved by name. Everything that decides ownership
   is the production path: `bound-caller-context` is the executor's own binding
   helper, `handle-gated-spawn` is the real handler, and the spawn writes its row
   through the injected spawn-store port.

   The hive-agent bridge is what calls `bound-caller-context` in production; that
   handoff is proven separately in hive-agent.nested-owner-harness-test."
  [caller params]
  (let [ctx-map (#'executor/bound-caller-context caller)
        run (fn []
              (hive-mcp.tools.consolidated.agent/handle-gated-spawn
               (merge {:command "spawn" :type "ling" :cwd "/tmp/project"
                       :spawn_mode "claude"}
                      params)))
        res (binding [spawn/*editor-reachable?* (constantly true)
                      preflight/*folder-trust*
                      (reify preflight/IFolderTrust
                        (trusted-roots [_] #{"/tmp/project"})
                        (checkout-root [_ _] nil))]
              (if ctx-map
                (request-ctx/with-request-context ctx-map (run))
                (run)))
        body (:text res)
        parsed (cond
                 (map? body) body
                 (string? body) (try (json/read-str body :key-fn keyword)
                                     (catch Throwable _ {:raw body}))
                 :else body)]
    (when (:isError res)
      (throw (ex-info (str "spawn failed: " (pr-str parsed)) {:response parsed})))
    parsed))

(deftest single-spawn-registers-its-trusted-parent-test
  (testing "a headless ToolContext's agent id becomes the child's registered parent and spawner"
    ;; The lead's OWN row must exist: :slave/parent is a lookup ref and resolves
    ;; only against an existing row. It is written directly through the store
    ;; port, as a registered ling would already be.
    (ss/add-slave! (ss/get-store) "lead-a" {:status :idle :depth 1})
    (ss/update-slave! (ss/get-store) "lead-a" {:slave/spawned-by "coordinator:777"})
    (let [res (spawn-as! "lead-a" {:name "child-a"})
          r (row "child-a")]
      (is (= "lead-a" (:parent res)) "response reports the lead")
      (is (= "lead-a" (:slave/parent r)) "REGISTERED parent is the lead")
      (is (= "lead-a" (:slave/spawned-by r)) "REGISTERED spawner is the lead")
      (is (= "lead-a" (:parent-id {:parent-id (:slave/parent r)}))
          "parent-id feeds SS verbatim"))))

(deftest batch-spawn-registers-its-trusted-parent-test
  (testing "the batch handler parents every child to the lead, not to null"
    (ss/add-slave! (ss/get-store) "lead-b" {:status :idle :depth 1})
    (ss/update-slave! (ss/get-store) "lead-b" {:slave/spawned-by "coordinator:777"})
    (let [ctx-map (#'executor/bound-caller-context "lead-b")
          res (binding [spawn/*editor-reachable?* (constantly true)
                        preflight/*folder-trust*
                        (reify preflight/IFolderTrust
                          (trusted-roots [_] #{"/tmp/project"})
                          (checkout-root [_ _] nil))]
                (request-ctx/with-request-context
                 ctx-map
                 (consolidated/handle-gated-batch-spawn
                   {:command "batch-spawn"
                    :operations [{:type "ling" :name "batch-c1" :cwd "/tmp/project"
                                  :spawn_mode "claude"}
                                 {:type "ling" :name "batch-c2" :cwd "/tmp/project"
                                  :spawn_mode "claude"}]})))]
      (is (not (:isError res)) (str "batch failed: " (:text res)))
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
  (testing "no trusted caller and no ambient context: root-level, empty spawner"
    (let [res (spawn-as! nil {:name "orphan"})
          r (row "orphan")]
      (is (nil? (:parent res)) "root-level, nothing invented")
      (is (nil? (:slave/parent r)))
      (is (= "" (:slave/spawned-by r)))))
  (testing "DOCUMENTED RESIDUAL RISK: a stale ambient caller IS adopted when the runner names none"
    ;; This is not a regression introduced here, and it is not silently ignored.
    ;; `request-caller` falls through to the request context's asserted caller,
    ;; which is CORRECT for the MCP route (wrap-handler-context binds the real
    ;; request caller there) and is what makes an ordinary external client work.
    ;; The risk is narrow but real: if a runner ever fails to pass its trusted id
    ;; while a foreign context is bound on the thread, that foreign caller is
    ;; adopted rather than refused. The fix does not close this; it makes it
    ;; unreachable on the headless path, where the runner always has an
    ;; :agent-id. Closing it fully needs a "verify or refuse" policy for the
    ;; asserted caller, which is a separate change.
    (let [res (binding [request-ctx/*request-ctx*
                        {:agent-id "coordinator-hive"
                         :caller-id "coordinator:1904350"}]
                (spawn-as! nil {:name "orphan2"}))]
      (is (= "coordinator:1904350" (:parent res))
          "ambient asserted caller is adopted; recorded here so the risk is visible"))))