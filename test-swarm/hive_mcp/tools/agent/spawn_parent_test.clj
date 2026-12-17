(ns hive-mcp.tools.agent.spawn-parent-test
  "The parent a spawn is attributed to is structural, not remembered.

   Plumbing half of the spawner-addressed piggyback: `:slave/parent` is set
   from the CALLING agent when the `parent` param is absent, so a grandchild's
   shout reaches the ling that spawned it (and not the coordinator) without any
   agent having to pass `parent` by hand. hive-mcp.channel.audience-test covers
   the routing half."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.data.json :as json]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.channel.audience :as aud]
            [hive-spi.swarm.guards :as guards]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.swarm.logic :as logic]
            [hive-mcp.tools.swarm.core :as swarm-core]
            [hive-mcp.agent.provider.collect :as provider-collect]
            [hive-test.isolation :as iso]
            [hive-mcp.isolation-methods]
            [hive-mcp.test.stub.terminal-addon :as term-stub]
            [hive-mcp.context.request :as request-ctx]
            [hive-mcp.agent.executor :as executor]
            [hive-mcp.agent.ling.start-preflight :as preflight]))

(defn- coordinator-process-fixture
  "Reset the logic db and run as the coordinator process: spawn guard open,
   no swarm addon, a stub :claude terminal registered."
  [f]
  (logic/reset-db!)
  (with-redefs [swarm-core/swarm-addon-available? (constantly false)
                guards/child-ling? (constantly false)
                ;; hive-mcp ships no model default: declare the ling default
                provider-collect/agent-type-defaults
                (constantly {:provider :anthropic :model "claude-test-model"})]
    (try (term-stub/with-terminal f)
         (finally (logic/reset-db!)))))

(use-fixtures :each
  (iso/with-isolations :swarm-ds)
  coordinator-process-fixture)

(defn- spawn-ling!
  "Spawn a ling through the MCP handler; fail the test on an error response.
   The mode is pinned to the stub :claude terminal, which stands in for the
   editor and for Claude Code's folder trust, so neither the host's configured
   default spawn mode (headless on a dev box), a missing Emacs daemon, nor
   ~/.claude.json changes what runs."
  [params]
  (let [result (binding [spawn/*editor-reachable?* (constantly true)
                         preflight/*folder-trust*
                         (reify preflight/IFolderTrust
                           (trusted-roots [_] #{"/tmp/project"})
                           (checkout-root [_ _] nil))]
                 (spawn/handle-spawn (merge {:type "ling" :cwd "/tmp/project" :spawn_mode "claude"} params)))]
    (is (not (:isError result)) (str "spawn failed: " (:text result)))
    (json/read-str (:text result) :key-fn keyword)))

(deftest effective-parent-test
  (testing "an explicit parent wins over the caller"
    (is (= "ling-x" (spawn/effective-parent {:parent "ling-x" :_caller_id "ling-a"}))))
  (testing "a ling caller becomes the parent when none is given"
    (is (= "ling-a" (spawn/effective-parent {:_caller_id "ling-a"})))
    (is (= "ling-a" (spawn/effective-parent {:parent "" :_caller_id "ling-a"}))))
  (testing "a coordinator-lane caller with a SESSION becomes the parent, so the
            spawn's shouts reach that one window"
    (is (= "coordinator:1269206" (spawn/effective-parent {:_caller_id "coordinator:1269206"})))
    (is (= "coordinator:a1b2c3d4" (spawn/effective-parent {:_caller_id "coordinator:a1b2c3d4"}))))
  (testing "a coordinator-lane caller without a session leaves the spawn root-level"
    (is (nil? (spawn/effective-parent {:_caller_id "coordinator"})))
    (is (nil? (spawn/effective-parent {:_caller_id "coordinator-hive"}))))
  (testing "no caller and no parent is root-level"
    (is (nil? (spawn/effective-parent {})))
    (is (nil? (spawn/effective-parent {:_caller_id ""})))))

(deftest coordinator-spawn-stays-root-level-test
  (testing "a coordinator spawn persists no :slave/parent; its shouts reach the coordinator lane"
    (spawn-ling! {:name "ling-a" :_caller_id "coordinator-hive"})
    (let [row   (queries/get-slave "ling-a")
          shout {:agent-id "ling-a" :parent-id (:slave/parent row)}]
      (is (some? row))
      (is (nil? (:slave/parent row)))
      (is (aud/addressed-to? "coordinator-hive" shout))
      (is (not (aud/addressed-to? "ling-b" shout))))))

(deftest coordinator-session-spawn-is-parented-to-that-window-test
  (testing "a spawn from a sessioned coordinator lane persists that session as
            :slave/parent, creating the session's own row on demand, and its
            shouts reach that window and no other"
    (is (nil? (queries/get-slave "coordinator:1269206")) "no session row before the spawn")
    (spawn-ling! {:name "ling-a" :_caller_id "coordinator:1269206"})
    (let [row     (queries/get-slave "ling-a")
          session (queries/get-slave "coordinator:1269206")
          shout   {:agent-id "ling-a" :parent-id (:slave/parent row)}]
      (is (= "coordinator:1269206" (:slave/parent row)))
      (is (some? session) "the session row was created so the lookup ref resolves")
      (is (= 0 (:slave/depth session)))
      (is (aud/addressed-to? "coordinator:1269206-hive" shout))
      (is (not (aud/addressed-to? "coordinator:1343228-hive" shout)))
      (is (not (aud/addressed-to? "ling-b" shout)))))
  (testing "a second spawn from the same window reuses the session row"
    (spawn-ling! {:name "ling-b" :_caller_id "coordinator:1269206"})
    (is (= "coordinator:1269206" (:slave/parent (queries/get-slave "ling-b"))))))

(deftest ling-spawned-child-is-parented-to-the-ling-test
  (testing "a ling spawning without `parent` is recorded as :slave/parent, so the grandchild's shout stops at the ling"
    (spawn-ling! {:name "ling-a"})
    (let [parsed (spawn-ling! {:name "grandchild" :_caller_id "ling-a"})
          row    (queries/get-slave "grandchild")
          shout  {:agent-id "grandchild" :parent-id (:slave/parent row)}]
      (is (= "ling-a" (:parent parsed)))
      (is (= "ling-a" (:slave/parent row)))
      (is (aud/addressed-to? "ling-a" shout))
      (is (not (aud/addressed-to? "coordinator-hive" shout))))))

(deftest explicit-parent-still-wins-test
  (testing "an explicit parent param is not overridden by the caller"
    (spawn-ling! {:name "ling-a"})
    (spawn-ling! {:name "ling-b"})
    (spawn-ling! {:name "grandchild" :parent "ling-b" :_caller_id "ling-a"})
    (is (= "ling-b" (:slave/parent (queries/get-slave "grandchild"))))))

(deftest spawner-test
  (testing "the spawner is the caller, never the `parent` param"
    (is (= "ling-a" (spawn/spawner {:parent "ling-x" :_caller_id "ling-a"})))
    (is (= "coordinator:42" (spawn/spawner {:parent "coordinator:7" :_caller_id "coordinator:42"}))))
  (testing "an unknown or root-level caller is the empty string, whatever parent is named"
    (is (= "" (spawn/spawner {:parent "coordinator:7"})))
    (is (= "" (spawn/spawner {:parent "coordinator:7" :_caller_id ""})))
    (is (= "" (spawn/spawner {:parent "coordinator:7" :_caller_id "coordinator"})))
    (is (= "" (spawn/spawner {}))))
  (testing "a verified caller of the request in flight wins over the asserted `_caller_id`"
    (binding [request-ctx/*request-ctx* {:identity {:verified? true :caller-id "ling-v"}}]
      (is (= "ling-v" (spawn/spawner {:parent "coordinator:7" :_caller_id "ling-a"})))))
  (testing "with no `_caller_id`, the request context's caller is the spawner"
    (binding [request-ctx/*request-ctx* {:caller-id "coordinator:42"}]
      (is (= "coordinator:42" (spawn/spawner {:parent "coordinator:7"}))))))

(deftest explicit-parent-records-the-real-spawner-test
  (testing "a spawn naming another agent as parent records the CALLER as :slave/spawned-by"
    (spawn-ling! {:name "ling-a"})
    (spawn-ling! {:name "ling-b"})
    (spawn-ling! {:name "grandchild" :parent "ling-b" :_caller_id "ling-a"})
    (let [row (queries/get-slave "grandchild")]
      (is (= "ling-b" (:slave/parent row)) "routing still follows the explicit parent")
      (is (= "ling-a" (:slave/spawned-by row)))))
  (testing "an outsider session naming a member session as parent is recorded as itself"
    (spawn-ling! {:name "spoof" :parent "coordinator:1269206" :_caller_id "coordinator:999"})
    (let [row (queries/get-slave "spoof")]
      (is (= "coordinator:1269206" (:slave/parent row)))
      (is (= "coordinator:999" (:slave/spawned-by row)))))
  (testing "a caller-less spawn naming a parent records the empty spawner, not the parent"
    (spawn-ling! {:name "orphan" :parent "ling-b"})
    (is (= "" (:slave/spawned-by (queries/get-slave "orphan"))))))

;;; =============================================================================
;;; Nested headless ownership (friction 20261127230827-379a2870)
;;;
;;; A ling that spawns a child from its OWN loop reaches the handler in-JVM:
;;; no transport stamps `_caller_id`, and a future conveys thread bindings, so
;;; the coordinator request's *request-ctx* can follow the work into the pool.
;;; Both observed symptoms come from reading that ambient context — the child
;;; of a lead registered as the lead's PARENT (`coordinator:1904350`) on a
;;; single spawn, and as `nil` on a batch, where the pool thread carried
;;; nothing. The runner instead hands its trusted ToolContext :agent-id over
;;; explicitly; these tests pin that the explicit caller wins and that an
;;; absent one changes nothing.
;;; =============================================================================

(deftest ambient-context-is-not-the-nested-spawner-test
  (testing "ambient context ALONE is what misroutes a nested spawn (the bug)"
    ;; A coordinator request's context, conveyed into a pool thread by future.
    ;; Reading it is what attributed a lead's child to the lead's parent.
    (binding [request-ctx/*request-ctx*
              {:agent-id "coordinator-hive"
               :caller-id "coordinator:1904350"
               :identity {:caller-id "coordinator:1904350"
                          :claimant :server-loop :verified? true}}]
      (is (= "coordinator:1904350" (spawn/effective-parent {:type "ling"}))
          "ambient alone yields the grandparent — this is the defect")))
  (testing "a ling's own verified identity is the parent when it is what is bound"
    (binding [request-ctx/*request-ctx*
              {:agent-id "lead" :caller-id "lead"
               :identity {:caller-id "lead" :claimant :server-loop :verified? true}}]
      (is (= "lead" (spawn/effective-parent {:type "ling"})))
      (is (= "lead" (spawn/spawner {:type "ling"})))))
  (testing "an explicit parent still beats any caller"
    (binding [request-ctx/*request-ctx*
              {:agent-id "lead" :caller-id "lead"
               :identity {:caller-id "lead" :claimant :server-loop :verified? true}}]
      (is (= "ling-named" (spawn/effective-parent {:type "ling" :parent "ling-named"}))))))

(deftest absent-caller-still-roots-the-spawn-test
  (testing "a caller-less spawn is root-level"
    (is (nil? (spawn/effective-parent {:type "ling"})))
    (is (= "" (spawn/spawner {:type "ling"}))))
  (testing "an explicit parent still wins with no caller at all"
    (is (= "ling-b" (spawn/effective-parent {:type "ling" :parent "ling-b"})))))

(deftest sibling-ownership-is-distinct-and-lead-scoped-test
  (testing "two children spawned under one lead are owned by it and stay distinct"
    ;; The lead's own row must exist before it can be a lineage parent: the
    ;; grant/depth lookup reads it. Spawn it un-owned, then run the siblings
    ;; under the lead's trusted identity, exactly as the runner binds it.
    (spawn-ling! {:name "lead"})
    (binding [request-ctx/*request-ctx*
              {:agent-id "lead" :caller-id "lead"
               :identity {:caller-id "lead" :claimant :server-loop :verified? true}}]
      (let [a (spawn-ling! {:name "sib-a"})
            b (spawn-ling! {:name "sib-b"})
            row-a (queries/get-slave "sib-a")
            row-b (queries/get-slave "sib-b")]
        (is (= "lead" (:parent a)))
        (is (= "lead" (:parent b)))
        (is (not= (:agent-id a) (:agent-id b)) "siblings stay distinct agents")
        (is (= "lead" (:slave/parent row-a)))
        (is (= "lead" (:slave/parent row-b)))
        (is (= "lead" (:slave/spawned-by row-a)))
        (is (= "lead" (:slave/spawned-by row-b)))))))

(deftest executor-binds-the-explicit-caller-test
  (testing "execute-tool's explicit caller reaches the handler as the request caller"
    (let [seen (atom nil)]
      (with-redefs [hive-mcp.agent.registry/get-tool
                    (fn [_] {:handler (fn [_] (reset! seen (request-ctx/current-caller-id)) {:ok true})})]
        (hive-mcp.agent.executor/execute-tool "fake" {} "ling-lead")
        (is (= "ling-lead" @seen)
            "the runner's trusted caller is what the handler sees"))))
  (testing "and a leaked coordinator context is overridden by it"
    (let [seen (atom nil)]
      (with-redefs [hive-mcp.agent.registry/get-tool
                    (fn [_] {:handler (fn [_] (reset! seen (request-ctx/current-caller-id)) {:ok true})})]
        (binding [request-ctx/*request-ctx*
                  {:agent-id "coordinator-hive" :caller-id "coordinator:1904350"}]
          (hive-mcp.agent.executor/execute-tool "fake" {} "ling-lead"))
        (is (= "ling-lead" @seen) "explicit wins over ambient"))))
  (testing "no caller: ambient is left exactly as it was (external-client parity)"
    (let [seen (atom :unset)]
      (with-redefs [hive-mcp.agent.registry/get-tool
                    (fn [_] {:handler (fn [_] (reset! seen (request-ctx/current-caller-id)) {:ok true})})]
        (hive-mcp.agent.executor/execute-tool "fake" {})
        (is (nil? @seen) "nothing bound, nothing invented")))))
