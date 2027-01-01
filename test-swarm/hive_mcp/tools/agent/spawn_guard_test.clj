(ns hive-mcp.tools.agent.spawn-guard-test
  "Tests for spawn handler defense-in-depth guard.

   Verifies that child lings (HIVE_MCP_ROLE=child-ling) cannot spawn
   agents, preventing recursive self-call chains.

   Test Coverage:
   1. Guard denies spawn for child lings
   2. Guard allows spawn for coordinator (normal path)
   3. Error message includes role, depth, and guidance
   4. Guard works with batch-spawn routing
   5. Guard logs violation with correct metadata"
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.data.json :as json]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-spi.swarm.guards :as guards]
            [hive-mcp.agent.protocol :as proto]
            [hive-mcp.swarm.datascript.connection :as conn]
            [hive-mcp.swarm.logic :as logic]
            [hive-mcp.tools.swarm.core :as swarm-core]
            [hive-mcp.agent.provider.collect :as provider-collect]
            [hive-test.isolation :as iso]
            [hive-mcp.isolation-methods]
            [hive-mcp.test.stub.headless-backend :as headless-stub]
            [clojure.string :as str]))

;; =============================================================================
;; Test Fixtures
;; =============================================================================

(defn- logic-and-redefs-fixture
  "Reset logic db, stub swarm-addon-available?, and declare the ling default
   this test's config would carry (hive-mcp ships no model default)."
  [f]
  (logic/reset-db!)
  (with-redefs [swarm-core/swarm-addon-available? (constantly false)
                provider-collect/agent-type-defaults
                (constantly {:provider :anthropic :model "claude-test-model"})]
    (try (f) (finally (logic/reset-db!)))))

(defn- headless-backend-fixture
  "Register a recording stub headless backend through the headless-registry
   port for the test, restoring the prior registry after.

   The default spawn mode is :headless and every headless backend is
   addon-contributed, so a cold test JVM resolves no strategy for it and every
   allowed spawn fails with \"No strategy registered for mode: :headless\".
   The stub registers at high priority, so `resolve-default-backend` picks it."
  [f]
  (headless-stub/with-backend* :test-headless (headless-stub/->backend :test-headless) f))

(use-fixtures :each
  (iso/with-isolations :swarm-ds)
  headless-backend-fixture
  logic-and-redefs-fixture)

;; =============================================================================
;; Helper Functions
;; =============================================================================

(defn parse-response
  "Parse JSON response from handler."
  [result]
  (when-not (:isError result)
    (json/read-str (:text result) :key-fn keyword)))

;; =============================================================================
;; Spawn Guard — Denial Tests (child-ling? = true)
;; =============================================================================

(deftest test-spawn-guard-denies-ling-spawn-from-child
  (testing "child ling is denied from spawning a ling"
    (with-redefs [guards/child-ling? (constantly true)
                  guards/get-role    (constantly "child-ling")
                  guards/ling-depth  (constantly 1)]
      (let [result (spawn/handle-spawn {:type "ling"
                                        :name "recursive-ling"
                                        :cwd "/tmp/project"})]
        (is (:isError result)
            "Spawn should be denied for child lings")
        (is (re-find #"SPAWN DENIED" (:text result))
            "Error should contain SPAWN DENIED")))))

(deftest test-spawn-guard-denies-at-depth-2
  (testing "child ling at depth 2 is denied"
    (with-redefs [guards/child-ling? (constantly true)
                  guards/get-role    (constantly "child-ling")
                  guards/ling-depth  (constantly 2)]
      (let [result (spawn/handle-spawn {:type "ling" :cwd "/tmp"})]
        (is (:isError result))
        (is (re-find #"depth=2" (:text result))
            "Error message should include current depth")))))

(deftest test-spawn-guard-denies-before-type-validation
  (testing "guard fires before type validation (invalid type still gets guard error)"
    (with-redefs [guards/child-ling? (constantly true)
                  guards/get-role    (constantly "child-ling")
                  guards/ling-depth  (constantly 1)]
      (let [result (spawn/handle-spawn {:type "invalid" :cwd "/tmp"})]
        ;; Should get SPAWN DENIED, not the type validation error
        (is (:isError result))
        (is (re-find #"SPAWN DENIED" (:text result))
            "Guard should fire before type validation")
        (is (not (re-find #"type must be one of" (:text result)))
            "Type validation should NOT have been reached")))))

;; =============================================================================
;; Spawn Guard — Allow Tests (child-ling? = false)
;; =============================================================================

(deftest test-spawn-guard-allows-coordinator-ling-spawn
  (testing "coordinator (non-child) can spawn lings normally"
    ;; The default spawn mode is :headless and every headless backend is
    ;; addon-contributed; `headless-backend-fixture` registers the stub one.
    (with-redefs [guards/child-ling? (constantly false)]
      (let [result (spawn/handle-spawn {:type "ling"
                                        :name "coord-ling-1"
                                        :cwd "/tmp/project"})
            parsed (parse-response result)]
        (is (not (:isError result))
            (str "Coordinator should be allowed to spawn, got: " (:text result)))
        (is (:success parsed))
        ;; The stub backend names its process slave-<requested id>.
        (is (= "slave-coord-ling-1" (:agent-id parsed)))))))

(deftest test-spawn-guard-allows-coordinator-type-validation
  (testing "coordinator reaches type validation for invalid types"
    (with-redefs [guards/child-ling? (constantly false)]
      (let [result (spawn/handle-spawn {:type "invalid" :cwd "/tmp"})]
        (is (:isError result))
        (is (re-find #"type must be one of" (:text result))
            "Coordinator should get type validation error, not guard error")))))

;; =============================================================================
;; Error Message Content Tests
;; =============================================================================

(deftest test-spawn-guard-error-message-content
  (testing "guard error message contains actionable guidance"
    (with-redefs [guards/child-ling? (constantly true)
                  guards/get-role    (constantly "child-ling")
                  guards/ling-depth  (constantly 3)]
      (let [result (spawn/handle-spawn {:type "ling" :cwd "/tmp"})
            msg (:text result)]
        (is (re-find #"SPAWN DENIED" msg)
            "Should start with clear denial")
        (is (re-find #"child-ling" msg)
            "Should mention role")
        (is (re-find #"depth=3" msg)
            "Should include depth")
        (is (re-find #"recursive" msg)
            "Should explain why (recursive chains)")
        (is (re-find #"hivemind_shout" msg)
            "Should suggest alternative (ask coordinator)")))))

;; =============================================================================
;; Edge Cases
;; =============================================================================

(deftest test-spawn-guard-nil-type-from-child
  (testing "child ling with nil type gets guard error, not NPE"
    (with-redefs [guards/child-ling? (constantly true)
                  guards/get-role    (constantly "child-ling")
                  guards/ling-depth  (constantly 1)]
      (let [result (spawn/handle-spawn {:cwd "/tmp"})]
        (is (:isError result))
        (is (re-find #"SPAWN DENIED" (:text result))
            "Guard should fire even with nil type")))))

(deftest test-spawn-guard-empty-params-from-child
  (testing "child ling with empty params gets guard error"
    (with-redefs [guards/child-ling? (constantly true)
                  guards/get-role    (constantly "child-ling")
                  guards/ling-depth  (constantly 1)]
      (let [result (spawn/handle-spawn {})]
        (is (:isError result))
        (is (re-find #"SPAWN DENIED" (:text result)))))))

(deftest test-spawn-guard-depth-zero-is-coordinator
  (testing "depth 0 with child-ling?=false allows spawn"
    (with-redefs [guards/child-ling? (constantly false)
                  guards/ling-depth  (constantly 0)]
      ;; Should pass guard, hit type validation
      (let [result (spawn/handle-spawn {:type "invalid"})]
        (is (:isError result))
        (is (re-find #"type must be one of" (:text result))
            "Depth 0 = coordinator, should pass through guard")))))

(deftest economy-role-and-context-budget-normalize
  (let [normalize-tier  @#'spawn/normalize-tier
        normalize-budget @#'spawn/normalize-token-budget]
    (is (= :cheap (normalize-tier "cheap")))
    (is (= :frontier (normalize-tier :frontier)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"tier must be cheap or frontier"
                          (normalize-tier "unknown")))
    (is (= 1800 (normalize-budget "1800")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"positive integer"
                          (normalize-budget 0)))))

(deftest economy-tier-controls-model-selection
  ;; The frontier model is a claude- id: the fixture's ling default routes to
  ;; :anthropic, which serves only its own model family
  ;; (provider.policy/routing-refusal), so a non-Claude id is refused there.
  ;; The cheap tier's chain choice comes through the *tier-chooser* port.
  (with-redefs [guards/child-ling? (constantly false)]
    (binding [spawn/*tier-chooser*
              (fn [tier]
                {:tier tier :chain ["venice:deepseek-v4-flash" "claude-cheap-route"]
                 :route "claude-cheap-route" :fell-through? true
                 :skipped [{:route "venice:deepseek-v4-flash" :provider :venice
                            :reason :provider-credit-exhausted :fix "402"}]})]
      (let [cheap (parse-response
                   (spawn/handle-spawn {:type "ling"
                                        :name "cheap-tier"
                                        :cwd "/tmp/project"
                                        :tier "cheap"
                                        :model "premium-model"
                                        :token_budget "1200"}))
            frontier (parse-response
                      (spawn/handle-spawn {:type "ling"
                                           :name "frontier-tier"
                                           :cwd "/tmp/project"
                                           :tier "frontier"
                                           :model "claude-frontier-model"}))]
        (is (= "claude-cheap-route" (:model cheap))
            "cheap tier ignores the requested model and takes its chain's route")
        (is (str/ends-with? (str (:resolved cheap)) ":claude-cheap-route")
            "the route taken is reported once, as the resolved provider:model")
        (is (= ["provider-credit-exhausted"]
               (mapv :reason (get-in cheap [:tier-route :skipped])))
            "the spawn result names the skipped routes with their reasons")
        (is (= 1200 (:token-budget cheap)))
        (is (= "claude-frontier-model" (:model frontier))
            "frontier tier keeps the requested model")
        (is (nil? (:tier-route frontier)))))))
