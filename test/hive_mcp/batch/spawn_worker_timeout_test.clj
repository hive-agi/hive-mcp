(ns hive-mcp.batch.spawn-worker-timeout-test
  "A spawn op in a batch gets a worker timeout that covers a worktree spawn,
   and a nil executor result for a spawn op that the registry already holds
   reports the agent's state instead of a failure (feedback item 9)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.batch :as batch]
            [hive-mcp.extensions.registry :as ext]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- with-bx-j
  "Register a :bx/j stand-in for the body, restoring the prior one after."
  [f body]
  (let [prior (ext/get-extension :bx/j)]
    (try
      (ext/register! :bx/j f)
      (body)
      (finally
        (if prior (ext/register! :bx/j prior) (ext/deregister! :bx/j))))))

(deftest spawn-op-is-recognised
  (is (true? (batch/spawn-op? {:tool "agent spawn" :command "spawn"})))
  (is (true? (batch/spawn-op? {:tool "agent.spawn"})))
  (is (true? (batch/spawn-op? {:tool "agent" :command "spawn"})))
  (is (false? (batch/spawn-op? {:tool "memory" :command "add"})))
  (is (false? (batch/spawn-op? {:tool "kg" :command "edge"}))))

(deftest spawn-worker-timeout-covers-a-worktree-spawn
  (testing "the spawn timeout is far above the 30 s default and is bindable"
    (is (< batch/default-worker-timeout-ms 60000))
    (is (>= batch/spawn-worker-timeout-ms 120000))
    (is (= batch/spawn-worker-timeout-ms (batch/spawn-worker-timeout)))
    (binding [batch/*spawn-worker-timeout-ms* 240000]
      (is (= 240000 (batch/spawn-worker-timeout))))))

(deftest a-spawn-op-bypasses-the-executor-timeout
  (testing "the :bx/j executor never sees a spawn op, while a plain op does"
    (let [seen (atom [])
          handlers {"agent" (fn [args] {:ok true :name (:name args)})
                    "memory" (fn [_] {:ok true})}
          resolve-handler #(get handlers %)]
      (with-bx-j (fn [wave-ops exec-one]
                   (swap! seen conj (mapv :tool wave-ops))
                   (mapv exec-one wave-ops))
        (fn []
          (let [result (batch/run-operations
                        [{:id "s1" :tool "agent" :command "spawn" :name "ling-a"
                          :type "ling" :cwd "/tmp" :task "x"}
                         {:id "m1" :tool "memory" :command "add" :content "x"}]
                        {:resolve-handler resolve-handler})]
            (is (:success result))
            (is (= 2 (get-in result [:summary :success])))
            (is (= [["memory"]] @seen)
                "the executor only received the non-spawn op")))))))

(def ^:private normalize-exec-result
  "The private normaliser, accessed through its var so the tests can drive
   the executor-returned-nil branch directly."
  (var-get #'batch/normalize-exec-result))

(deftest a-nil-spawn-result-reports-the-registered-agent
  (testing "a nil executor result for a spawn op whose agent is registered is
            not a failure: it reports the agent's state with a note"
    (binding [batch/*spawn-agent-lookup*
              (fn [nm _started-ms]
                (when (= nm "ling-up")
                  {:slave/id "ling-up" :slave/name nm :slave/status :working
                   :slave/spawned-at 2000}))]
      (let [op (normalize-exec-result
                {:id "s1" :tool "agent" :command "spawn" :name "ling-up"
                 :started-at-ms 1000}
                nil)]
        (is (true? (:success op)) (pr-str op))
        (is (true? (:timed-out op)) "the timeout is still reported")
        (is (= "s1" (:id op)))
        (is (= "ling-up" (get-in op [:agent :id])))
        (is (= :working (get-in op [:agent :status])))
        (is (re-find #"agent status" (or (:note op) "")) (pr-str op))))))

(deftest a-nil-spawn-result-for-an-unknown-agent-is-a-failure-naming-status
  (testing "a nil executor result for a spawn op the registry does not hold stays
            a failure and points at agent status"
    (binding [batch/*spawn-agent-lookup* (constantly nil)]
      (let [op (normalize-exec-result
                {:id "s1" :tool "agent" :command "spawn" :name "ling-ghost"
                 :started-at-ms 1000}
                nil)]
        (is (false? (:success op)) (pr-str op))
        (is (true? (:timed-out op)))
        (is (= :timeout (:error-type op)))
        (is (re-find #"executor returned nil" (or (:error op) "")))
        (is (re-find #"agent status for ling-ghost" (or (:error op) ""))
            (str "the error must point at agent status: " (:error op)))))))

(deftest a-previous-runs-row-under-the-same-name-is-not-reported
  (testing "a row of a reused name spawned BEFORE the op started belongs to an
            earlier run: the timed-out spawn must not report it as its agent"
    (let [row {:slave/id "ling-reused" :slave/name "ling-reused"
               :slave/status :idle :slave/spawned-at 1000}
          op  (binding [batch/*spawn-agent-lookup* (fn [_nm _ms] row)]
                (normalize-exec-result
                 {:id "s1" :tool "agent" :command "spawn" :name "ling-reused"
                  :started-at-ms 5000}
                 nil))]
      (is (false? (:success op)) (pr-str op))
      (is (= :timeout (:error-type op)))
      (is (nil? (:agent op)) "the older row must not be named as the spawned agent"))))

(deftest a-fuzzy-matched-row-is-not-reported
  (testing "a row whose :slave/id only overlaps the op's name is not this op's
            agent (get-slave-by-name-or-id's keyword match must not be used)"
    (let [row {:slave/id "swarm-fix-wave-race-1770230187"
               :slave/name "swarm-fix-wave-race-1770230187"
               :slave/status :working :slave/spawned-at 9000}
          op  (binding [batch/*spawn-agent-lookup* (fn [_nm _ms] row)]
                (normalize-exec-result
                 {:id "s1" :tool "agent" :command "spawn" :name "ling-wave-fix"
                  :started-at-ms 5000}
                 nil))]
      (is (false? (:success op)) (pr-str op))
      (is (nil? (:agent op)) "an unrelated agent must not be reported"))))

(deftest a-restored-and-respawned-row-is-not-reported
  (testing "a row created at restore time (created-at, no spawned-at) is not a
            spawn of this op either"
    (let [row {:slave/id "ling-restored" :slave/name "ling-restored"
               :slave/status :working :slave/created-at (java.util.Date. 9000)}
          op  (binding [batch/*spawn-agent-lookup* (fn [_nm _ms] row)]
                (normalize-exec-result
                 {:id "s1" :tool "agent" :command "spawn" :name "ling-restored"
                  :started-at-ms 10000}
                 nil))]
      (is (false? (:success op)) (pr-str op))
      (is (nil? (:agent op))))))

(deftest a-nil-spawn-result-for-an-unknown-agent-is-a-failure-naming-status
  (testing "a nil executor result for a spawn op the registry does not hold stays
            a failure and points at agent status"
    (binding [batch/*spawn-agent-lookup* (constantly nil)]
      (let [op (normalize-exec-result
                {:id "s1" :tool "agent" :command "spawn" :name "ling-ghost"}
                nil)]
        (is (false? (:success op)) (pr-str op))
        (is (true? (:timed-out op)))
        (is (= :timeout (:error-type op)))
        (is (re-find #"executor returned nil" (or (:error op) "")))
        (is (re-find #"agent status for ling-ghost" (or (:error op) ""))
            (str "the error must point at agent status: " (:error op)))))))

(deftest a-nil-non-spawn-result-keeps-the-generic-timeout-error
  (testing "a non-spawn op keeps the original timeout wording unchanged"
    (let [op (normalize-exec-result
              {:id "m1" :tool "memory" :command "add" :content "x"}
              nil)]
      (is (false? (:success op)))
      (is (true? (:timed-out op)))
      (is (= :timeout (:error-type op)))
      (is (= "executor returned nil — likely worker timeout (op may still have run server-side; retry only if idempotent)"
             (:error op))))))