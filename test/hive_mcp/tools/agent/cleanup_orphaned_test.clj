(ns hive-mcp.tools.agent.cleanup-orphaned-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.agent.lifecycle :as lifecycle]
            [hive-mcp.tools.agent.reconcile :as reconcile]))

(def ^:private reap! @#'lifecycle/reap-orphaned-elisp-lings!)

(def ^:private zombie {:slave/id "ghost" :slave/status :zombie :slave/alive? false})

(deftest cleanup-reaps-only-orphaned-elisp-lings
  (let [killed (atom [])
        probe  (reconcile/->known-agents ["live"] [] {"ghost" zombie})
        rows   [{:slave/id "ghost" :slave/status :working :slave/depth 1}
                {:slave/id "live" :slave/status :working :slave/depth 1}]
        reaped (reap! rows probe #(do (swap! killed conj %) true))]
    (is (= ["ghost"] reaped))
    (is (= ["ghost"] @killed))))

(deftest cleanup-reports-only-what-emacs-forgot
  (testing "a refused or throwing kill is not reported as reaped"
    (let [probe (reconcile/->known-agents [] [] {"a" zombie "b" zombie})
          rows  [{:slave/id "a" :slave/status :idle} {:slave/id "b" :slave/status :idle}]]
      (is (= [] (reap! rows probe (fn [id] (if (= id "a") false (throw (ex-info "boom" {}))))))))))

(deftest cleanup-removes-only-rows-with-a-recorded-end
  ;; One rule with and without an editor. A row goes only when its run has a
  ;; recorded end and its backend let the ling go; never a coordinator, a
  ;; parked ling, or a row with a live awaiter, and never on the editor's
  ;; membership alone.
  (let [orphan-ids @#'lifecycle/orphan-ling-ids
        rows [{:slave/id "ended" :slave/status :idle :slave/depth 1}
              {:slave/id "held" :slave/status :error :slave/depth 1}
              {:slave/id "waiting" :slave/status :idle :slave/depth 1}
              {:slave/id "coordinator:abc" :slave/status :idle :slave/depth 0}
              {:slave/id "no-end" :slave/status :working :slave/depth 1}]
        probe (assoc (reconcile/->known-agents [] [] {})
                     :end-fn (fn [id]
                               (when (not= "no-end" id) {:ended-at 1000 :how :completed}))
                     :loop-fn {"ended" :none "held" :held "waiting" :none
                               "coordinator:abc" :none "no-end" :none}
                     :awaiter-ids #{"waiting"})]
    (is (= ["ended"] (vec (orphan-ids rows probe)))
        "an id with no recorded end stays, as does a held ling, a coordinator and a live awaiter")
    (is (= [] (vec (orphan-ids rows (assoc probe :end-fn nil))))
        "with no end evidence nothing goes, editor or not")
    (is (= [] (vec (orphan-ids rows (assoc probe :loop-fn nil))))
        "with no backend to ask nothing goes")))
