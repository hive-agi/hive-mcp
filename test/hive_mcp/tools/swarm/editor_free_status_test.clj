(ns hive-mcp.tools.swarm.editor-free-status-test
  "Editor-free swarm: status, broadcast, presets, lings-available and cleanup
   answer from this JVM when no Emacs vessel is registered.

   No vessel is registered in these tests, so a handler that still gated on a
   vessel would answer `Swarm host unavailable`; these pin the headless
   answer instead."
  (:require [clojure.data.json :as json]
            [clojure.string]
            [hive-mcp.tools.swarm.dispatch]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.swarm.core :as core]
            [hive-mcp.tools.swarm.status :as status]
            [hive-mcp.tools.agent.lifecycle :as lifecycle]
            [hive-mcp.tools.agent.helpers :as helpers]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.swarm.registry :as registry]
            [hive-mcp.agent.ling.headless-registry :as headless-registry]
            [hive-spi.addon.headless :as headless]
            [hive-spi.editor.services :as svc]
            [hive-mcp.channel.heard-ledger :as heard]
            [hive-mcp.tools.agent.reconcile :as reconcile]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))

(defn- without-vessel [f]
  "Run F with the :vessel capability unregistered, restoring it afterwards."
  (let [before (get (svc/registered) :vessel)]
    (svc/unregister-services! :vessel)
    (try (f)
         (finally
           (when (map? before) (svc/register-services! :vessel before))))))

(deftest no-vessel-is-the-headless-default
  (without-vessel
   (fn []
     (testing "with no :vessel registered, availability answers false and asks nobody"
       (is (false? (core/vessel-registered?)))
       (is (false? (core/swarm-addon-available?)))))))

(deftest swarm-dispatch-without-an-editor-points-to-agent-dispatch
  (without-vessel
   (fn []
     (let [resp ((requiring-resolve 'hive-mcp.tools.swarm.dispatch/handle-swarm-dispatch)
                 {:slave_id "ling-a" :prompt "hi"})]
       (testing "the error is honest and names the headless route"
         (is (:isError resp))
         (is (clojure.string/includes? (:text resp) "Swarm host unavailable"))
         (is (clojure.string/includes? (:text resp) "agent dispatch")))))))

(deftest headless-broadcast-routes-through-the-delivery-chain
  (testing "every registry ling is delivered to once through the injected delivery port"
    (let [sent (atom [])
          rows [{:slave/id "ling-a" :ling/spawn-mode :hive-agent}
                {:slave/id "ling-b" :ling/spawn-mode :headless}]
          out  (status/headless-broadcast "hello" rows
                                          (fn [{:keys [to message]}]
                                            (swap! sent conj [to message])
                                            {:ok {:via :headless-ling :to to}}))]
      (is (= 2 (:delivered-count out)))
      (is (= ["ling-a" "ling-b"] (:recipient-ids out)))
      (is (empty? (:failed out)))
      (is (= [["ling-a" "hello"] ["ling-b" "hello"]] @sent)
          "each ling is delivered to exactly once")))

  (testing "a delivery error is reported per ling, not thrown"
    (let [out (status/headless-broadcast "hi" [{:slave/id "ling-a" :ling/spawn-mode :hive-agent}]
                                         (fn [_] {:error :delivery/unknown-target}))]
      (is (zero? (:delivered-count out)))
      (is (= 1 (count (:failed out))))))

  (testing "a row with no ling id is not delivered to"
    (let [out (status/headless-broadcast "hi" [{} {:slave/id nil}] (fn [_] {:ok {}}))]
      (is (zero? (:delivered-count out)))
      (is (empty? (:recipient-ids out)))))

  (testing "no ling to reach is an error payload naming the recipients"
    (without-vessel
     (fn []
       (let [resp (status/handle-swarm-broadcast {:prompt "hi"})]
         (is (:isError resp))
         (is (= "no-targets" (:error (body resp)))))))))

(deftest headless-broadcast-reaches-lings-only
  (testing "a coordinator row (depth 0) is never a broadcast recipient; lings at depth 1+ are"
    (with-redefs [status/headless-registry-rows
                  (constantly [{:slave/id "coordinator:abc" :slave/depth 0}
                               {:slave/id "ling-a" :slave/depth 1}
                               {:slave/id "ling-a-child" :slave/depth 2}])]
      (is (= ["ling-a" "ling-a-child"]
             (mapv :slave/id (#'status/headless-recipients)))))))

(deftest headless-status-answers-from-the-registry
  (testing "status with no vessel answers the registry rows and says so"
    (without-vessel
     (fn []
       (let [resp (status/handle-swarm-status {})]
         (is (not (:isError resp)))
         (is (= "headless-registry" (:via (body resp))))))))

  (testing "the payload projects the rows a coordinator reads"
    (let [p (status/headless-status-payload
             [{:slave/id "l1" :slave/name "n" :slave/status :working
               :slave/cwd "/w" :ling/spawn-mode :hive-agent}])]
      (is (= 1 (:count p)))
      (is (= "l1" (:slave-id (first (:slaves-detail p)))))
      (is (= :hive-agent (:spawn-mode (first (:slaves-detail p)))))
      (is (= {:working 1} (:by-status p))))))

(deftest headless-presets-come-from-the-preset-directory
  (testing "with no vessel, list-presets reads the local preset dir"
    (without-vessel
     (fn []
       (let [resp (status/handle-swarm-list-presets {})]
         (is (not (:isError resp)))
         (let [parsed (body resp)]
           (is (= "headless-local" (:via parsed)))
           (is (vector? (:presets parsed)))
           (is (= (count (:presets parsed)) (:count parsed)))))))))

(deftest lings-available-names-its-source-headless
  (testing "with an empty registry and no vessel, the answer names its source"
    (without-vessel
     (fn []
       (let [resp   (status/handle-lings-available {})
             parsed (body resp)]
         (is (not (:isError resp)))
         (is (contains? #{"registry" "empty-headless" "empty"} (:source parsed))))))))

(defn- stub-backend
  "A headless backend answering STATUS-BY-ID for headless-status."
  [status-by-id]
  (reify headless/IHeadlessBackend
    (headless-id [_] :stub)
    (headless-spawn! [_ _ _] nil)
    (headless-dispatch! [_ _ _] nil)
    (headless-status [_ ctx _] (when-let [s (get status-by-id (:id ctx))]
                                 {:slave/id (:id ctx) :slave/status s}))
    (headless-kill! [_ _] nil)
    (headless-interrupt! [_ _] nil)))

(def ^:private dead-pid
  "A pid no process holds (above the kernel's pid_max)."
  99999999)

(defn- run-cleanup
  "handle-cleanup over registry ROWS with no editor answering and BACKEND as
   the only headless backend. Answers [parsed-response removed-ids]. The rows
   are fixtures: the live swarm registry is never read or written."
  [rows backend]
  (let [removed (atom [])]
    (with-redefs [queries/get-all-slaves                 (constantly rows)
                  helpers/query-elisp-lings              (constantly nil)
                  registry/remove-slave!                 #(swap! removed conj %)
                  headless-registry/get-headless-backend (fn [mode] (when (= :stub mode) backend))]
      [(body (lifecycle/handle-cleanup {})) @removed])))

(deftest cleanup-runs-headless-without-a-vessel
  ;; G10: one rule with and without an editor: a row goes only when its END is
  ;; recorded (G1), never a parked ling, a row with a live awaiter or a
  ;; coordinator. The editor's membership is no longer the judge.
  (let [self-pid (.pid (java.lang.ProcessHandle/current))
        rows     [{:slave/id "live-pid"  :slave/depth 1 :ling/spawn-mode :claude
                   :slave/process-pid self-pid}
                  {:slave/id "aborting"  :slave/depth 1 :ling/spawn-mode :stub}
                  {:slave/id "running"   :slave/depth 1 :ling/spawn-mode :stub}
                  {:slave/id "finished"  :slave/depth 1 :ling/spawn-mode :stub}
                  {:slave/id "orphan"    :slave/depth 1 :ling/spawn-mode :claude
                   :slave/process-pid dead-pid}
                  {:slave/id "no-trace"  :slave/depth 1 :ling/spawn-mode :vterm}
                  {:slave/id "no-end"    :slave/depth 1 :ling/spawn-mode :stub}]
        backend  (stub-backend {"aborting" :aborting "running" :running "finished" :done})
        [resp removed] (run-cleanup rows backend)]
    (testing "with no vessel the answer says so and is not a vessel gate"
      (is (true? (:success resp)))
      (is (= "absent" (:vessel resp))))
    (testing "a row whose end is not recorded survives, dead pid or not"
      (is (not-any? #{"live-pid"} removed))
      (is (not-any? #{"aborting"} removed))
      (is (not-any? #{"running"} removed))
      (is (not-any? #{"no-end"} removed))
      (is (empty? removed)
          "no recorded end, nothing removed: the editor is not the judge without one"))))

(deftest cleanup-removes-an-ended-row-and-names-it
  (let [row     (fn [id & {:as m}] (merge {:slave/id id :slave/depth 1 :slave/status :idle} m))
        rows    [(row "ended") (row "no-end") (row "waiting") (row "coordinator:abc")
                 (row "parked" :slave/status :parked)]
        removed (atom [])]
    (try
      (doseq [id ["ended" "waiting" "coordinator:abc" "parked"]]
        (heard/record! {:agent-id id :event-type :completed :data {:termination :completed}}))
      (doseq [editor [nil [] rows]]
        (reset! removed [])
        (with-redefs [queries/get-all-slaves     (constantly rows)
                      helpers/query-elisp-lings  (constantly editor)
                      reconcile/live-awaiter-ids (constantly #{"waiting"})
                      registry/remove-slave!     #(swap! removed conj %)]
          (let [resp (body (lifecycle/handle-cleanup {}))]
            (is (= ["ended"] @removed) "never a parked ling, a live awaiter or a coordinator")
            (is (= ["ended"] (:removed-ids resp)))
            (is (= 1 (:orphans-removed resp))))))
      (finally (heard/reset-ledger!)))))
