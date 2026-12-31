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
  "A headless backend whose headless-status answers (STATUS-OF id): the
   :slave/status it reports, nil for an id it does not know, or a map given as
   the whole answer."
  [status-of]
  (reify headless/IHeadlessBackend
    (headless-id [_] :stub)
    (headless-spawn! [_ _ _] nil)
    (headless-dispatch! [_ _ _] nil)
    (headless-status [_ ctx _] (when-let [s (status-of (:id ctx))]
                                 (if (map? s) s {:slave/id (:id ctx) :slave/status s})))
    (headless-kill! [_ _] nil)
    (headless-interrupt! [_ _] nil)))

(def ^:private dead-pid
  "A pid no process holds (above the kernel's pid_max)."
  99999999)

(defn- run-cleanup
  "handle-cleanup over registry ROWS with EDITOR as the editor's answer (nil:
   none answers) and BACKEND as the only headless backend. Answers
   [parsed-response removed-ids]. The rows are fixtures: the live swarm
   registry is never read or written."
  ([rows backend] (run-cleanup rows backend nil))
  ([rows backend editor]
   (let [removed (atom [])]
     (with-redefs [queries/get-all-slaves                 (constantly rows)
                   helpers/query-elisp-lings              (constantly editor)
                   registry/remove-slave!                 #(swap! removed conj %)
                   headless-registry/registered-headless  (constantly #{:stub})
                   headless-registry/get-headless-backend (fn [mode] (when (= :stub mode) backend))]
       [(body (lifecycle/handle-cleanup {})) @removed]))))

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
  (let [row     (fn [id & {:as m}]
                  (merge {:slave/id id :slave/depth 1 :slave/status :idle :ling/spawn-mode :stub} m))
        rows    [(row "ended") (row "ended-still-known") (row "no-end") (row "waiting")
                 (row "coordinator:abc") (row "parked" :slave/status :parked)]
        ;; The two answers of a backend that let the ling go: nil (it does not
        ;; know the id) and a run that is over.
        backend (stub-backend {"ended-still-known" :done})]
    (try
      (doseq [{id :slave/id} rows :when (not= "no-end" id)]
        (heard/record! {:agent-id id :event-type :completed :data {:termination :completed}}))
      (doseq [editor [nil [] rows]]
        (with-redefs [reconcile/live-awaiter-ids (constantly #{"waiting"})]
          (let [[resp removed] (run-cleanup rows backend editor)]
            (is (= ["ended" "ended-still-known"] removed)
                "never a parked ling, a live awaiter or a coordinator")
            (is (= removed (:removed-ids resp)))
            (is (= 2 (:orphans-removed resp))))))
      (finally (heard/reset-ledger!)))))

(defn- kept-after-end
  "Whether `agent cleanup` and `agent status` keep the ling \"it\", whose run
   r1 started and spoke, after END was heard of it, while its backend answers
   STATUS-OF: {:cleanup bool :status bool}. Status sees it as an editor row,
   cleanup as a registry row."
  [end status-of]
  (heard/reset-ledger!)
  (try
    (doseq [event [{:event-type :started :data {:run-id "r1"}}
                   {:event-type :progress :data {:run-id "r1"}}
                   end]]
      (heard/record! (assoc event :agent-id "it")))
    (let [row     {:slave/id "it" :slave/depth 1 :slave/status :working :ling/spawn-mode :stub}
          backend (stub-backend status-of)]
      {:cleanup (empty? (second (run-cleanup [row] backend [row])))
       :status  (with-redefs [queries/get-all-slaves                 (constantly [])
                              headless-registry/registered-headless  (constantly #{:stub})
                              headless-registry/get-headless-backend {:stub backend}]
                  (= ["it"] (mapv :slave/id (helpers/merge-with-elisp-lings [] {:elisp-lings [row]}))))})
    (finally (heard/reset-ledger!))))

(deftest a-ling-its-backend-holds-outlives-a-recorded-end
  (let [aborted  {:event-type :aborted
                  :data {:termination :aborted :killed-by :coordinator :run-id "r1"}}
        ;; hive-agent announces a refused second dispatch this way: no run id.
        refused  {:event-type :error :data {:termination :error :error/type :dispatch-failed}}
        finished {:event-type :completed :data {:termination :completed :run-id "r1"}}
        kept     {:cleanup true :status true}
        gone     {:cleanup false :status false}]
    (testing "a killed ling still inside a tool call"
      (is (= kept (kept-after-end aborted (constantly :aborting)))))
    (testing "a running ling whose second dispatch was refused"
      (is (= kept (kept-after-end refused (constantly :running)))))
    (testing "a backend that cannot answer"
      (is (= kept (kept-after-end finished (fn [_] (throw (ex-info "down" {}))))) "it throws")
      (is (= kept (kept-after-end finished (constantly {:slave/id "it"}))) "it names no status")
      (is (= kept (kept-after-end finished (constantly :unobserved))) "it could not look")
      (let [never (promise)]
        (try
          (is (= kept (kept-after-end finished (fn [_] @never))) "it does not answer in time")
          (finally (deliver never nil)))))
    (testing "the ghost: the run ended and its backend let it go"
      (doseq [end [finished aborted refused]
              over [nil :done :completed :error :killed :dead]]
        (is (= gone (kept-after-end end (constantly over))) (pr-str (:event-type end) over))))))
