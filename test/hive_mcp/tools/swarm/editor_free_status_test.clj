(ns hive-mcp.tools.swarm.editor-free-status-test
  "Editor-free swarm: status, broadcast, presets, lings-available and cleanup
   answer from this JVM when no Emacs vessel is registered.

   No vessel is registered in these tests, so a handler that still gated on a
   vessel would answer `Swarm host unavailable`; these pin the headless
   answer instead."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.swarm.core :as core]
            [hive-mcp.tools.swarm.status :as status]
            [hive-mcp.tools.agent.lifecycle :as lifecycle]
            [hive-spi.editor.services :as svc]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(deftest cleanup-runs-headless-without-a-vessel
  (testing "cleanup with no vessel reports an envelope, never a vessel gate"
    (without-vessel
     (fn []
       (let [resp (lifecycle/handle-cleanup {})]
         (is (map? resp))
         (is (contains? resp :text)))))))
