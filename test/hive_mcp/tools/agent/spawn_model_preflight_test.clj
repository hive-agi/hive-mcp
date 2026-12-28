(ns hive-mcp.tools.agent.spawn-model-preflight-test
  "Card 20261209175625-74469859 [SPAWN-ROUTE-C]. Model resolution moved out of
   core: the spawn path asks the hive-spi spawn-route slot, which the agent
   backend owns. This test drives the slot with a stub and checks that what
   the router answers is forwarded unchanged: the routed :provider/:model,
   :requested-model and :available-models (which hive-agent reads to name a
   rejected model). A refusal from the slot is the spawn refusal, and nothing
   is spawned.

   The last two tests pin core's own provider policy (card
   20261204120536-6691dd83), which core's in-process LLM backends still read;
   the spawn path no longer calls it.

   No network and no config: the spawn boundary and the slave registry are
   stubbed, the slot is the hive-spi stub."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.agent.ling.lifecycle :as lifecycle]
            [hive-mcp.agent.protocol :as proto]
            [hive-mcp.agent.provider :as provider]
            [hive-mcp.agent.provider.collect :as collect]
            [hive-mcp.agent.provider.policy :as policy]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-spi.agent.spawn-route.registry :as slot]
            [hive-spi.agent.spawn-route.stub :as stub]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private venice-models
  (mapv #(str "venice-model-" %) (range 14)))

(def ^:private registry
  {:anthropic {:dispatch      :anthropic-oauth
               :secret-key    :anthropic-api-key
               :default-model "claude-opus-5-5"
               :model-aliases {"opus" "claude-opus-5-5"}}
   :venice    {:api-url          "https://venice.test/v1/chat/completions"
               :secret-key       :venice-api-key
               :default-model    "venice-model-0"
               :available-models venice-models}})

(def ^:private routes
  "The stub's route table: a served name, and an alias routed to another id."
  {{:provider nil :model "venice-model-3"}
   {:provider "venice" :model "venice-model-3" :available-models? venice-models}
   {:provider nil :model "opus"}
   {:provider "anthropic" :model "claude-opus-5-5"}})

(defn- with-router
  "Run THUNK with STUB installed in the slot, restoring the previous router."
  [stub-or-nil thunk]
  (let [prev (slot/get-router)]
    (try
      (if stub-or-nil (slot/set-router! stub-or-nil) (slot/clear-router!))
      (thunk)
      (finally
        (if (slot/noop? prev) (slot/clear-router!) (slot/set-router! prev))))))

(defn- spawn-with
  "Run `handle-spawn` with PARAMS against a stub router over `routes`. Answers
   {:res :opts :ling}: the MCP response, the opts the boundary was handed and
   the Ling record (nil when nothing was spawned)."
  [params]
  (let [captured (atom nil)]
    (with-router (stub/make-router routes)
      (fn []
        (with-redefs [proto/spawn! (fn [ling opts]
                                     (reset! captured {:ling ling :opts opts})
                                     "ling-new")
                      spawn/kanban-claim-refusal (constantly nil)]
          (binding [spawn/*get-slave*         (constantly nil)
                    spawn/*editor-reachable?* (constantly true)]
            (let [res (spawn/handle-spawn (merge {:type "ling" :cwd "/tmp" :spawn_mode "headless"
                                                  :project_id "preflight-test"
                                                  :_caller_id "coordinator:t1"
                                                  :task "probe"}
                                                 params))]
              (assoc @captured :res res))))))))

(deftest a-name-the-router-refuses-is-refused-and-nothing-is-spawned
  (let [{:keys [res opts ling]} (spawn-with {:model "deepseek"})
        body (json/read-str (:text res) :key-fn keyword)]
    (testing "nothing is spawned"
      (is (nil? opts))
      (is (nil? ling)))
    (testing "the router's refusal is the spawn refusal: error, message and fix"
      (is (str/includes? (str (:error body)) "unknown-route"))
      (is (str/includes? (:message body) "deepseek"))
      (is (string? (:fix body))))))

(deftest the-refusal-is-data
  (let [err (policy/unknown-model-refusal registry {:model "deepseek"}
                                          {:provider :venice :model "deepseek"})]
    (is (= :unknown-model (:error err)))
    (is (= :venice (:provider err)))
    (is (= 12 (count (:available err))))
    (is (= 2 (:available-more err))))
  (testing "a name some provider serves, an explicit provider, a prefix or a routed family passes"
    (doseq [req [{:model "venice-model-3"}
                 {:model "deepseek" :provider :venice}
                 {:model "venice:deepseek"}
                 {:model "opus"}
                 {:model "claude-opus-5-5"}]]
      (is (nil? (policy/unknown-model-refusal registry req {:provider :venice :model (:model req)}))
          (pr-str req))))
  (testing "a provider that declares no list refuses nothing"
    (is (nil? (policy/unknown-model-refusal (update registry :venice dissoc :available-models)
                                            {:model "deepseek"}
                                            {:provider :venice :model "deepseek"})))))

(deftest a-routed-name-spawns-and-the-context-carries-requested-and-available
  (let [{:keys [res opts ling]} (spawn-with {:model "venice-model-3"})
        ctx (lifecycle/ling-ctx ling)]
    (is (not (:isError res)) (:text res))
    (is (= "venice-model-3" (:model opts)))
    (is (= "venice" (:provider opts)))
    (testing "the spawn opts carry both"
      (is (= "venice-model-3" (:requested-model opts)))
      (is (= venice-models (:available-models opts))))
    (testing "the strategy ctx the headless backend reads carries both"
      (is (= "venice-model-3" (:requested-model ctx)))
      (is (= venice-models (:available-models ctx))))
    (is (= "ling-new" (:agent-id (json/read-str (:text res) :key-fn keyword))))))

(deftest a-routed-alias-keeps-the-name-it-was-asked-for
  (let [{:keys [res opts ling]} (spawn-with {:model "opus"})]
    (is (not (:isError res)) (:text res))
    (is (= "claude-opus-5-5" (:model opts)))
    (is (= "opus" (:requested-model opts)))
    (is (= "opus" (:requested-model (lifecycle/ling-ctx ling))))))

(deftest an-exhaustive-list-refuses-instead-of-warning
  (let [reg (assoc-in registry [:venice :available-models-exhaustive?] true)]
    (with-redefs [provider/effective-registry      (constantly reg)
                  provider/best-available-provider (constantly :venice)
                  collect/agent-type-defaults      (constantly nil)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"exhaustive"
                            (provider/resolve-provider-model
                             {:provider :venice :model "deepseek" :agent-type :ling})))))
  (with-redefs [provider/effective-registry      (constantly registry)
                provider/best-available-provider (constantly :venice)
                collect/agent-type-defaults      (constantly nil)]
    (testing "without the flag a named provider with an unlisted model still only warns"
      (is (= {:provider :venice :model "deepseek"}
             (provider/resolve-provider-model
              {:provider :venice :model "deepseek" :agent-type :ling}))))))
