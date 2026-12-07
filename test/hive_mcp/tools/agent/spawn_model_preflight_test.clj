(ns hive-mcp.tools.agent.spawn-model-preflight-test
  "Card 20261204120536-6691dd83 [SPAWN-MODEL-PREFLIGHT].

   A bare model name that resolves to no provider and no alias (model
   \"deepseek\") is refused at spawn, naming the provider tried and the names
   it serves, and nothing is spawned. A known alias spawns, and the spawn
   context carries :requested-model (the name before alias or prefix
   resolution) and :available-models (the resolved provider's list), which
   hive-agent reads to name a rejected model.

   No network and no config: the provider registry, the agent-type defaults
   and the spawn boundary are stubbed."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.agent.ling.lifecycle :as lifecycle]
            [hive-mcp.agent.protocol :as proto]
            [hive-mcp.agent.provider :as provider]
            [hive-mcp.agent.provider.collect :as collect]
            [hive-mcp.agent.provider.policy :as policy]
            [hive-mcp.tools.agent.spawn :as spawn]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(defn- spawn-with
  "Run `handle-spawn` with PARAMS against the fixture registry, the ling
   agent-type defaulting to venice. Answers {:res :opts :ling}: the MCP
   response, the opts the boundary was handed and the Ling record (nil when
   nothing was spawned)."
  [params]
  (let [captured (atom nil)]
    (with-redefs [provider/effective-registry      (constantly registry)
                  provider/best-available-provider (constantly :venice)
                  collect/agent-type-defaults      (constantly {:provider "venice"})
                  proto/spawn!                     (fn [ling opts]
                                                     (reset! captured {:ling ling :opts opts})
                                                     "ling-new")
                  spawn/provider-preflight-refusal (constantly nil)
                  spawn/kanban-claim-refusal       (constantly nil)]
      (binding [spawn/*get-slave*         (constantly nil)
                spawn/*editor-reachable?* (constantly true)]
        (let [res (spawn/handle-spawn (merge {:type "ling" :cwd "/tmp" :spawn_mode "headless"
                                              :project_id "preflight-test"
                                              :_caller_id "coordinator:t1"
                                              :task "probe"}
                                             params))]
          (assoc @captured :res res))))))

(deftest a-bare-unknown-name-is-refused-with-the-valid-names
  (let [{:keys [res opts ling]} (spawn-with {:model "deepseek"})]
    (testing "nothing is spawned"
      (is (nil? opts))
      (is (nil? ling)))
    (testing "the error names the model, the provider tried and the names it serves"
      (is (:isError res))
      (is (str/includes? (:text res) "deepseek"))
      (is (str/includes? (:text res) "venice"))
      (is (str/includes? (:text res) "venice-model-0")))
    (testing "the list is capped at 12 names plus a count"
      (is (str/includes? (:text res) "venice-model-11"))
      (is (not (str/includes? (:text res) "venice-model-12")))
      (is (str/includes? (:text res) "(+2 more)")))))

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

(deftest a-known-alias-spawns-and-the-context-carries-requested-and-available
  (let [{:keys [res opts ling]} (spawn-with {:model "venice-model-3"})
        ctx (lifecycle/ling-ctx ling)]
    (is (not (:isError res)) (:text res))
    (is (= "venice-model-3" (:model opts)))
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
