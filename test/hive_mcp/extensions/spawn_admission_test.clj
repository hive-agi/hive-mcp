(ns hive-mcp.extensions.spawn-admission-test
  "GUARD-ROUTE-PIN (card 20261215161830-1fb55723): the provider and model a
   spawn actually runs are judged after every routing layer, at the last point
   before a process starts. Off-policy means no process and a refusal that
   names the model. Stubbed routers and admission; no real spawn."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.extensions.spawn-admission :as admission]
            [hive-mcp.agent.ling.spawn :as ling-spawn]
            [hive-mcp.agent.protocol :as proto]
            [hive-mcp.agent.ling.strategy :as strategy]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-spi.agent.spawn-route.registry :as slot]
            [hive-spi.agent.spawn-route.stub :as stub]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private pinned #{["venice" "deepseek-v4-1-flash-1214"] ["anthropic" "claude-opus-5-5"]})

(defn- pin-admission
  "A stand-in for hive-guard's matrix: only the pinned pairs run."
  [{:keys [provider model]}]
  (when-not (contains? pinned [(some-> provider name) model])
    {:reason "spawn-model-off-policy"
     :rule "guard/spawn-model-pinned-only"
     :message (str "Spawn refused: " (name provider) ":" model " is outside the model matrix."
                   " Allowed: venice:deepseek-v4-1-flash-1214, anthropic:claude-opus-5-5")}))

(defn- pool-overlay
  "A stand-in for hive-agent's router overlay: a tier=cheap request runs the
   pool's member, replacing :model and :provider."
  [[provider model]]
  (fn [opts {:keys [request]}]
    (if (= "cheap" (some-> (:tier request) name))
      (assoc opts :provider provider :model model
             :router/choice {:pool :cheap :strategy :weighted :work-class :grunt
                             :provider provider :model model})
      opts)))

(def ^:private keys-used [:spawn/opts-overlay admission/ext-key])

(defn- with-ext* [k->f thunk]
  (let [before (into {} (keep (fn [k] (when-let [f (ext/get-extension k)] [k f]))) keys-used)]
    (try
      (doseq [k keys-used] (ext/deregister! k))
      (doseq [[k f] k->f] (ext/register! k f))
      (thunk)
      (finally
        (doseq [k keys-used] (ext/deregister! k))
        (doseq [[k f] before] (ext/register! k f))))))

(def ^:private routes
  {{:provider nil :model "venice:deepseek-v4-1-flash-1214"}
   {:provider "venice" :model "deepseek-v4-1-flash-1214"}
   {:provider nil :model "claude-opus-5-5"}
   {:provider "anthropic" :model "claude-opus-5-5"}})

(defn- spawn-tool
  "handle-spawn with PARAMS, the overlay pool POOL-MEMBER and the pin. The
   boundary below the admission is replaced by a recorder of the process
   start (strategy-spawn!), so a spawn that passes admission is observed
   without starting anything."
  [params pool-member]
  (let [started (atom [])
        prev (slot/get-router)]
    (try
      (slot/set-router! (stub/make-router routes))
      (with-ext* {:spawn/opts-overlay (pool-overlay pool-member)
                  admission/ext-key pin-admission}
        (fn []
          (with-redefs [proto/spawn! (fn [ling opts]
                                       ;; the real Ling.spawn! up to the plan
                                       (admission/admit! (admission/route-of ling opts))
                                       (swap! started conj (select-keys opts [:provider :model]))
                                       "ling-new")
                        spawn/kanban-claim-refusal (constantly nil)
                        spawn/*tier-chooser* (fn [_] {:route "venice:deepseek-v4-1-flash-1214"
                                                      :skipped [] :fell-through? false
                                                      :source :ling-default
                                                      :path [:agent-defaults :ling]})]
            (binding [spawn/*get-slave* (constantly nil)
                      spawn/*editor-reachable?* (constantly true)]
              (let [res (spawn/handle-spawn (merge {:type "ling" :cwd "/tmp" :spawn_mode "headless"
                                                    :project_id "admission-test"
                                                    :_caller_id "coordinator:t1" :task "probe"}
                                                   params))]
                {:res res :body (json/read-str (:text res) :key-fn keyword)
                 :started @started})))))
      (finally (if (slot/noop? prev) (slot/clear-router!) (slot/set-router! prev))))))

(deftest tier-cheap-with-an-off-policy-pool-member-is-refused-before-any-spawn
  (let [{:keys [body started]} (spawn-tool {:tier "cheap"} ["venice" "deepseek-v4-flash"])]
    (is (empty? started) "no process starts")
    (is (true? (:refused body)))
    (is (= "deepseek-v4-flash" (:model body)) "the refusal names the model that would have run")
    (is (str/includes? (:message body) "venice:deepseek-v4-flash"))
    (is (str/includes? (:message body) "deepseek-v4-1-flash-1214") "and the allowed models")))

(deftest tier-cheap-whose-pool-holds-only-the-pinned-model-spawns
  (let [{:keys [body started]} (spawn-tool {:tier "cheap"} ["venice" "deepseek-v4-1-flash-1214"])]
    (is (= [{:provider "venice" :model "deepseek-v4-1-flash-1214"}] started))
    (is (true? (:success body)))
    (testing "the reply says requested, resolved and why, one model each"
      (is (nil? (:requested-model body)))
      (is (= "venice:deepseek-v4-1-flash-1214" (:resolved body)))
      (is (str/includes? (:why body) "cheap pool")))))

(deftest an-explicit-on-policy-model-is-unchanged
  (let [{:keys [body started]} (spawn-tool {:model "claude-opus-5-5"} ["venice" "deepseek-v4-flash"])]
    (is (= [{:provider "anthropic" :model "claude-opus-5-5"}] started))
    (is (= "claude-opus-5-5" (:requested-model body)))
    (is (= "anthropic:claude-opus-5-5" (:resolved body)))
    (is (str/includes? (:why body) "requested model claude-opus-5-5"))))

(deftest ling-spawn-judges-the-route-after-the-overlay-before-the-plan
  (testing "a direct Ling spawn (batch-spawn, dag, create-ling!) is refused before the strategy starts anything"
    (let [started (atom 0)]
      (with-ext* {:spawn/opts-overlay (pool-overlay ["venice" "deepseek-v4-flash"])
                  admission/ext-key pin-admission}
        (fn []
          (with-redefs [strategy/strategy-spawn! (fn [& _] (swap! started inc) "x")]
            (let [ling (ling-spawn/->ling "adm-1" {:cwd "/tmp" :spawn-mode :headless
                                                   :provider "venice"
                                                   :model "deepseek-v4-1-flash-1214"})
                  e (try (proto/spawn! ling {:spawn/request {:tier "cheap"} :task "t"})
                         nil (catch clojure.lang.ExceptionInfo e e))]
              (is (some? e))
              (is (= "deepseek-v4-flash" (get-in (ex-data e) [:spawn/refusal :model])))
              (is (zero? @started)))))))))

(def ^:private backend-default
  "What the agent backend's router answers for an empty request: its own
   default, the route a plain `agent spawn` runs."
  {{:provider nil :model nil} {:provider "venice" :model "deepseek-v4-1-flash-1214"}})

(defn- unknown-provider-admission
  "hive-guard's reading of a route naming neither provider nor model: it
   cannot tell what runs, so it refuses (unknown-provider '?:?')."
  [{:keys [provider model] :as route}]
  (if (and (nil? provider) (nil? model))
    {:reason "spawn-model-off-policy" :why "unknown-provider"
     :message "Spawn refused: ?:? is outside the model matrix."}
    (pin-admission route)))

(deftest a-plain-spawn-with-no-model-and-no-defaults-is-admitted-on-the-backend-default
  ;; Finding 4 (pr-reviewer): route-of sent {:provider nil :model nil} when no
  ;; model was named and [:agent-defaults :ling] was unset, so every plain
  ;; spawn was refused once hive-guard mounted. The route is now the backend
  ;; default the spawn-route slot names.
  (let [prev (slot/get-router)
        started (atom [])]
    (try
      (slot/set-router! (stub/make-router backend-default))
      (with-ext* {admission/ext-key unknown-provider-admission}
        (fn []
          (with-redefs [strategy/strategy-spawn! (fn [_ling opts & _]
                                                   (swap! started conj opts) "x")]
            (let [ling (ling-spawn/->ling "adm-plain" {:cwd "/tmp" :spawn-mode :headless})
                  route (admission/route-of ling {:task "t"})]
              (is (= {:provider "venice" :model "deepseek-v4-1-flash-1214"}
                     (select-keys route [:provider :model]))
                  "admission judges the backend default, not an empty route")
              (is (nil? (admission/admission-refusal route)))
              (is (nil? (:spawn/refusal
                         (try (proto/spawn! ling {:task "t"}) nil
                              (catch clojure.lang.ExceptionInfo e (ex-data e)))))
                  "the plain spawn passes admission (what follows it is the backend's)")))))
      (finally (if (slot/noop? prev) (slot/clear-router!) (slot/set-router! prev))))))

(deftest a-named-model-or-provider-is-not-replaced-by-the-default
  (binding [admission/*default-route* (constantly {:provider "venice" :model "default-m"})]
    (is (= {:provider "anthropic" :model "claude-opus-5-5"}
           (select-keys (admission/route-of {} {:provider "anthropic" :model "claude-opus-5-5"})
                        [:provider :model])))
    (is (= {:provider nil :model "claude-opus-5-5"}
           (select-keys (admission/route-of {} {:model "claude-opus-5-5"}) [:provider :model])))
    (is (= {:provider "venice" :model "default-m"}
           (select-keys (admission/route-of {:provider "" :model " "} {}) [:provider :model]))
        "blank reads as unnamed")))

(deftest with-no-router-the-route-is-nil-and-defined
  (let [prev (slot/get-router)]
    (try
      (slot/clear-router!)
      (is (= {:provider nil :model nil} (admission/default-route)))
      (is (= {:provider nil :model nil}
             (select-keys (admission/route-of {} {}) [:provider :model])))
      (finally (when-not (slot/noop? prev) (slot/set-router! prev))))))

(deftest admission-sessions-are-the-spawner-and-parent
  ;; Finding 5: hive-guard files an operator yes under the same key it reads
  ;; these under (hive-guard.spawn-model/session-key: the coordinator lane).
  (binding [admission/*default-route* (constantly {:provider nil :model nil})]
    (is (= ["coordinator:a2f8cfa6"]
           (:sessions (admission/route-of {} {:spawned-by "coordinator:a2f8cfa6"
                                              :parent "coordinator:a2f8cfa6"}))))
    (is (= ["coordinator:a2f8cfa6" "ling-1"]
           (:sessions (admission/route-of {} {:spawned-by "coordinator:a2f8cfa6" :parent "ling-1"}))))))

(deftest admission-refusal-contract
  (testing "no admission registered admits everything"
    (is (nil? (admission/admission-refusal {:provider "x" :model "y"} nil))))
  (testing "a throwing admission refuses (fail closed) and names the route"
    (let [r (admission/admission-refusal {:provider "venice" :model "m"}
                                         (fn [_] (throw (ex-info "boom" {}))))]
      (is (true? (:refused r)))
      (is (= "spawn-admission-failed" (:reason r)))
      (is (str/includes? (:message r) "venice:m"))))
  (testing "a non-verdict answer refuses"
    (is (:refused (admission/admission-refusal {:provider "p" :model "m"} (constantly :ok)))))
  (testing "nil admits"
    (is (nil? (admission/admission-refusal {:provider "p" :model "m"} (constantly nil))))))
