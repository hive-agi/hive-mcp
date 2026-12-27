(ns hive-mcp.tools.agent.spawn-effort-test
  "The `effort` spawn parameter: declared on the agent and workflow tool
   schemas, validated against the headless backend's own vocabulary through
   the `hive-mcp.agent.effort` port, threaded onto the ling and into the spawn
   ctx the backend receives, and echoed on the spawn surface and `agent status`.

   Every test drives a port or a protocol stub. No with-redefs."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-spi.addon.headless :as headless]
            [hive-mcp.extensions.effort :as effort]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.agent.ling.headless-registry :as headless-registry]
            [hive-mcp.agent.ling.lifecycle :as lifecycle]
            [hive-mcp.agent.ling.spawn :as ling-spawn]
            [hive-mcp.agent.ling.strategy :as strategy]
            [hive-mcp.batch.cli-adapter :as bca]
            [hive-mcp.tools.agent.helpers :as helpers]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.tools.consolidated.agent :as c-agent]
            [hive-mcp.tools.consolidated.workflow :as c-workflow]
            [hive-mcp.tools.consolidated.workflow.spawn :as forge-spawn]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private backend-order
  "The canonical levels a backend would name, standing in for
   hive-agent.llm.reasoning/effort-order."
  [:minimal :low :medium :high :xhigh :max :ultra])

(defn- recording-backend
  "A protocol-stub IHeadlessBackend recording every spawn ctx and opts."
  [calls]
  (reify headless/IHeadlessBackend
    (headless-id [_] :recording)
    (headless-spawn! [_ ctx opts] (swap! calls conj {:ctx ctx :opts opts}) (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ _ _] nil)
    (headless-kill! [_ _] {:killed? true})
    (headless-interrupt! [_ _] {:success? true})))

(deftest effort-validation-uses-the-backends-own-vocabulary
  (testing "the backend's levels are the enum; a keyword or its string spelling passes"
    (is (= :high (effort/validate backend-order :high)))
    (is (= :high (effort/validate backend-order "high")))
    (is (= [:minimal :low :medium :high :xhigh :max :ultra]
           (mapv #(effort/validate backend-order %) backend-order))))
  (testing "an unknown level is refused with the backend's own error vocabulary"
    (let [e (try (effort/validate backend-order "bogus") nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e))
      (is (= :reasoning/invalid-effort (:error (ex-data e))))
      (is (= "bogus" (:given (ex-data e))))
      (is (= backend-order (:accepted (ex-data e))))))
  (testing "with no backend on the classpath nothing is enumerated and nothing is refused"
    (is (= :anything (effort/validate nil "anything")))
    (is (= :high (effort/validate nil :high))))
  (testing "absent is absent"
    (is (nil? (effort/validate backend-order nil)))))

(deftest the-levels-are-read-from-the-registered-extension
  (let [k effort/levels-key
        prior (ext/get-extension k)]
    (try
      (testing "nothing registered: no enum, nothing refused at the host"
        (ext/deregister! k)
        (is (nil? (effort/order)))
        (is (nil? (effort/enum)))
        (is (= {:effort :whatever} (spawn/loop-opts {:effort "whatever"} nil))))
      (testing "a registered vector is the enum, and an unknown level is refused"
        (ext/register! k (constantly backend-order))
        (is (= backend-order (effort/order)))
        (is (= (mapv name backend-order) (effort/enum)))
        (is (= {:effort :xhigh} (spawn/loop-opts {:effort "xhigh"} nil)))
        (is (= :reasoning/invalid-effort
               (try (spawn/loop-opts {:effort "bogus"} nil) nil
                    (catch clojure.lang.ExceptionInfo e (:error (ex-data e)))))))
      (testing "a registered var holding the levels is read through"
        (ext/register! k #'backend-order)
        (is (= backend-order (effort/order))))
      (testing "a registration that answers no keyword vector counts as none"
        (ext/register! k (constantly "not-levels"))
        (is (nil? (effort/order))))
      (finally
        (if prior (ext/register! k prior) (ext/deregister! k))))))

(deftest loop-opts-threads-effort-and-refuses-an-unknown-level
  (testing "a present level reaches the loop opts as a canonical keyword"
    (is (= {:effort :high} (spawn/loop-opts {:effort "high"} nil)))
    (is (= {:effort :high :llm-retries 4}
           (spawn/loop-opts {:effort "high" :llm_retries 4} nil))))
  (testing "absent effort leaves the loop opts untouched"
    (is (= {} (spawn/loop-opts {} nil)))
    (is (= {:llm-retries 2} (spawn/loop-opts {:llm_retries 2} nil))))
  (testing "an unknown level is refused at the boundary, never dropped"
    (binding [effort/*backend-order* (constantly backend-order)]
      (let [e (try (spawn/loop-opts {:effort "nope"} nil) nil
                   (catch clojure.lang.ExceptionInfo e e))]
        (is (some? e))
        (is (= :reasoning/invalid-effort (:error (ex-data e))))))))

(deftest the-ling-carries-effort-and-its-ctx-exposes-it
  (testing "->ling stores the level; ling-ctx surfaces it to the backend"
    (let [ling (ling-spawn/->ling "eff" {:cwd "/tmp/eff" :spawn-mode :claude :effort :high})]
      (is (= :high (:effort ling)))
      (is (= :high (:effort (lifecycle/ling-ctx ling))))))
  (testing "absent effort leaves the ctx key out"
    (let [ling (ling-spawn/->ling "eff" {:cwd "/tmp/eff" :spawn-mode :claude})]
      (is (nil? (:effort ling)))
      (is (not (contains? (lifecycle/ling-ctx ling) :effort))))))

(deftest the-spawn-plan-ctx-carries-effort
  ;; compute-spawn-plan is the one place the host builds the ctx a backend
  ;; receives; read through its var (no redefinition). The :recording backend
  ;; is registered so the plan's strategy resolution finds one.
  (headless-registry/register-headless! :recording (recording-backend (atom [])))
  (try
    (let [plan-of (fn [ling] (#'ling-spawn/compute-spawn-plan ling {}))]
      (testing "a ling with a level hands the backend a ctx carrying it"
        (let [ling (ling-spawn/->ling "eff" {:cwd "/tmp/eff" :spawn-mode :recording :effort :xhigh})
              plan (plan-of ling)]
          (is (= :xhigh (get-in plan [:ctx :effort])))
          (is (= :xhigh (:effort plan)) "the plan carries it for the row and the echo")))
      (testing "a ling without a level leaves the ctx unchanged"
        (let [plan (plan-of (ling-spawn/->ling "eff" {:cwd "/tmp/eff" :spawn-mode :recording}))]
          (is (not (contains? (:ctx plan) :effort)))
          (is (nil? (:effort plan))))))
    (finally (headless-registry/deregister-headless! :recording))))

(deftest the-headless-backend-receives-the-effort-ctx
  (let [calls (atom [])
        backend (recording-backend calls)]
    (headless-registry/register-headless! :recording backend)
    (try
      (let [strat (headless-registry/resolve-headless-strategy :recording)
            ling-ctx {:id "eff" :cwd "/tmp/eff" :spawn-mode :recording
                      :effort :max :model "m" :provider "venice"}]
        (strategy/strategy-spawn! strat ling-ctx {:task "t"})
        (is (= :max (get-in (first @calls) [:ctx :effort]))
            "the level the host put on the ctx reaches the backend"))
      (finally (headless-registry/deregister-headless! :recording)))))

(deftest the-spawn-response-and-agent-status-echo-the-effort
  (testing "the spawn response carries the level a ling runs at"
    (let [body (json/read-str
                (:text (#'spawn/spawn-response
                        {:success true :slave-id "s" :parent "" :type :ling
                         :mode :headless :routed-provider :venice :routed-model "m"
                         :effort :high :params {} :presets-vec []})))]
      (is (= "high" (get body "effort")))))
  (testing "an absent level leaves the key out of the response"
    (let [body (json/read-str
                (:text (#'spawn/spawn-response
                        {:success true :slave-id "s" :parent "" :type :ling
                         :mode :headless :routed-provider :venice :routed-model "m"
                         :params {} :presets-vec []})))]
      (is (not (contains? body "effort")))))
  (testing "agent status exposes the level from the ling's row"
    (is (= :high (:effort (helpers/format-agent {:slave/id "s" :ling/effort :high}))))
    (is (not (contains? (helpers/format-agent {:slave/id "s"}) :effort)))))

(deftest forge-strike-forwards-effort-through-the-spark-ports
  (let [spawned (atom [])
        ports {:spawn-agent-fn (fn [params]
                                 (swap! spawned conj params)
                                 {:text (json/write-str {:agent-id "hl-1" :success true
                                                         :spawn-mode "headless"})})
               :await-ready-fn (fn [_ _] {:ready? true})
               :send-prompt-fn (fn [_] {:type "text" :text "{}"})
               :kanban-fn (fn [_] {:type "text" :text "{}"})
               :agents-fn (fn [] [])
               :project-id-fn (fn [_] "p")}
        result (forge-spawn/spark! {:tasks [{:id "t1" :title "T"}]
                                    :directory "/tmp/forge"
                                    :spawn_mode "headless"
                                    :effort "high"}
                                   ports)]
    (is (pos? (:count result 0)))
    (is (= "high" (:effort (first @spawned)))
        "every forged ling's spawn params carry the level")))

(deftest batch-spawn-merges-effort-into-every-op
  ;; The batch handler merges the outer call's params under each op; a
  ;; wave-level effort must reach every spawned ling, and a per-op effort wins.
  (let [ops (atom [])
        handler (bca/cli-batch-handler
                 {:run-fn (fn [batch _] (reset! ops batch) {:success true :summary {:total 2}})
                  :cmd-kw :spawn
                  :tool-name "agent spawn"
                  :shared-params? true})]
    (handler {:operations [{:name "a"} {:name "b" :effort "low"}]
              :effort "high"})
    (is (= "high" (:effort (first @ops))))
    (is (= "low" (:effort (second @ops))) "the op's own level wins")))

(deftest a-mode-with-no-effort-control-refuses-effort
  (testing "a terminal mode (no headless capabilities) refuses a level, naming the mode"
    (is (string? (spawn/effort-refusal :claude {:effort :high} nil)))
    (is (re-find #":vterm" (spawn/effort-refusal :vterm {:effort :high} nil))))
  (testing "a registered headless backend carries it; absent effort refuses nothing"
    (is (nil? (spawn/effort-refusal :recording {:effort :high} #{:cap/multi-turn})))
    (is (nil? (spawn/effort-refusal :claude {} nil))))
  (testing "the spawn preflight refuses claude and vterm with an effort, Emacs reachable"
    (binding [spawn/*editor-reachable?* (constantly true)]
      (doseq [mode [:claude :vterm]]
        (let [e (try (#'spawn/ensure-ling-preflight! {:mode mode :loop-params {:effort :high}}) nil
                     (catch clojure.lang.ExceptionInfo e e))]
          (is (some? e) (str mode " never accepts an effort silently"))
          (is (= :reasoning/effort-unsupported (:error (ex-data e))))
          (is (= :high (:effort (ex-data e))))))
      (is (nil? (#'spawn/ensure-ling-preflight! {:mode :claude :loop-params {}}))
          "without effort a terminal mode passes the preflight as before"))))

(deftest the-tool-schemas-declare-effort
  (testing "the agent tool advertises the spawn effort property"
    (let [prop (get-in c-agent/tool-def [:inputSchema :properties "effort"])]
      (is (some? prop))
      (is (= "string" (:type prop)))
      (is (string? (:description prop)))
      ;; The enum is the backend's when it is on the classpath, never a second
      ;; hand-written list; absent a backend the property is an open string.
      (is (= (effort/enum) (:enum prop)))))
  (testing "the workflow tool advertises the forge strike effort property"
    (let [prop (get-in c-workflow/tool-def [:inputSchema :properties "effort"])]
      (is (some? prop))
      (is (= "string" (:type prop))))))
