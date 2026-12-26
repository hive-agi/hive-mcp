(ns hive-mcp.tools.agent.spawn-route-slot-test
  "Card 20261209175625-74469859 [SPAWN-ROUTE-C]. The spawn path asks the
   hive-spi spawn-route slot for a route and forwards whatever it answers.

   Every test installs `hive-spi.agent.spawn-route.stub` in the slot (no
   with-redefs): the stub resolves from a canned table, records its calls and
   answers a settable preflight. Covered:
     - passthrough with no router installed (the Noop): spawn still works;
     - a routed request reaching the backend with provider/model/substrate
       from the stub;
     - a refusal returned to the caller as the spawn refusal;
     - a preflight refusal refusing the spawn;
     - tier-route skipping a route the slot refuses."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.agent.ling.headless-registry :as headless]
            [hive-mcp.agent.ling.lifecycle :as lifecycle]
            [hive-mcp.agent.protocol :as proto]
            [hive-mcp.config.tier-route :as tier-route]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-spi.addon.headless :as headless-spi]
            [hive-spi.agent.spawn-route :as sr]
            [hive-spi.agent.spawn-route.registry :as slot]
            [hive-spi.agent.spawn-route.stub :as stub]))
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; The spawn path preflights a provider only when the resolved mode is a
;; REGISTERED headless backend. A dummy one lets the gate run without a real
;; backend; it is registered for the whole namespace and removed after.
(def ^:private dummy-backend
  (reify headless-spi/IHeadlessBackend
    (headless-id [_] :headless)
    (headless-spawn! [_ _ _] "dummy-ling")
    (headless-dispatch! [_ _ _] nil)
    (headless-status [_ _ _] nil)
    (headless-kill! [_ _] {:killed? true :id "dummy-ling"})
    (headless-interrupt! [_ _] {:success? false :ling-id "dummy-ling"
                                :reason :not-supported})))

(defn- with-dummy-headless [f]
  (headless/register-headless! :headless dummy-backend)
  (try (f)
       (finally (headless/deregister-headless! :headless))))

(use-fixtures :each with-dummy-headless)

(defn- with-router
  "Run THUNK with STUB installed in the slot (or the Noop when STUB is nil),
   restoring the previous router afterwards."
  [stub-or-nil thunk]
  (let [prev (slot/get-router)]
    (try
      (if stub-or-nil (slot/set-router! stub-or-nil) (slot/clear-router!))
      (thunk)
      (finally
        (if (slot/noop? prev) (slot/clear-router!) (slot/set-router! prev))))))

(defn- spawn-with
  "Run `handle-spawn` with PARAMS. Answers {:res :opts :ling}: the MCP
   response, the opts the spawn boundary was handed and the Ling record (nil
   when nothing was spawned). The kanban claim and the slave registry are
   stubbed so nothing leaves the JVM."
  [params]
  (let [captured (atom nil)]
    (with-redefs [proto/spawn! (fn [ling opts]
                                 (reset! captured {:ling ling :opts opts})
                                 "ling-new")
                  spawn/kanban-claim-refusal (constantly nil)]
      (binding [spawn/*get-slave* (constantly nil)
                spawn/*editor-reachable?* (constantly true)]
        (let [res (spawn/handle-spawn
                   (merge {:type "ling" :cwd "/tmp/spawn-route-slot"
                           :spawn_mode "headless" :project_id "spawn-route-slot-test"
                           :_caller_id "coordinator:t1" :task "probe"}
                          params))]
          (assoc @captured :res res))))))

(defn- response-body [res]
  (json/read-str (:text res) :key-fn keyword))

(deftest passthrough-with-no-router-installed
  (testing "the Noop passes provider and model through untouched and spawns"
    (with-router nil
      (fn []
        (let [{:keys [res opts ling]} (spawn-with {:provider "any-vendor"
                                                   :model "any-model"})]
          (is (not (:isError res)) (:text res))
          (is (= "any-vendor" (:provider opts)))
          (is (= "any-model" (:model opts)))
          (is (= "ling-new" (:agent-id (response-body res))))
          (testing "the ling ctx carries the same provider and model"
            (is (= "any-vendor" (:provider (lifecycle/ling-ctx ling))))
            (is (= "any-model" (:model (lifecycle/ling-ctx ling))))))))))

(deftest a-routed-request-reaches-the-backend
  (let [router (stub/make-router
                {{:provider "gemini" :model "gemini-4-hydrogen"}
                 {:provider "google" :model "gemini-4-hydrogen"
                  :available-models? ["gemini-4-hydrogen" "gemini-4-flash"]
                  :substrate :substrate/oauth}})]
    (with-router router
      (fn []
        (let [{:keys [res opts ling]} (spawn-with {:provider "gemini"
                                                   :model "gemini-4-hydrogen"})]
          (is (not (:isError res)) (:text res))
          (testing "provider, model and substrate come from the stub, forwarded unchanged"
            (is (= "google" (:provider opts)))
            (is (= "gemini-4-hydrogen" (:model opts)))
            (is (= :substrate/oauth (:substrate opts))))
          (testing "the requested model and the available list ride along"
            (is (= "gemini-4-hydrogen" (:requested-model opts)))
            (is (= ["gemini-4-hydrogen" "gemini-4-flash"] (:available-models opts))))
          (testing "the ling ctx the headless backend reads carries provider, model and substrate"
            (let [ctx (lifecycle/ling-ctx ling)]
              (is (= "google" (:provider ctx)))
              (is (= "gemini-4-hydrogen" (:model ctx)))
              (is (= :substrate/oauth (:substrate ctx)))))
          (testing "the router was asked exactly once, with the raw strings"
            (is (= [{:provider "gemini" :model "gemini-4-hydrogen"
                     :agent-type :ling :spawn-mode "headless"}]
                   (stub/calls router))))
          (testing "the response reports the routed provider and model"
            (let [body (response-body res)]
              (is (= "google" (:provider body)))
              (is (= "gemini-4-hydrogen" (:model body))))))))))

(deftest a-route-refusal-is-the-spawn-refusal
  (let [router (stub/make-router {})]
    (with-router router
      (fn []
        (let [{:keys [res opts ling]} (spawn-with {:provider "no-such-vendor"})
              body (response-body res)]
          (testing "nothing is spawned"
            (is (nil? opts))
            (is (nil? ling)))
          (testing "the refusal is returned as data with the slot's error, message and fix"
            (is (str/includes? (str (:error body)) "unknown-route"))
            (is (string? (:message body)))
            (is (string? (:fix body)))))))))

(deftest a-preflight-refusal-refuses-the-spawn
  (let [refusal (sr/refusal :spawn-route/missing-key
                            "no credential for the routed provider"
                            "configure the provider's key")
        router (stub/make-router
                {{:provider "gemini" :model "gemini-4-hydrogen"}
                 {:provider "venice" :model "gemini-4-hydrogen"}}
                {:preflight refusal})]
    (with-router router
      (fn []
        (let [{:keys [res opts ling]} (spawn-with {:provider "gemini"
                                                   :model "gemini-4-hydrogen"})]
          (testing "nothing is spawned"
            (is (nil? opts))
            (is (nil? ling)))
          (testing "the refusal names the fix"
            (is (:isError res))
            (is (str/includes? (:text res) "configure the provider's key"))))))))

(deftest tier-route-skips-a-route-the-slot-refuses
  (let [refusal (sr/refusal :spawn-route/rate-limited
                            "venice is rate-limited"
                            "wait for the hold to open")]
    (with-router nil
      (fn []
        (testing "with no router the Noop refuses nothing: every prefixed route passes"
          (is (nil? (tier-route/default-preflight "venice:x")))
          (is (nil? (tier-route/default-preflight "opus"))))
        (testing "a live 402 marker still skips its provider before the slot is asked"
          (tier-route/record-credit-exhausted! :venice)
          (try
            (let [r (tier-route/default-preflight "venice:x")]
              (is (= :provider-credit-exhausted (:error r))))
            (finally (tier-route/clear-credit-exhausted! :venice))))))
    (with-router (stub/make-router {} {:preflight refusal})
      (fn []
        (testing "a slot refusal skips the route"
          (let [r (tier-route/default-preflight "venice:x")]
            (is (= :spawn-route/rate-limited (:error r)))
            (is (str/includes? (:fix r) "wait"))))
        (testing "choose-route skips the refused route and takes the next"
          (let [choice (tier-route/choose-route ["venice:x" "opus"]
                                                {"venice:x" refusal "opus" nil})]
            (is (= "opus" (:route choice)))
            (is (= 1 (count (:skipped choice))))))
        (testing "a bare route passes without asking the slot"
          (is (nil? (tier-route/default-preflight "opus"))))))))

(deftest the-agent-tool-docs-when-no-router-is-installed
  (with-router nil
    (fn []
      (let [docs ((requiring-resolve 'hive-mcp.tools.consolidated.agent/param-docs))]
        (is (string? (:model docs)))
        (is (string? (:provider docs)))))))

(deftest the-agent-tool-docs-come-from-the-installed-router
  (with-router (stub/make-router {} {:docs {:model "MODEL DOCS" :provider "PROVIDER DOCS"}})
    (fn []
      (let [docs ((requiring-resolve 'hive-mcp.tools.consolidated.agent/param-docs))]
        (is (= "MODEL DOCS" (:model docs)))
        (is (= "PROVIDER DOCS" (:provider docs)))))))

(deftest the-advertised-agent-tool-docs-refresh-after-a-router-is-installed
  (testing "an installed router's docs reach the ADVERTISED schema, not just param-docs"
    (let [dh       (requiring-resolve 'hive-mcp.dispatch.handler/current)
          doc      (fn [v k] (get-in (dh @v) [:inputSchema :properties k :description]))
          agent-td (requiring-resolve 'hive-mcp.tools.consolidated.agent/tool-def)
          swarm-td (requiring-resolve 'hive-mcp.tools.consolidated.swarm/tool-def)]
      (with-router nil
        (fn []
          (is (not= "MODEL DOCS" (doc agent-td "model"))
              "before install the neutral sentence stands")
          (is (not= "MODEL DOCS" (doc swarm-td "model")))))
      (with-router (stub/make-router {} {:docs {:model "MODEL DOCS" :provider "PROVIDER DOCS"}})
        (fn []
          (is (= "MODEL DOCS" (doc agent-td "model")))
          (is (= "PROVIDER DOCS" (doc agent-td "provider")))
          (is (= "MODEL DOCS" (doc swarm-td "model"))
              "the swarm root folds the agent tool's live docs too")
          (is (= "PROVIDER DOCS" (doc swarm-td "provider")))))
      (with-router nil
        (fn []
          (is (not= "MODEL DOCS" (doc agent-td "model"))
              "clearing the slot returns the neutral sentence")
          (is (not= "MODEL DOCS" (doc swarm-td "model"))))))))
