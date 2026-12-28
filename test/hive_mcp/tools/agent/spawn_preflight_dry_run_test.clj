(ns hive-mcp.tools.agent.spawn-preflight-dry-run-test
  "Card 20261215161141-29253899 [HIVE-FB-2 SPAWN-PREFLIGHT], feedback
   2026-12-15 items 1, 2, 8: spawn says what it will run and refuses what
   cannot run, with the cause, before any process starts.

   - an abstract headless spawn runs on a backend that DECLARES the routed
     provider; a named backend asked for a provider it does not declare is
     refused with the cause;
   - a credential refusal carries the router's sentence;
   - the answer reports requested-mode and backend separately, and every
     backend name a spawn reports is accepted back as spawn_mode;
   - dry_run starts nothing and answers backend/provider/model/effort, the
     rule behind each, the preflight verdict, the vessel need and the
     admission verdict (the :spawn/admission key of guard-route-pin).

   No network, no config: the spawn boundary is stubbed, the slot is the
   hive-spi stub, backends are registered stubs."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.agent.ling.headless-registry :as hreg]
            [hive-mcp.agent.protocol :as proto]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-spi.addon.headless :as headless]
            [hive-spi.agent.spawn-route :as sr]
            [hive-spi.agent.spawn-route.registry :as slot]
            [hive-spi.agent.spawn-route.stub :as stub]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- backend [id]
  (reify headless/IHeadlessBackend
    (headless-id [_] id)
    (headless-spawn! [_ ctx _] (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ _ _] nil)
    (headless-kill! [_ _] nil)
    (headless-interrupt! [_ _] nil)))

(defn- with-backends [f]
  (hreg/clear-registry!)
  ;; the Claude CLI backend ranks first but serves only claude; the agent
  ;; door ranks lower and serves openai (codex) and venice too
  (hreg/register-headless! :fb2-claude-cli (backend :fb2-claude-cli) {:provides #{:claude :anthropic} :priority 20})
  (hreg/register-headless! :fb2-door (backend :fb2-door) {:provides #{:anthropic :openai :codex :venice} :priority 10})
  (try (f) (finally (hreg/clear-registry!))))

(use-fixtures :each with-backends)

(def ^:private routes
  {{:provider nil :model "gpt-6-sol"}       {:provider "openai" :model "gpt-6-sol"}
   {:provider nil :model "venice-model-3"}  {:provider "venice" :model "venice-model-3"}
   {:provider nil :model "claude-sonnet"}   {:provider "anthropic" :model "claude-sonnet"}})

(defn- spawn-with
  "handle-spawn PARAMS against a stub router; {:res :body :opts :ling}."
  ([params] (spawn-with params {}))
  ([params router-opts]
   (let [captured (atom nil)
         prev (slot/get-router)]
     (try
       (slot/set-router! (stub/make-router routes router-opts))
       (with-redefs [proto/spawn! (fn [ling opts] (reset! captured {:ling ling :opts opts}) "ling-new")
                     spawn/kanban-claim-refusal (constantly nil)]
         (binding [spawn/*get-slave* (constantly nil)
                   spawn/*editor-reachable?* (constantly false)]
           (let [res (spawn/handle-spawn (merge {:type "ling" :cwd "/tmp" :spawn_mode "headless"
                                                 :project_id "fb2-test" :_caller_id "coordinator:t1"
                                                 :task "probe"}
                                                params))]
             (assoc @captured :res res
                    :body (try (json/read-str (:text res) :key-fn keyword) (catch Exception _ nil))))))
       (finally (if (slot/noop? prev) (slot/clear-router!) (slot/set-router! prev)))))))

(deftest headless-routes-by-the-providers-each-backend-declares
  (testing "an openai model skips the claude-only backend and runs on the door"
    (let [{:keys [body ling]} (spawn-with {:model "gpt-6-sol"})]
      (is (= :fb2-door (:spawn-mode ling)))
      (is (= "headless" (:requested-mode body)))
      (is (= "fb2-door" (:backend body)))
      (is (str/includes? (:backend-rule body) "does not declare provider openai"))))
  (testing "a claude model takes the higher-priority claude backend"
    (is (= :fb2-claude-cli (:spawn-mode (:ling (spawn-with {:model "claude-sonnet"}))))))
  (testing "a named backend that does not declare the provider is refused with the cause"
    (let [{:keys [ling body]} (spawn-with {:model "gpt-6-sol" :spawn_mode (subs (str :fb2-claude-cli) 1)})]
      (is (nil? ling))
      (is (= "provider-not-served" (:error body)))
      (is (str/includes? (:message body) "does not serve provider openai")))))

(deftest a-reported-backend-name-is-accepted-back
  (let [first-spawn (spawn-with {:model "gpt-6-sol"})
        reported (:backend (:body first-spawn))
        again (spawn-with {:model "gpt-6-sol" :spawn_mode reported})]
    (is (some? (:ling again)) (str "spawn_mode " reported " was refused"))
    (is (= reported (:requested-mode (:body again))))
    (is (some #{reported} (spawn/accepted-modes)))))

(deftest a-missing-key-is-refused-before-any-process-starts
  (let [msg "provider venice has no key (secret :venice-api-key); set it or pick another model"
        {:keys [res ling]} (spawn-with {:model "venice-model-3"}
                                       {:preflight (sr/refusal :spawn-route/missing-key msg
                                                               "set VENICE_API_KEY or the hive secret venice-api-key, or pick another model")})]
    (is (nil? ling))
    (is (:isError res))
    (is (str/includes? (:text res) msg))))

(deftest dry-run-answers-what-would-run-and-starts-nothing
  (let [{:keys [ling body]} (spawn-with {:model "gpt-6-sol" :effort "high" :dry_run true})]
    (is (nil? ling) "no process")
    (is (true? (:dry_run body)))
    (is (false? (:spawned body)))
    (is (= ["openai" "gpt-6-sol" "high"] [(:provider body) (:model body) (:effort body)]))
    (is (every? string? (vals (:because body))))
    (is (= #{:backend :provider :model :effort} (set (keys (:because body)))))
    (is (map? (:preflight body)))
    (is (false? (get-in body [:admission :checked?])) "the admission seam is named when empty"))
  (testing "a failing preflight is reported, not thrown"
    (let [{:keys [ling body]} (spawn-with {:model "venice-model-3" :dry_run true}
                                          {:preflight (sr/refusal :spawn-route/missing-key
                                                                  "provider venice has no key (secret :venice-api-key); set it or pick another model"
                                                                  "set VENICE_API_KEY")})]
      (is (nil? ling))
      (is (false? (:would-spawn body)))
      (is (false? (get-in body [:preflight :ok?])))))
  (testing "the admission seam's refusal is reported"
    (ext/register! :spawn/admission (fn [_] {:reason "spawn-model-off-policy" :message "not in the matrix"}))
    (try
      (let [{:keys [body]} (spawn-with {:model "gpt-6-sol" :dry_run true})]
        (is (false? (:would-spawn body)))
        (is (= "not in the matrix" (get-in body [:admission :refusal :message]))))
      (finally (ext/deregister! :spawn/admission)))))

(deftest a-vessel-mode-says-so-and-names-headless
  (let [{:keys [ling body]} (spawn-with {:model "claude-sonnet" :spawn_mode "vterm" :dry_run true})]
    (is (nil? ling))
    (is (= "emacs-daemon" (get-in body [:vessel :needs])))
    (is (= "headless" (get-in body [:vessel :alternative])))
    (is (false? (get-in body [:preflight :ok?])) "no Emacs answered: refused up front")
    (is (some #(str/includes? (str (:message %)) "spawn_mode=\"headless\"")
              (get-in body [:preflight :refusals]))))
  (testing "the default spawn needs no editor (the shipped default mode is headless)"
    (is (nil? (:vessel (:body (spawn-with {:model "gpt-6-sol" :spawn_mode nil :dry_run true})))))))

(deftest batch-spawn-dry-run-plans-every-op
  (let [prev (slot/get-router)]
    (try
      (slot/set-router! (stub/make-router routes))
      (with-redefs [proto/spawn! (fn [_ _] (throw (ex-info "spawned in a dry run" {})))
                    spawn/kanban-claim-refusal (constantly nil)]
        (binding [spawn/*get-slave* (constantly nil)
                  spawn/*editor-reachable?* (constantly false)]
          (let [res ((requiring-resolve 'hive-mcp.tools.consolidated.agent/batch-spawn-dry-run)
                     {:type "ling" :cwd "/tmp" :project_id "fb2-test" :_caller_id "coordinator:t1"
                      :dry_run true
                      :operations [{:id "a" :model "gpt-6-sol" :task "x"}
                                   {:id "b" :model "claude-sonnet" :spawn_mode "vterm" :task "y"}]})
                body (json/read-str (:text res) :key-fn keyword)]
            (is (false? (:executed body)))
            (is (= ["a" "b"] (mapv :op (:planned body))))
            (is (= "fb2-door" (:backend (first (:planned body)))))
            (is (= "headless" (get-in (second (:planned body)) [:vessel :alternative])))
            (is (false? (:would-spawn body)) "op b needs Emacs, which did not answer"))))
      (finally (if (slot/noop? prev) (slot/clear-router!) (slot/set-router! prev))))))
