(ns hive-mcp.agent.provider.gemini-test
  "Gemini is a SUBSCRIPTION provider with a credential that lives outside the
   secret store (the Gemini CLI login file, or GEMINI_API_KEY). The invariants
   under test:

     1. :gemini and its :google alias are registry entries that dispatch to the
        Gemini Code Assist client and route on the router.
     2. Every Gemini model spelling routes there and nowhere else, and a keyed
        OpenAI-compat provider refuses it.
     3. Discovery still hands out only OpenAI-compat providers, so :gemini never
        becomes the auto-selected provider for a keyed spawn.
     4. Spawn preflight refuses a missing credential cleanly instead of letting
        the first turn fail, and never leaks the token it found."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.agent.cider :as cider]
            [hive-mcp.agent.provider :as provider]
            [hive-mcp.agent.provider.model :as model]
            [hive-mcp.agent.provider.policy :as policy]
            [hive-mcp.agent.provider.preflight :as preflight]
            [hive-mcp.config.core :as config]
            [hive-mcp.config.source :as source]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private keys [:gemini :google])

(defn- with-empty-config
  "Run F over a config that seeds nothing of its own, so the assertions read the
   SEED rather than the developer's config.edn."
  [f]
  (binding [config/*config-source* (source/static-source {})]
    (f)))

(defn- with-creds
  "Run F with the Gemini credential probe answering SOURCE (:login-file,
   :api-key, or nil for absent)."
  [source f]
  (with-redefs [preflight/gemini-credential-source (constantly source)]
    (f)))

;; =============================================================================
;; Registration
;; =============================================================================

(deftest both-spellings-are-registered-dispatch-routed-test
  (with-empty-config
    (fn []
      (doseq [k keys]
        (testing (str k " is a dispatch-routed, keyless subscription entry")
          (let [entry (get (provider/effective-registry) k)]
            (is (some? entry) "the seed carries it")
            (is (= :gemini-oauth (:dispatch entry)))
            (is (nil? (:secret-key entry))
                "no secret-key: the credential is a file or an env var")
            (is (= :gemini-login (get-in entry [:auth-probe :kind])))
            (is (some? (model/dispatch-routed? entry)))
            (is (not (model/openai-compat? entry)))
            (is (true? (model/valid-provider-entry? entry)))))))))

(deftest both-spellings-route-on-the-router-test
  (is (= :gemini (cider/router-key :gemini)))
  (is (= :gemini (cider/router-key :google)))
  (is (nil? (cider/router-key :nope))))

(deftest discovery-still-yields-only-openai-compat-test
  (with-empty-config
    (fn []
      (let [order (set (provider/effective-priority))]
        (doseq [k keys]
          (is (not (contains? order k))
              "a dispatch-routed provider is never auto-selected")))
      (is (not (contains? (set (provider/available-providers)) :gemini))))))

;; =============================================================================
;; Routing
;; =============================================================================

(deftest every-spelling-routes-to-gemini-test
  (with-empty-config
    (fn []
      (let [registry (provider/effective-registry)]
        (doseq [[model expected] [["gemini-2.5-pro"  {:provider :gemini :model "gemini-2.5-pro"}]
                                  ["google/gemini-2.5-pro" {:provider :gemini :model "gemini-2.5-pro"}]
                                  ["gemini/gemini-2.5-flash" {:provider :gemini :model "gemini-2.5-flash"}]
                                  ["gemini"         {:provider :gemini :model nil}]
                                  ["google"         {:provider :gemini :model nil}]
                                  ["GEMINI-2.5-PRO" {:provider :gemini :model "GEMINI-2.5-PRO"}]]]
          (is (= expected (policy/subscription-route registry model)) (str model)))))))

(deftest a-keyed-provider-refuses-a-gemini-model-test
  (with-empty-config
    (fn []
      (let [registry (provider/effective-registry)
            refusal (policy/model-refusal registry :openrouter "gemini-2.5-pro")]
        (is (= :model-denied-for-provider (:error refusal)))
        (is (= "gemini" (:pattern refusal)))
        (is (re-find #"Gemini" (:fix refusal))))
      (is (nil? (policy/model-refusal (provider/effective-registry)
                                      :gemini "gemini-2.5-pro"))
          "the subscription provider itself refuses nothing"))))

(deftest explicit-gemini-provider-wins-over-the-prefix-test
  (with-empty-config
    (fn []
      (is (= {:provider :gemini :model "gemini-2.5-pro"}
             (policy/resolve-routing (provider/effective-registry)
                                     {:provider :gemini :model "gemini-2.5-pro"})))
      (is (= {:provider :gemini :model "gemini-2.5-pro"}
             (policy/resolve-routing (provider/effective-registry)
                                     {:model "gemini:gemini-2.5-pro"}))))))

(deftest gemini-serves-only-its-own-family-test
  (with-empty-config
    (fn []
      (let [registry (provider/effective-registry)]
        (is (nil? (policy/routing-refusal registry :gemini "gemini-2.5-pro")))
        (is (= :model-unroutable-on-provider
               (:error (policy/routing-refusal registry :gemini "mistral-large"))))))))

;; =============================================================================
;; Preflight: refusal, and no leak
;; =============================================================================

(deftest missing-credential-is-refused-cleanly-test
  (with-empty-config
    (fn []
      (with-creds nil
        (fn []
          (doseq [k [:gemini :google "gemini"]]
            (let [r (preflight/refusal k)]
              (testing (str k)
                (is (= :provider-credential-rejected (:error r)))
                (is (= 401 (:status r)))
                (is (re-find (re-pattern (name (keyword k))) (:fix r))
                    "the fix names the provider that was refused")))))))))

(deftest a-present-credential-passes-preflight-test
  (with-empty-config
    (fn []
      (doseq [source [:login-file :api-key]]
        (with-creds source
          (fn []
            (doseq [k keys]
              (is (nil? (preflight/refusal k)) (str k " via " source)))))))))

(deftest preflight-never-returns-a-token-test
  (with-empty-config
    (fn []
      (with-creds :login-file
        (fn []
          (let [r (preflight/refusal :gemini)]
            (is (nil? r))
            (is (not (re-find #"[A-Za-z0-9_\-]{30,}" (pr-str r)))
                "the answer is nil here; nothing token-shaped appears")))))))

(deftest credential-probe-answers-without-a-secret-key-test
  (with-empty-config
    (fn []
      (is (= {:probe {:kind :gemini-login} :secret nil}
             (provider/credential-probe :gemini))
          "a keyless probe entry answers with :secret nil, not nil")
      (is (= {:probe {:kind :gemini-login} :secret nil}
             (provider/credential-probe :google))))))

(deftest a-keyless-entry-without-a-probe-answers-nil-test
  (with-empty-config
    (fn []
      (is (nil? (provider/credential-probe :codex))
          ":codex has no probe, so there is nothing to ask")
      (is (nil? (provider/credential-probe :nope))))))

(deftest gemini-credential-source-prefers-the-login-file-test
  (is (= :login-file (preflight/gemini-credential-source-of true true))
      "the subscription login wins over an API key")
  (is (= :login-file (preflight/gemini-credential-source-of true false)))
  (is (= :api-key (preflight/gemini-credential-source-of false true)))
  (is (nil? (preflight/gemini-credential-source-of false false))))

(deftest the-login-file-path-follows-gemini-cli-home-test
  (is (re-find #"\.gemini/oauth_creds\.json$" (str @preflight/gemini-creds-file))))
