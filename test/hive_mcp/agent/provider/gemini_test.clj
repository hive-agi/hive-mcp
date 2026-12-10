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

;; Named `gemini-keys`, not `keys`: a bare `keys` shadowed clojure.core/keys
;; in this namespace and clj-kondo flagged every use.
(def ^:private gemini-keys [:gemini :google])

(def ^:private token-shaped
  "A token-shaped run of at least 30 id characters: what a leaked credential
   would look like if one ever reached an answer or a log line."
  #"[A-Za-z0-9_\-]{30,}")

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
      (doseq [k gemini-keys]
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
        (doseq [k gemini-keys]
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
      (let [registry (provider/effective-registry)]
        (doseq [[k m] [[:openrouter "gemini-2.5-pro"]
                       [:venice "google/gemini-2.5-pro"]
                       [:openrouter "gemini/gemini-2.5-flash"]]]
          (testing (str k " " m)
            (let [refusal (policy/model-refusal registry k m)]
              (is (= :model-denied-for-provider (:error refusal))
                  "the whole gemini-* family is subscription-only")
              (is (contains? #{"^gemini-" "^gemini[:/]" "^google/gemini-"} (:pattern refusal))
                  "claimed by a gemini-family pattern, never by a bare google/")
              (is (re-find #"Gemini" (:fix refusal))))))
        (is (nil? (policy/model-refusal registry :gemini "gemini-2.5-pro"))
            "the subscription provider itself refuses nothing")))))

;; The regression this guards: a bare "^google/" refused EVERY Google model,
;; stranding gemma, codegemma and imagen on no provider at all, since the
;; :gemini route ("^google/gemini-") never claimed them either.
(deftest other-google-models-stay-on-keyed-providers-test
  (with-empty-config
    (fn []
      (let [registry (provider/effective-registry)]
        (doseq [m ["google/gemma-3-27b-it" "google/codegemma-7b" "google/imagen-3"]]
          (testing m
            (is (nil? (policy/model-refusal registry :venice m))
                "Venice keeps serving the non-Gemini Google models")
            (is (nil? (policy/model-refusal registry :openrouter m)))
            (is (nil? (policy/subscription-route registry m))
                "and no subscription route steals them from it")))))))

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
            (doseq [k gemini-keys]
              (is (nil? (preflight/refusal k)) (str k " via " source)))))))))

(deftest preflight-never-returns-a-token-test
  (with-empty-config
    (fn []
      (letfn [(leak [x] (re-find token-shaped (pr-str x)))
              (answer [source]
                (with-creds source
                  (fn []
                    (let [r     (preflight/refusal :gemini)
                          probe (preflight/probe-credential {:kind :gemini-login} nil)]
                      {:refusal r :probe probe :leak (leak [r probe])}))))]
        (testing "credential PRESENT: no refusal, and neither the answer nor the probe carries a token"
          (doseq [source [:login-file :api-key]]
            (let [{:keys [refusal probe leak]} (answer source)]
              (is (nil? refusal) (str source))
              (is (= 200 (:status probe)) "the probe only reports a status")
              (is (= source (:source probe)) "and the SOURCE, never the credential")
              (is (nil? leak) (str source " leaked a token: " leak)))))
        (testing "credential ABSENT: the refusal is the whole payload, and it is token-free too"
          (let [{:keys [refusal probe leak]} (answer nil)]
            (is (= :provider-credential-rejected (:error refusal)))
            (is (= 401 (:status probe)))
            (is (nil? (:source probe)))
            (is (nil? leak) (str "the refusal leaked a token: " leak))
            (is (re-find #"GEMINI_API_KEY" (:fix refusal))
                "the refusal names the env var, never its value")))))))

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
  (testing "with no subscriptions entry the path is the CLI's own home, never a bare cwd file"
    (let [path (str @preflight/gemini-creds-file)]
      (is (re-find #"\.gemini/oauth_creds\.json$" path) path)
      (is (re-find (re-pattern (java.util.regex.Pattern/quote
                                (or (not-empty (System/getenv "GEMINI_CLI_HOME"))
                                    (System/getProperty "user.home"))))
                   path)
          "GEMINI_CLI_HOME, else the user home, exactly as hive-agent resolves it")))
  (testing "a subscriptions :credentials-file wins, and :oauth-creds is its alias"
    (is (= "/tmp/creds-a.json"
           (str (preflight/gemini-creds-file-of {:credentials-file "/tmp/creds-a.json"}))))
    (is (= "/tmp/creds-b.json"
           (str (preflight/gemini-creds-file-of {:oauth-creds "/tmp/creds-b.json"}))))
    (is (= "/tmp/creds-a.json"
           (str (preflight/gemini-creds-file-of {:credentials-file "/tmp/creds-a.json"
                                                 :oauth-creds "/tmp/creds-b.json"})))
        ":credentials-file outranks the alias"))
  (testing "an empty or absent entry falls back to the CLI home"
    (is (re-find #"\.gemini/oauth_creds\.json$"
                 (str (preflight/gemini-creds-file-of nil))))
    (is (re-find #"\.gemini/oauth_creds\.json$"
                 (str (preflight/gemini-creds-file-of {}))))))
