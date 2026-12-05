(ns hive-mcp.agent.openai-compat-test
  "Tests for the generalized OpenAI-compatible provider system.

   Tests cover:
   - Provider registry structure
   - Provider discovery (available-providers, best-available-provider)
   - Factory functions (openai-compat-backend, auto-backend, openrouter-backend)
   - Backward compatibility"
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.agent.openrouter :as openrouter]
            [hive-mcp.agent.protocol :as proto]
            [hive-mcp.config.core :as config]
            [hive-mcp.config.test-support :as cfg-test]
            [hive-schemas.test :as hst]
            [malli.core :as m]
            [malli.error :as me]))

;; =============================================================================
;; Provider Registry
;; =============================================================================

(deftest provider-registry-structure-test
  (testing "the shipped registry conforms to the source-owned schema"
    (is (m/validate openrouter/ProviderRegistry openrouter/provider-registry)
        (str "provider-registry violates ProviderEntry: "
             (me/humanize (m/explain openrouter/ProviderRegistry
                                     openrouter/provider-registry)))))

  (testing "every provider in the discovery order has a registry entry"
    (doseq [p openrouter/provider-priority]
      (is (contains? openrouter/provider-registry p)
          (str p " is in provider-priority but has no registry entry")))))

(hst/deftrifecta-predicate provider-entry-conformance
  hive-mcp.agent.openrouter/valid-provider-entry?
  {:schema openrouter/ProviderEntry})

(deftest provider-registry-urls-test
  (testing "an OpenAI-compat entry must carry a /chat/completions endpoint"
    (let [venice (get openrouter/provider-registry :venice)]
      (is (openrouter/valid-provider-entry? venice))
      (is (not (openrouter/valid-provider-entry?
                (assoc venice :api-url "https://api.venice.ai/api/v1/messages")))
          "a URL that is not a chat-completions endpoint must be rejected")
      (is (not (openrouter/valid-provider-entry? (dissoc venice :api-url)))
          "an OpenAI-compat entry without :api-url must be rejected")))

  (testing "a dispatch-routed entry is exempt — it has no chat-completions endpoint"
    (let [anthropic (get openrouter/provider-registry :anthropic)]
      (is (= :anthropic-oauth (:dispatch anthropic))
          ":anthropic routes through the native Messages API, not OpenAI-compat")
      (is (openrouter/valid-provider-entry? anthropic))
      (is (not (contains? anthropic :api-url)))
      (is (not (openrouter/valid-provider-entry? (assoc anthropic :dispatch nil)))
          "without the dispatch marker the entry must fail the compat branch"))))

(deftest dispatch-routed-provider-refuses-openai-compat-test
  (testing "openai-compat-backend refuses a dispatch-routed provider"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not an OpenAI-compat provider"
                          (openrouter/openai-compat-backend
                           {:provider :anthropic :api-key "sk-test"}))))

  (testing "an explicit :api-url relay cannot carry Claude on an API key"
    (cfg-test/with-config {:llm-providers {:anthropic {:default-model "claude-sonnet-4-6"}}}
      (let [e (try (openrouter/openai-compat-backend
                    {:provider :anthropic
                     :api-url  "https://relay.test/v1/chat/completions"
                     :api-key  "sk-test"})
                   nil
                   (catch clojure.lang.ExceptionInfo ex ex))]
        (is (= :model-denied-for-provider (:error (ex-data e)))
            "the dispatch-routed entry's Claude default is refused on the relay"))))

  (testing "the :api-url override itself still works for a model outside the refused families"
    (let [b (openrouter/openai-compat-backend
             {:provider :anthropic
              :api-url  "https://relay.test/v1/chat/completions"
              :api-key  "sk-test"
              :model    "deepseek/deepseek-v3.2"})]
      (is (satisfies? proto/LLMBackend b))
      (is (= "https://relay.test/v1/chat/completions" (:api-url b))))))

(deftest seed-registry-ships-no-model-test
  (testing "seed entries are endpoint descriptors: no :default-model, no :available-models"
    (doseq [[k entry] openrouter/provider-registry]
      (is (not (contains? entry :default-model)) (str k " ships a :default-model"))
      (is (not (contains? entry :available-models)) (str k " ships :available-models")))))

(deftest openai-compat-backend-without-model-fails-loudly-test
  (testing "no :model and no configured :default-model throws naming the config key"
    (cfg-test/with-config {}
      (let [ex (try (openrouter/openai-compat-backend {:provider :groq :api-key "sk-test"})
                    nil
                    (catch clojure.lang.ExceptionInfo e e))]
        (is (some? ex))
        (is (= :model-not-configured (:error (ex-data ex))))
        (is (= "llm-providers.groq.default-model" (:config-key (ex-data ex))))))))

(deftest provider-registry-secret-keys-test
  (let [oauth-only #{:chatgpt-oauth :gemini-oauth :subscription}]
    (testing "ollama-compat has nil secret-key (no auth needed)"
      (is (nil? (get-in openrouter/provider-registry [:ollama-compat :secret-key]))))
    (testing "an OAuth-only subscription entry names no API key, and cannot be given one"
      (doseq [[k entry] openrouter/provider-registry
              :when (oauth-only (:dispatch entry))]
        (is (nil? (:secret-key entry)) (str k))
        (is (not (openrouter/valid-provider-entry? (assoc entry :secret-key :some-api-key)))
            (str k " must refuse an API key"))))
    (testing "All other providers have non-nil secret-key"
      (doseq [[k entry] (dissoc openrouter/provider-registry :ollama-compat)
              :when (not (oauth-only (:dispatch entry)))]
        (is (keyword? (:secret-key entry))
            (str k " should have a keyword :secret-key"))))))

;; =============================================================================
;; Provider Discovery
;; =============================================================================

(deftest available-providers-returns-seq-test
  (testing "available-providers returns a seq (possibly empty)"
    (let [result (openrouter/available-providers)]
      (is (sequential? (vec result))
          "Should return something seqable"))))

(deftest available-providers-includes-ollama-compat-test
  (testing "ollama-compat is always available (no key needed)"
    (with-redefs [hive-mcp.config.core/get-secret (fn [_] nil)]
      (let [result (set (openrouter/available-providers))]
        (is (contains? result :ollama-compat)
            "ollama-compat needs no API key, should always be available")))))

(deftest available-providers-includes-keyed-providers-test
  (testing "Providers with keys set are included"
    (with-redefs [hive-mcp.config.core/get-secret
                  (fn [k] (case k
                            :venice-api-key "sk-test-venice"
                            :groq-api-key "sk-test-groq"
                            nil))]
      (let [result (set (openrouter/available-providers))]
        (is (contains? result :venice))
        (is (contains? result :groq))
        (is (not (contains? result :openrouter)))
        (is (contains? result :ollama-compat))))))

(deftest best-available-provider-respects-priority-test
  (testing "Returns highest-priority provider with a key"
    (with-redefs [hive-mcp.config.core/get-secret
                  (fn [k] (case k
                            :venice-api-key "sk-venice"
                            :groq-api-key "sk-groq"
                            nil))]
      (is (= :venice (openrouter/best-available-provider))
          "Venice is higher priority than Groq")))

  (testing "Returns :openrouter when it has a key"
    (with-redefs [hive-mcp.config.core/get-secret
                  (fn [k] (case k
                            :openrouter-api-key "sk-or"
                            :venice-api-key "sk-venice"
                            nil))]
      (is (= :openrouter (openrouter/best-available-provider))
          "OpenRouter is highest priority"))))

;; =============================================================================
;; Factory Functions
;; =============================================================================

(deftest openai-compat-backend-creates-record-test
  (testing "Creates OpenAICompatBackend with explicit values"
    (let [b (openrouter/openai-compat-backend
             {:provider :venice
              :api-key "sk-test"
              :model "test-model"})]
      (is (satisfies? proto/LLMBackend b))
      (is (= "test-model" (proto/model-name b)))
      (is (= "venice" (:provider-name b)))
      (is (= "https://api.venice.ai/api/v1/chat/completions" (:api-url b)))))

  (testing "Creates with custom URL"
    (let [b (openrouter/openai-compat-backend
             {:api-url "http://my-server:8080/v1/chat/completions"
              :api-key "sk-custom"
              :model "my-model"})]
      (is (= "http://my-server:8080/v1/chat/completions" (:api-url b)))
      (is (= "custom" (:provider-name b))))))

(deftest openai-compat-backend-uses-defaults-test
  (testing "Falls back to the provider's configured default model"
    (cfg-test/with-config {:llm-providers {:groq {:default-model "test-groq-model"}}}
      (let [b (openrouter/openai-compat-backend
               {:provider :groq :api-key "sk-test"})]
        (is (= "test-groq-model" (proto/model-name b)))))))

(deftest openai-compat-backend-reads-the-effective-registry-test
  (testing "a config override of a static entry's :default-model is honoured"
    (with-redefs [config/get-config-value
                  (fn [k] (when (= k "llm-providers")
                            {:venice {:default-model "e2ee-deepseek-v4-flash"}}))]
      (is (= "e2ee-deepseek-v4-flash"
             (proto/model-name (openrouter/openai-compat-backend
                                {:provider :venice :api-key "sk-test"}))))))
  (testing "a provider that exists only in config is constructible"
    (with-redefs [config/get-config-value
                  (fn [k] (when (= k "llm-providers")
                            {:acme {:api-url "https://acme.test/v1/chat/completions"
                                    :secret-key :acme-api-key
                                    :default-model "acme-1"}}))]
      (let [b (openrouter/openai-compat-backend {:provider :acme :api-key "sk-test"})]
        (is (= "https://acme.test/v1/chat/completions" (:api-url b)))
        (is (= "acme-1" (proto/model-name b)))
        (is (= "acme" (:provider-name b))))
      (is (nil? (openrouter/validate-provider :acme)))
      (is (= {:provider :acme :model "acme-2"}
             (openrouter/resolve-provider-model {:model "acme:acme-2" :agent-type :ling}))
          "the <provider>:<model> prefix resolves for a config-only provider too")))
  (testing "nothing in the static registry names a provider that only config should"
    (is (not (contains? openrouter/provider-registry :axon)))))

(deftest openai-compat-backend-ollama-no-key-test
  (testing "ollama-compat works without API key"
    (let [b (openrouter/openai-compat-backend
             {:provider :ollama-compat :model "devstral"})]
      (is (satisfies? proto/LLMBackend b))
      (is (= "" (:api-key b))))))

(deftest openai-compat-backend-throws-without-key-test
  (testing "Throws when provider requires key but none available"
    (with-redefs [hive-mcp.config.core/get-secret (fn [_] nil)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"API key required"
            (openrouter/openai-compat-backend {:provider :venice}))))))

(deftest openai-compat-backend-throws-without-url-test
  (testing "Throws when no URL and no provider"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"API URL required"
          (openrouter/openai-compat-backend {:api-key "sk-test" :model "m"})))))

;; =============================================================================
;; auto-backend
;; =============================================================================

(deftest auto-backend-selects-provider-test
  (testing "auto-backend picks first available provider"
    (with-redefs [hive-mcp.config.core/get-secret
                  (fn [k] (when (= k :venice-api-key) "sk-venice"))]
      (let [b (openrouter/auto-backend {:model "my-model"})]
        (is (= "venice" (:provider-name b)))
        (is (= "my-model" (proto/model-name b)))))))

(deftest auto-backend-throws-when-no-providers-test
  (testing "auto-backend throws when no provider has keys (except ollama-compat)"
    ;; ollama-compat is always available, so this should NOT throw
    (with-redefs [hive-mcp.config.core/get-secret (fn [_] nil)]
      (let [b (openrouter/auto-backend {:model "devstral"})]
        (is (= "ollama-compat" (:provider-name b)))))))

;; =============================================================================
;; Backward Compatibility
;; =============================================================================

(deftest openrouter-backend-backward-compat-test
  (testing "openrouter-backend still works as before"
    (let [b (openrouter/openrouter-backend {:api-key "sk-test" :model "deepseek/deepseek-v3.2"})]
      (is (satisfies? proto/LLMBackend b))
      (is (= "deepseek/deepseek-v3.2" (proto/model-name b)))
      (is (= "openrouter" (:provider-name b)))
      (is (= "https://openrouter.ai/api/v1/chat/completions" (:api-url b))))))

(deftest keyed-backend-refuses-subscription-only-models-test
  (testing "a keyed provider cannot be built for a Claude, GPT or Kimi model"
    (doseq [[provider model] [[:openrouter "anthropic/claude-sonnet-4.6"]
                              [:openrouter "moonshotai/kimi-k2.6"]
                              [:openrouter "openai/gpt-5.5"]
                              [:venice "claude-opus-4-8"]
                              [:venice "kimi-k3"]]]
      (let [e (try (openrouter/openai-compat-backend {:provider provider :api-key "sk-test"
                                                      :model model})
                   nil
                   (catch clojure.lang.ExceptionInfo ex ex))]
        (is (= :model-denied-for-provider (:error (ex-data e))) (str provider " " model)))))

  (testing "the keyless local provider refuses nothing"
    (is (satisfies? proto/LLMBackend
                    (openrouter/openai-compat-backend {:provider :ollama-compat
                                                       :model "claude-local-finetune"})))))

(deftest hand-built-endpoint-refuses-subscription-only-models-test
  (let [refusal (fn [opts]
                  (try (openrouter/openai-compat-backend opts) nil
                       (catch clojure.lang.ExceptionInfo ex (:error (ex-data ex)))))]
    (testing "a raw :api-url with a key is a keyed endpoint like any other"
      (is (= :model-denied-for-provider
             (refusal {:api-url "https://gateway.test/v1/chat/completions" :api-key "sk-test"
                       :model "claude-opus-4-8"}))))

    (testing "an :api-url override cannot launder a dispatch-routed or registered provider"
      (is (= :model-denied-for-provider
             (refusal {:provider :anthropic :api-url "https://gateway.test/v1/chat/completions"
                       :api-key "sk-test" :model "claude-opus-4-8"})))
      (is (= :model-denied-for-provider
             (refusal {:provider :openrouter :api-url "https://gateway.test/v1/chat/completions"
                       :api-key "sk-test" :model "moonshotai/kimi-k2.6"}))))

    (testing "a hand-built endpoint still carries the cheap models"
      (is (satisfies? proto/LLMBackend
                      (openrouter/openai-compat-backend
                       {:api-url "https://gateway.test/v1/chat/completions" :api-key "sk-test"
                        :model "deepseek/deepseek-v3.2"}))))))

(comment
  (require '[clojure.test :refer [run-tests]])
  (run-tests 'hive-mcp.agent.openai-compat-test))
