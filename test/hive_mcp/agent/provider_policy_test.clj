(ns hive-mcp.agent.provider-policy-test
  "The promote stratum, tested as what it is: pure functions over data.

   Not one `with-redefs` appears in this namespace. Every decision the provider
   subsystem makes is reachable by passing a registry and a config value as
   arguments, which is the whole point of splitting policy from collect."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.agent.provider.model :as model]
            [hive-mcp.agent.provider.policy :as policy]))

(def ^:private seed
  {:alpha {:api-url "https://alpha.test/v1/chat/completions"
           :secret-key :alpha-api-key
           :default-model "alpha-1"}
   :beta  {:api-url "https://beta.test/v1/chat/completions"
           :secret-key :beta-api-key
           :default-model "beta-1"}
   :local {:api-url "http://localhost:11434/v1/chat/completions"
           :secret-key nil
           :default-model "local-1"}
   :native {:dispatch :anthropic-oauth
            :secret-key :native-api-key
            :default-model "claude-sonnet-4-6"}})

(def ^:private seed-order [:alpha :beta :local])

;; =============================================================================
;; overlay
;; =============================================================================

(deftest overlay-test
  (testing "a map merges field by field, config winning"
    (is (= "alpha-2" (get-in (policy/overlay seed {:alpha {:default-model "alpha-2"}})
                             [:alpha :default-model])))
    (is (= "https://alpha.test/v1/chat/completions"
           (get-in (policy/overlay seed {:alpha {:default-model "alpha-2"}})
                   [:alpha :api-url]))
        "untouched fields survive"))

  (testing "an unknown key adds a provider"
    (is (contains? (policy/overlay seed {:gamma {:api-url "https://gamma.test/v1/chat/completions"
                                                 :secret-key :gamma-api-key
                                                 :default-model "gamma-1"}})
                   :gamma)))

  (testing "false and nil remove"
    (is (not (contains? (policy/overlay seed {:alpha false}) :alpha)))
    (is (not (contains? (policy/overlay seed {:alpha nil}) :alpha))))

  (testing "anything else is ignored, and a missing config leaves the seed alone"
    (is (= seed (policy/overlay seed {:alpha "nonsense"})))
    (is (= seed (policy/overlay seed nil)))
    (is (= seed (policy/overlay seed {"alpha" {:default-model "x"}}))
        "a string key is not a provider keyword")))

;; =============================================================================
;; discovery-order
;; =============================================================================

(deftest discovery-order-test
  (testing "seed order first, then config-only providers sorted by name"
    (let [reg (policy/overlay seed {:zeta (:alpha seed) :gamma (:alpha seed)})]
      (is (= [:alpha :beta :local :gamma :zeta]
             (policy/discovery-order reg seed-order nil)))))

  (testing "a removed provider leaves the order"
    (is (= [:beta :local]
           (policy/discovery-order (policy/overlay seed {:alpha false}) seed-order nil))))

  (testing "dispatch-routed entries are never offered"
    (is (not (contains? (set (policy/discovery-order seed (conj seed-order :native) nil))
                        :native))))

  (testing "an explicit order replaces the seed outright"
    (is (= [:beta :alpha] (policy/discovery-order seed seed-order ["beta" "alpha"])))
    (is (= [:alpha] (policy/discovery-order seed seed-order [:alpha :native :nope]))
        "unknown and dispatch-routed keys drop out")
    (is (= [:beta] (policy/discovery-order seed seed-order [:beta]))
        "nothing is appended to an explicit list")))

;; =============================================================================
;; available / secret-keys-of
;; =============================================================================

(deftest availability-test
  (testing "a nil secret-key needs no secret; others need theirs present"
    (is (= [:beta :local] (policy/available seed seed-order #{:beta-api-key})))
    (is (= [:local] (policy/available seed seed-order #{})))
    (is (= [:alpha :beta :local]
           (policy/available seed seed-order #{:alpha-api-key :beta-api-key}))))

  (testing "secret-keys-of names exactly what a collector must resolve"
    (is (= [:alpha-api-key :beta-api-key] (policy/secret-keys-of seed seed-order))
        "the keyless provider contributes no lookup")))

;; =============================================================================
;; validation
;; =============================================================================

(deftest validation-test
  (testing "an unknown provider reports what IS available"
    (let [err (policy/validate-provider seed :nope)]
      (is (= :unknown-provider (:error err)))
      (is (= (set (keys seed)) (set (:available err))))))

  (testing "a known provider validates"
    (is (nil? (policy/validate-provider seed :alpha))))

  (testing "a model is only constrained when the entry declares :available-models"
    (is (nil? (policy/validate-model seed :alpha "anything")))
    (let [reg (policy/overlay seed {:alpha {:available-models ["alpha-1"]}})]
      (is (nil? (policy/validate-model reg :alpha "alpha-1")))
      (is (= :unknown-model-for-provider (:error (policy/validate-model reg :alpha "alpha-9")))))))

(deftest subscription-only-models-test
  (let [reg       model/seed-registry
        expensive ["claude-sonnet-5" "claude-opus-4-8" "Claude-Opus-5-5" "anthropic/claude-opus-4-7"
                   "openai-gpt-6-sol" "openai-gpt-55-pro" "gpt-6-luna" "openai/gpt-5.5" "o3"
                   "openai-o4-mini" "openai/o3-mini" "kimi-k3" "kimi-k2-7-code"
                   "moonshotai/kimi-k2.6" "moonshot-v1-8k"
                   "gemini-4-hydrogen" "gemini-3-8-flash" "google/gemini-4-hydrogen"]
        cheap     ["z-ai-glm-5-3-flash" "deepseek-v4-1-flash" "openai-gpt-oss-120b" "openai/gpt-oss-120b"
                   "qwen3-coder-480b-a35b-instruct-turbo" "mistral-small-3-2-24b-instruct"
                   "deepseek/deepseek-v3.2" "z-ai/glm-5.1" "minimax/minimax-m2.7"]
        keyed     (for [[k e] reg :when (and (model/openai-compat? e) (:secret-key e))] k)]

    (testing "every keyed OpenAI-compat entry refuses the Claude, GPT and Kimi families"
      (is (seq keyed))
      (doseq [k keyed m expensive]
        (is (= :model-denied-for-provider (:error (policy/model-refusal reg k m)))
            (str m " must not be billable to " k "'s API key"))))

    (testing "and admits the cheap models"
      (doseq [k [:venice :openrouter] m cheap]
        (is (nil? (policy/model-refusal reg k m)) (str k " " m))))

    (testing "a ling whose agent-type default is Venice sends the families to OAuth, never to Venice"
      (doseq [[m oauth] [["gpt-6-sol" :chatgpt] ["kimi-k3" :kimi] ["claude-opus-4-8" :anthropic]
                         ["gemini-4-hydrogen" :gemini]]]
        (let [{:keys [provider model]} (policy/resolve-routing
                                        reg {:model m :type-defaults {:provider :venice
                                                                      :model "z-ai-glm-5-3-flash"}})]
          (is (= oauth provider) m)
          (is (nil? (policy/model-refusal reg provider model)) m)))
      (doseq [m ["openai-gpt-54" "venice:claude-opus-4-8" "venice:kimi-k3" "venice:gemini-4-hydrogen"]]
        (let [{:keys [provider model]} (policy/resolve-routing
                                        reg {:model m :type-defaults {:provider :venice
                                                                      :model "z-ai-glm-5-3-flash"}})]
          (is (= :venice provider) m)
          (is (some? (policy/model-refusal reg provider model)) m))))

    (testing "an explicit OpenRouter spawn cannot reach Claude or Kimi either"
      (doseq [m ["openrouter:anthropic/claude-sonnet-4.6" "openrouter:moonshotai/kimi-k2.6"]]
        (let [{:keys [provider model]} (policy/resolve-routing reg {:model m})]
          (is (= :openrouter provider) m)
          (is (some? (policy/model-refusal reg provider model)) m)))
      (let [hosted (policy/overlay reg {:openrouter {:default-model "anthropic/claude-sonnet-4.6"}})
            {:keys [provider model]} (policy/resolve-routing hosted {:provider :openrouter})]
        (is (some? (policy/model-refusal hosted provider model))
            "a host default-model from the refused families is refused too")))

    (testing "a bare Claude model still reaches :anthropic OAuth, which refuses nothing"
      (let [{:keys [provider model]} (policy/resolve-routing
                                      reg {:model "claude-opus-4-8"
                                           :type-defaults {:provider :venice}})]
        (is (= :anthropic provider))
        (is (nil? (policy/model-refusal reg provider model)))))

    (testing "config keeps the guard unless it names the field"
      (is (some? (policy/model-refusal (policy/overlay reg {:venice {:default-model "x"}})
                                       :venice "claude-sonnet-5")))
      (is (nil? (policy/model-refusal (policy/overlay reg {:venice {:deny-models []}})
                                      :venice "claude-sonnet-5"))))

    (testing "keyless and dispatch-routed entries refuse nothing"
      (is (nil? (policy/model-refusal seed :local "claude-opus-4-8")))
      (is (nil? (policy/model-refusal seed :native "claude-opus-4-8")))
      (is (nil? (policy/model-refusal reg :venice nil))))))

;; =============================================================================
;; routing
;; =============================================================================

(deftest resolve-routing-test
  (testing "explicit provider wins, and supplies its default model"
    (is (= {:provider :beta :model "beta-1"}
           (policy/resolve-routing seed {:provider :beta}))))

  (testing "a '<provider>:<model>' prefix routes and strips"
    (is (= {:provider :alpha :model "some-model"}
           (policy/resolve-routing seed {:model "alpha:some-model"})))
    (is (= {:provider nil :model "unknown:some-model"}
           (policy/resolve-routing seed {:model "unknown:some-model"}))
        "a prefix naming no provider is part of the model name"))

  (testing "a Claude model name routes to :anthropic and loses the vendor prefix"
    (is (= {:provider :anthropic :model "claude-sonnet-4-6"}
           (policy/resolve-routing seed {:model "anthropic/claude-sonnet-4-6"}))))

  (testing "a bare Claude alias routes to :anthropic at that entry's default model"
    (let [reg (assoc seed :anthropic {:dispatch :anthropic-oauth
                                      :default-model "claude-sonnet-4-6"})]
      (is (= {:provider :anthropic :model "claude-sonnet-4-6"}
             (policy/resolve-routing reg {:model "claude"
                                          :type-defaults {:provider :alpha :model "alpha-9"}}))
          "the alias beats the agent-type default provider")
      (is (= {:provider :anthropic :model "claude-sonnet-4-6"}
             (policy/resolve-routing reg {:model " Claude "})))
      (is (= {:provider :anthropic :model "claude-sonnet-4-6"}
             (policy/resolve-routing reg {:type-defaults {:provider :alpha :model "claude"}})))
      (is (= {:provider :anthropic :model "claude-sonnet-4-6"}
             (policy/resolve-routing reg {:provider :anthropic :model "anthropic"})))
      (is (= {:provider :alpha :model "claude"}
             (policy/resolve-routing reg {:model "alpha:claude"}))
          "explicit routing keeps the alias verbatim")
      (is (some? (policy/model-refusal reg :alpha "claude"))
          "and a keyed provider refuses it")))

  (testing "explicit routing beats Claude auto-detection; model-refusal then judges it"
    (is (= {:provider :alpha :model "claude-sonnet-4-6"}
           (policy/resolve-routing seed {:provider :alpha :model "claude-sonnet-4-6"})))
    (is (= {:provider :alpha :model "claude-sonnet-4-6"}
           (policy/resolve-routing seed {:model "alpha:claude-sonnet-4-6"}))))

  (testing "then the agent-type default, then the collected fallback"
    (is (= {:provider :beta :model "beta-9"}
           (policy/resolve-routing seed {:type-defaults {:provider :beta :model "beta-9"}})))
    (is (= {:provider :local :model "local-1"}
           (policy/resolve-routing seed {:fallback-provider :local}))))

  (testing "with nothing to go on the provider stays open for the caller to fill"
    (is (nil? (:provider (policy/resolve-routing seed {}))))))

(deftest subscription-route-test
  (let [reg   (assoc seed
                     :anthropic {:dispatch :anthropic-oauth :secret-key :k
                                 :default-model "claude-sonnet-4-6"
                                 :model-aliases {"opus" "claude-opus-5-5" "sonnet" "claude-sonnet-5"}}
                     :chatgpt   {:dispatch :chatgpt-oauth :default-model "gpt-6-sol"}
                     :kimi      {:dispatch :subscription :default-model "kimi-code/k3"}
                     :gemini    {:dispatch :subscription :default-model "gemini-4-hydrogen"})
        route #(policy/resolve-routing reg {:model %
                                            :type-defaults {:provider :alpha :model "alpha-9"}})]
    (testing "every subscription-only family lands on its OAuth entry, over the type default"
      (doseq [[model expected]
              [["claude"               {:provider :anthropic :model "claude-sonnet-4-6"}]
               ["claude-opus-4-8"      {:provider :anthropic :model "claude-opus-4-8"}]
               ["anthropic/claude-x-1" {:provider :anthropic :model "claude-x-1"}]
               ["opus"                 {:provider :anthropic :model "claude-opus-5-5"}]
               ["Sonnet"               {:provider :anthropic :model "claude-sonnet-5"}]
               ["haiku"                {:provider :anthropic :model "haiku"}]
               ["chatgpt"              {:provider :chatgpt :model "gpt-6-sol"}]
               ["codex"                {:provider :chatgpt :model "gpt-6-sol"}]
               ["gpt-5.5"              {:provider :chatgpt :model "gpt-5.5"}]
               ["openai/gpt-5"         {:provider :chatgpt :model "gpt-5"}]
               ["o3"                   {:provider :chatgpt :model "o3"}]
               ["chatgpt-4o-latest"    {:provider :chatgpt :model "chatgpt-4o-latest"}]
               ["codex-mini-latest"    {:provider :chatgpt :model "codex-mini-latest"}]
               ["kimi"                 {:provider :kimi :model "kimi-code/k3"}]
               ["kimi-k2-7-code"       {:provider :kimi :model "kimi-k2-7-code"}]
               ["moonshotai/kimi-k2"   {:provider :kimi :model "moonshotai/kimi-k2"}]
               ["gemini"               {:provider :gemini :model "gemini-4-hydrogen"}]
               ["Google"               {:provider :gemini :model "gemini-4-hydrogen"}]
               ["gemini-4-hydrogen"    {:provider :gemini :model "gemini-4-hydrogen"}]
               ["google/gemini-3-pro"  {:provider :gemini :model "gemini-3-pro"}]
               ["gemini/gemini-3-pro"  {:provider :gemini :model "gemini-3-pro"}]
               ["google:gemini-3-pro"  {:provider :gemini :model "gemini-3-pro"}]
               ["agy:gemini-4-hydrogen" {:provider :gemini :model "gemini-4-hydrogen"}]]]
        (is (= expected (route model)) model)))

    (testing "open-weight and unrelated models keep the type default"
      (doseq [model ["gpt-oss-120b" "openai/gpt-oss-20b" "deepseek-v3.2"
                     "z-ai-glm-5-3-flash" "ollama3" "opus-lite"]]
        (is (= {:provider :alpha :model model} (route model)) model)))

    (testing "explicit routing to the same provider still shapes the model"
      (is (= {:provider :chatgpt :model "gpt-6-sol"}
             (policy/resolve-routing reg {:provider :chatgpt :model "codex"})))
      (is (= {:provider :anthropic :model "claude-opus-5-5"}
             (policy/resolve-routing reg {:provider :anthropic :model "opus"})))
      (is (= {:provider :kimi :model "kimi-code/k3"}
             (policy/resolve-routing reg {:model "kimi:kimi"})))
      (is (= {:provider :gemini :model "gemini-4-hydrogen"}
             (policy/resolve-routing reg {:model "gemini:gemini-4-hydrogen"})))
      (is (= {:provider :gemini :model "gemini-4-hydrogen"}
             (policy/resolve-routing reg {:provider :gemini})))
      (is (= {:provider :gemini :model "gemini-4-hydrogen"}
             (policy/resolve-routing reg {:provider "gemini" :model "google"}))))

    (testing "explicit routing elsewhere is kept, and a keyed provider refuses it"
      (doseq [m ["gpt-5.5" "chatgpt-4o-latest" "codex-mini-latest" "kimi" "opus" "claude"
                 "gemini" "gemini-4-hydrogen"]]
        (is (= {:provider :alpha :model m}
               (policy/resolve-routing reg {:provider :alpha :model m})))
        (is (some? (policy/model-refusal reg :alpha m)) m)))

    (testing "the OAuth entries themselves refuse nothing"
      (doseq [p [:anthropic :chatgpt :kimi :gemini]]
        (is (nil? (policy/model-refusal reg p "gpt-5.5")) (str p))))))

(defn- spawn-verdict
  "What `hive-mcp.agent.provider/resolve-provider-model` decides for REQUEST,
   composed from the policy verbs it calls in order: the routing, then the
   first refusal, or nil when every check passes."
  [reg request]
  (let [routed (policy/resolve-routing reg request)
        {:keys [provider model]} routed]
    {:routed  routed
     :refusal (or (when provider (policy/validate-provider reg provider))
                  (policy/unresolved-routing :ling routed)
                  (policy/routing-refusal reg provider model)
                  (policy/model-refusal reg provider model)
                  (policy/unknown-model-refusal reg request routed))}))

(deftest gemini-spawn-spellings-test
  ;; Card 20261207145759-2c37c77c: each spelling below reached Venice (or
  ;; "Unknown provider: gemini") with the ling agent-type defaulting to Venice.
  (let [reg      (policy/overlay model/seed-registry
                                 {:venice {:default-model    "deepseek-v4-1-flash"
                                           :available-models ["deepseek-v4-1-flash"]}
                                  :gemini {:default-model "gemini-4-hydrogen"}})
        defaults {:provider "venice" :model "deepseek-v4-1-flash"}]
    (testing "every spawn spelling routes to the Gemini subscription and passes every check"
      (doseq [request [{:model "gemini-4-hydrogen"}
                       {:model "gemini:gemini-4-hydrogen"}
                       {:provider "gemini" :model "gemini-4-hydrogen"}
                       {:model "gemini"}
                       {:model "google/gemini-4-hydrogen"}
                       {:model "agy:gemini-4-hydrogen"}]]
        (is (= {:routed  {:provider :gemini :model "gemini-4-hydrogen"}
                :refusal nil}
               (spawn-verdict reg (assoc request :type-defaults defaults)))
            (pr-str request))))

    (testing "provider gemini with no model takes the agent-type default model, as kimi does,
              and that Venice model is refused before the ling starts"
      (is (= {:routed  {:provider :gemini :model "deepseek-v4-1-flash"}
              :error   :model-unroutable-on-provider}
             (let [{:keys [routed refusal]} (spawn-verdict reg {:provider      "gemini"
                                                               :type-defaults defaults})]
               {:routed routed :error (:error refusal)}))))

    (testing "a keyed provider named explicitly refuses a Gemini model at spawn"
      (is (= :model-denied-for-provider
             (:error (:refusal (spawn-verdict reg {:model "venice:gemini-4-hydrogen"
                                                   :type-defaults defaults}))))))

    (testing "the bare alias needs the host's llm-providers.gemini.default-model"
      (let [{:keys [routed refusal]} (spawn-verdict model/seed-registry
                                                    {:model "gemini" :type-defaults defaults})]
        (is (= :gemini (:provider routed)))
        (is (= :model-not-configured (:error refusal)))
        (is (some #{"llm-providers.gemini.default-model"} (:config-keys refusal)))))))

(deftest unresolved-routing-test
  (testing "a resolved provider and model is not an error"
    (is (nil? (policy/unresolved-routing :ling {:provider :alpha :model "alpha-1"}))))

  (testing "no provider names the agent-defaults key only"
    (let [err (policy/unresolved-routing :ling {:provider nil :model nil})]
      (is (= :provider-not-configured (:error err)))
      (is (= ["agent-defaults.ling"] (:config-keys err)))))

  (testing "a provider without a model also names that provider's default-model key"
    (let [err (policy/unresolved-routing "compressor" {:provider :alpha :model nil})]
      (is (= :model-not-configured (:error err)))
      (is (= ["agent-defaults.compressor" "llm-providers.alpha.default-model"] (:config-keys err)))))

  (testing "routing over a registry with no default model leaves the model open"
    (is (nil? (:model (policy/resolve-routing {:bare {:api-url "https://bare.test/v1/chat/completions"
                                                      :secret-key nil}}
                                              {:provider :bare}))))))

;; =============================================================================
;; domain predicates
;; =============================================================================

(deftest model-predicates-test
  (testing "dispatch-routed and openai-compat partition the registry"
    (is (model/dispatch-routed? (:native seed)))
    (is (not (model/openai-compat? (:native seed))))
    (is (model/openai-compat? (:alpha seed)))
    (is (not (model/dispatch-routed? nil)))
    (is (not (model/openai-compat? nil))))

  (testing "the shipped seed conforms to its own schema"
    (is (every? model/valid-provider-entry? (vals model/seed-registry)))
    (is (every? #(contains? model/seed-registry %) model/seed-priority)
        "every seeded discovery key resolves to an entry")))

(comment
  (require '[clojure.test :refer [run-tests]])
  (run-tests 'hive-mcp.agent.provider-policy-test))
