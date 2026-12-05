(ns hive-mcp.agent.provider.gemini-trifecta-test
  "Trifectas for the two pure sides of the Gemini wiring: the credential-source
   derivation in `hive-mcp.agent.provider.preflight` (conformance, relation,
   mutation) and the Gemini route the promote stratum adds to
   `subscription-routes`.

   Nothing here reads a real home directory or environment: the flag pair is
   generated, so both branches and the absent case are reached every run."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.agent.provider.model :as model]
            [hive-mcp.agent.provider.policy :as policy]
            [hive-mcp.agent.provider.preflight :as preflight]
            [hive-schemas.test :as hst]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private Source
  [:maybe [:enum :login-file :api-key]])

(hst/deftrifecta-from-schema gemini-credential-source-of-contract
  hive-mcp.agent.provider.preflight/gemini-credential-source-of
  {:in        [:cat :boolean :boolean]
   :out       Source
   ;; the login file wins whenever it is there; otherwise the key; a pair of
   ;; falses is the only nil
   :rel       (fn [[login? api-key?] out]
                (= out (cond login?   :login-file
                             api-key? :api-key)))
   :num-tests 100
   :n-cases   8})

(deftest a-login-file-outranks-an-api-key-test
  (is (= :login-file (preflight/gemini-credential-source-of true true)))
  (is (= :api-key (preflight/gemini-credential-source-of false true)))
  (is (nil? (preflight/gemini-credential-source-of false false))))

;; =============================================================================
;; The route the promote stratum adds
;; =============================================================================

(def ^:private registry
  "The seeded subscription entries this subject reads, with the config one would
   normally add: a default model."
  (-> (select-keys model/seed-registry [:gemini :google :anthropic :kimi])
      (assoc-in [:gemini :default-model] "gemini-2.5-pro")
      (assoc-in [:google :default-model] "gemini-2.5-pro")))

(def ^:private GeminiSpelling
  [:enum "gemini-2.5-pro" "gemini-2.5-flash" "google/gemini-2.5-pro"
   "gemini/gemini-2.5-flash" "gemini" "google" "GEMINI-2.5-PRO"
   "claude-sonnet-4-6" "kimi-k2" "mistral-large" nil])

(hst/deftrifecta-from-schema subscription-route-emits-only-its-own-provider
  hive-mcp.agent.provider.policy/subscription-route
  {:in        [:cat [:= {} registry] [:or GeminiSpelling :nil]]
   :out       [:maybe [:map [:provider [:enum :gemini :anthropic :kimi]]
                       [:model [:maybe :string]]]]
   ;; a route never invents a provider and never leaves the model untouched
   ;; once it has claimed it: the vendor prefix is stripped
   :rel       (fn [[_ mdl] out]
                (or (nil? out)
                    (and (string? mdl)
                         (contains? #{:gemini :anthropic :kimi} (:provider out))
                         (or (not= :gemini (:provider out))
                             (not (re-find #"^(google|gemini)/" (str (:model out))))))))
   :num-tests 150
   :n-cases   10})

(deftest every-gemini-spelling-routes-to-gemini-test
  (doseq [[mdl expected] [["gemini-2.5-pro"           {:provider :gemini :model "gemini-2.5-pro"}]
                          ["google/gemini-2.5-pro"    {:provider :gemini :model "gemini-2.5-pro"}]
                          ["gemini/gemini-2.5-flash"  {:provider :gemini :model "gemini-2.5-flash"}]
                          ["gemini"                   {:provider :gemini :model "gemini-2.5-pro"}]
                          ["google"                   {:provider :gemini :model "gemini-2.5-pro"}]]]
    (is (= expected (policy/subscription-route registry mdl)) mdl)))

(deftest a-bare-google-alias-takes-the-default-model-test
  (testing "an alias resolves to the entry's :default-model, never to itself"
    (is (= "gemini-2.5-pro" (:model (policy/subscription-route registry "google"))))
    (is (= "gemini-2.5-pro" (:model (policy/subscription-route registry "gemini"))))
    (is (nil? (:model (policy/subscription-route (update registry :gemini dissoc :default-model)
                                                 "gemini")))
        "with no default-model configured the model is nil, not the alias")))

(deftest the-gemini-route-out-validates-test
  (doseq [mdl ["gemini-2.5-pro" "google/gemini-2.5-pro" "gemini"]]
    (is (m/validate Source nil) (str mdl))
    (is (some? (policy/subscription-route registry mdl)) mdl)))

(deftest the-gemini-route-stays-last-test
  (testing "a Gemini spelling never steals a Claude or Kimi id"
    (is (= :anthropic (:provider (policy/subscription-route registry "claude-sonnet-4-6"))))
    (is (= :kimi (:provider (policy/subscription-route registry "kimi-k2"))))
    (is (nil? (policy/subscription-route registry "mistral-large")))))
