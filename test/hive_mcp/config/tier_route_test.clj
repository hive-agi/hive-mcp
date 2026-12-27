(ns hive-mcp.config.tier-route-test
  "Tier routing: the chain is a value, the choice is pure over preflight
   answers, and the preflight is an injected port (no with-redefs)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.config.tier-route :as tr]
            [hive-mcp.tools.agent.spawn :as spawn]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def deepseek-chain
  ["venice:deepseek-v4-flash" "openrouter:deepseek/deepseek-v4-flash" "haiku"])

(defn world-port
  "A preflight port over a mutable world: provider -> reason map or nil."
  [world]
  (fn [route] (get @world (tr/route-provider route))))

(def venice-402 {:error :provider-credit-exhausted :fix "venice answered 402"})
(def openrouter-0 {:error :provider-quota-exhausted :fix "limit_remaining 0"})

(deftest shipped-chains-follow-the-card
  (is (= ["opus"] (:cheap tr/shipped-chains)))
  (is (= ["claude-fable-5-2"] (:frontier tr/shipped-chains))))

(deftest route-provider-reads-the-prefix
  (is (= :venice (tr/route-provider "venice:deepseek-v4-flash")))
  (is (= :openrouter (tr/route-provider "openrouter:deepseek/deepseek-v4-flash")))
  (is (nil? (tr/route-provider "opus")))
  (is (nil? (tr/route-provider "claude-fable-5-2"))))

(deftest choose-route-is-pure-over-answers
  (is (= {:route "a" :skipped [] :fell-through? false}
         (tr/choose-route ["a" "b"] {"a" nil "b" nil})))
  (let [c (tr/choose-route ["venice:x" "opus"] {"venice:x" venice-402 "opus" nil})]
    (is (= "opus" (:route c)))
    (is (:fell-through? c))
    (is (= [{:route "venice:x" :provider :venice :reason :provider-credit-exhausted
             :fix "venice answered 402"}]
           (:skipped c))))
  (is (nil? (:route (tr/choose-route ["venice:x"] {"venice:x" venice-402})))))

(deftest unfunded-deepseek-falls-to-the-last-route-then-recovers
  (let [world  (atom {:venice venice-402 :openrouter openrouter-0})
        shouts (atom [])
        state  (atom {})
        ports  {:chain deepseek-chain :preflight (world-port world)
                :notify #(swap! shouts conj %) :state state :now-ms (constantly 0)}]
    (testing "Venice at 402 and OpenRouter at 0: haiku, both skips reported"
      (let [c (tr/choose! :cheap ports)]
        (is (= "haiku" (:route c)))
        (is (= [[:venice :provider-credit-exhausted] [:openrouter :provider-quota-exhausted]]
               (mapv (juxt :provider :reason) (:skipped c))))))
    (testing "the fall-through is shouted once per transition, not per spawn"
      (tr/choose! :cheap ports)
      (tr/choose! :cheap ports)
      (is (= [:fell-through] (mapv :event @shouts))))
    (testing "Venice funded: the next spawn takes deepseek, no config change"
      (swap! world dissoc :venice)
      (let [c (tr/choose! :cheap ports)]
        (is (= "venice:deepseek-v4-flash" (:route c)))
        (is (empty? (:skipped c))))
      (is (= [:fell-through :recovered] (mapv :event @shouts))))
    (testing "route state is data"
      (is (= "venice:deepseek-v4-flash" (get-in @state [:cheap :route]))))))

(deftest a-recorded-402-skips-its-provider-for-the-ttl
  (let [markers {:venice 1000}]
    (is (= :provider-credit-exhausted (:error (tr/marker-refusal markers :venice 500))))
    (is (nil? (tr/marker-refusal markers :venice 1000)))
    (is (nil? (tr/marker-refusal markers :openrouter 500)))))

(deftest config-chain-coerces
  (is (= ["opus"] (tr/->chain "opus")))
  (is (= ["a" "b"] (tr/->chain ["a" "" nil "b"])))
  (is (nil? (tr/->chain [])))
  (is (nil? (tr/->chain 42))))

(deftest spawn-tier-model-takes-the-chain
  (let [choose (fn [tier] (tr/choose-route (get tr/shipped-chains tier) {}))]
    (is (= "opus" (:model (spawn/tier-model :cheap "premium-model" choose)))
        "cheap ignores a requested model and takes its chain")
    (is (= "claude-fable-5-2" (:model (spawn/tier-model :frontier nil choose)))
        "frontier with no model takes its chain")
    (is (= "claude-x" (:model (spawn/tier-model :frontier "claude-x" choose)))
        "frontier keeps an explicit model")
    (is (= {:model "m" :tier-route nil} (spawn/tier-model nil "m" choose))
        "no tier keeps the request")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no usable route"
                          (spawn/tier-model :cheap nil
                                            (fn [_] (tr/choose-route ["venice:x"]
                                                                     {"venice:x" venice-402})))))))
