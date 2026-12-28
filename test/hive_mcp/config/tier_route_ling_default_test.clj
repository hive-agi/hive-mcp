(ns hive-mcp.config.tier-route-ling-default-test
  "HIVE-FB-2 item 2 (card 20261215161141-29253899): an unconfigured cheap tier
   runs the ling default [:agent-defaults :ling], never the shipped premium
   route, and the choice says where its chain came from."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.config.tier-route :as tr]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private pin {:provider "venice" :model "deepseek-v4-1-flash-1214"})

(deftest an-unconfigured-cheap-tier-runs-the-ling-default
  (is (= {:chain ["venice:deepseek-v4-1-flash-1214"] :source :ling-default
          :path [:agent-defaults :ling]}
         (tr/chain-of :cheap nil pin))))

(deftest a-configured-chain-wins
  (is (= {:chain ["a:b" "opus"] :source :config :path [:ling :tiers :cheap]}
         (tr/chain-of :cheap ["a:b" "opus"] pin))))

(deftest frontier-and-an-absent-default-keep-the-shipped-chain
  (is (= :shipped (:source (tr/chain-of :frontier nil pin))))
  (is (= {:chain ["opus"] :source :shipped :path nil} (tr/chain-of :cheap nil nil)))
  (is (= :shipped (:source (tr/chain-of :cheap nil {:provider "venice"})))))

(deftest ling-default-route-spelling
  (is (= "deepseek-v4-1-flash-1214" (tr/ling-default-route {:model "deepseek-v4-1-flash-1214"})))
  (is (= "venice:m" (tr/ling-default-route {:provider :venice :model "m"})))
  (is (nil? (tr/ling-default-route {}))))

(deftest choose!-reports-source-and-path
  (let [c (tr/choose! :cheap {:chain ["x:y"] :preflight (constantly nil) :state (atom {})})]
    (is (= "x:y" (:route c)))
    (is (= :given (:source c))))
  (with-redefs [tr/configured-chain-source (fn [_] {:chain ["venice:m"] :source :ling-default
                                                   :path [:agent-defaults :ling]})]
    (let [c (tr/choose! :cheap {:preflight (constantly nil) :state (atom {})})]
      (is (= [:ling-default [:agent-defaults :ling]] [(:source c) (:path c)])))))
