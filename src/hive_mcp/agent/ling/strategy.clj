(ns hive-mcp.agent.ling.strategy
  "ILingStrategy protocol for mode-specific spawn/dispatch/status/kill operations.

   Re-export: the protocol lives in hive-spi.swarm.ling-strategy, shared with
   hive-agent. The aliases below are the same protocol and method objects."
  (:require [hive-spi.swarm.ling-strategy :as spi]))

(def ILingStrategy spi/ILingStrategy)
(def strategy-spawn! spi/strategy-spawn!)
(def strategy-dispatch! spi/strategy-dispatch!)
(def strategy-status spi/strategy-status)
(def strategy-kill! spi/strategy-kill!)
(def strategy-interrupt! spi/strategy-interrupt!)

(def LingStrategy
  "Malli schema for a value that satisfies `ILingStrategy`. Generates a bare
   reify, which satisfies the protocol and implements none of its methods."
  [:fn {:gen/schema :nil :gen/fmap (fn [_] (reify spi/ILingStrategy))}
   (fn [x] (satisfies? spi/ILingStrategy x))])
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

