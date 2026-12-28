(ns hive-mcp.swarm.datascript.coordination.wrap-queue-test
  "Facets for the wrap-queue compat shim (hive-mcp.swarm.datascript.coordination.wrap-queue): every public fn
   delegates to the same-named var of hive-datascript.swarm.coordination.wrap-queue. Offline (no swarm
   library, this tree) a call raises addon-missing naming the var it reached
   for, and a delegated load-time value is nil; the golden, the property and
   the mutants pin that. The behaviour itself runs in test-swarm/."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [hive-mcp.swarm.datascript.coordination.wrap-queue]
            [hive-mcp.test.shim-facets :as sf]
            [hive-test.golden :as golden]
            [hive-test.mutation :as hmut]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private shim 'hive-mcp.swarm.datascript.coordination.wrap-queue)
(def ^:private target "hive-datascript.swarm.coordination.wrap-queue")
(def ^:private overrides {})
(def ^:private golden-path "test/golden/hive-mcp/swarm/datascript/coordination/wrap-queue-delegation.edn")

(golden/deftest-golden wrap-queue-delegation-golden
  golden-path
  (sf/offline-golden 'hive-mcp.swarm.datascript.coordination.wrap-queue-test golden-path
                     #(sf/delegation-table shim (sf/contracted shim))))

(defspec every-wrap-queue-call-reaches-its-namesake 100
  (prop/for-all [[sym args] (sf/call-gen shim (sf/contracted shim))]
    (sf/reaches-expected? shim target overrides sym args)))

;; Offline only: with the library present the call does real work.
(when (sf/offline?)
  (hmut/deftest-mutations add-wrap-notification-delegation-mutations
    hive-mcp.swarm.datascript.coordination.wrap-queue/add-wrap-notification!
    (sf/delegation-mutants shim 'add-wrap-notification! 'mark-wrap-processed!)
    (sf/delegation-check shim 'add-wrap-notification! (sf/expected target overrides 'add-wrap-notification!))))
