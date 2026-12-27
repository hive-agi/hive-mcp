(ns hive-mcp.tools.memory.seed
  "`memory seed` verb: import the shipped seed pack (hive's operating
   knowledge as skill files) into the active memory store + KG.

   Params:
     :dry_run  true (or \"true\") plans and reports, writes nothing.

   Answers the report of `hive-mcp.memory.seed/seed!`: created, updated,
   unchanged and diverged ids (an entry the operator edited is kept and
   listed under diverged), the KG edges made, and the operator entries the
   pack maps to that this store does not hold. Safe to run on every start:
   a second run on the same pack writes nothing."
  (:require [hive-mcp.dns.result :refer [rescue-log]]
            [hive-mcp.memory.seed :as seed]
            [hive-mcp.memory.seed.pack :as pack]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.tools.core :as tcore :refer [mcp-json mcp-error]]
            [hive-mcp.tools.memory.schema :as ms]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- flag? [v] (or (true? v) (= "true" v)))

(defn store-failure-text
  "Pure: the error text for a seed run the memory store broke (E carries
   :seed/store-failure data): names the store, the operation, the store's own
   message, and the fix."
  [e]
  (let [{:keys [op id cause]} (ex-data e)]
    (str "memory seed: the memory store failed (" (some-> op name) " on " id "): " cause
         ". Nothing past that entry was written. Bring the store back "
         "(`config doctor` names the backend), then rerun `memory seed`; it resumes idempotently. "
         "The shipped guidance is still readable as skill files under resources/hive-mcp/skills/.")))

(m/=> store-failure-text [:=> [:cat :any] :string])

(defn handle-seed
  "Seed the active memory store from the shipped pack. dry_run (or the
   schema's dry-run) plans without writing. With no store configured it
   answers an error naming the fix instead of throwing."
  [{:keys [dry_run] :as params}]
  (rescue-log "[memory] seed" (mcp-error "memory seed failed")
    (if-not (mem-proto/store-set?)
      (mcp-error (str "memory seed: no memory store is configured, so there is nothing to seed into. "
                      "The shipped guidance is still readable as skill files under resources/hive-mcp/skills/."))
      (try
        (mcp-json (seed/seed! (mem-proto/get-store) (pack/load-pack) (seed/default-kg)
                              {:dry-run? (or (flag? dry_run) (flag? (get params :dry-run)))}))
        (catch clojure.lang.ExceptionInfo e
          (if (:seed/store-failure (ex-data e))
            (mcp-error (store-failure-text e))
            (throw e)))))))

(m/=> handle-seed [:=> [:cat ms/McpParams] tcore/McpResponse])
