(ns hive-mcp.tools.m29-contract-coverage-test
  "Contract coverage gate for the cov-mcp m29 batch: tools/memory/crud,
   tools/memory/migration, tools/memory_kanban, tools/migrate (with
   tools/migrate/kanban) and the top-level tools/swarm files (the jvm shims
   were deleted by HAD-1). Every public defn in them carries an m/=> contract; there
   are no exemptions."
  (:require [clojure.test :refer [deftest is]]
            [hive-schemas.coverage :as coverage]
            [malli.core :as m]
            [malli.generator :as mg]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private batch-dirs
  (mapv #(str "src/hive_mcp/tools/" %)
        ["memory/crud" "memory/migration" "memory_kanban" "migrate"]))

(def ^:private swarm-files
  (mapv #(str "src/hive_mcp/tools/swarm/" % ".clj")
        ["batch" "channel" "claim" "collect" "core" "dispatch" "lifecycle"
         "prompt" "registry" "state" "status"]))

(def ^:private batch-paths (into batch-dirs swarm-files))

(coverage/deftest-contract-coverage m29-tools-contracts
  {:paths batch-paths})

(deftest m29-gate-is-not-vacuous
  (let [report (coverage/coverage {:paths batch-paths})
        nss    (set (map (comp symbol namespace) (:universe report)))]
    ;; 36 = 35 + memory-kanban.transcript-card (RS2-I4b, transcript find card=)
    ;; 37 = 36 + memory.crud.edge-queue (durable queue of KG edge intents a
    ;;           memory add parks when its :kg-edges stage outruns its budget)
    ;; 39 = 37 + memory.crud.content-path + memory.crud.refusal (content_path
    ;;           on memory add/edit; sealed-in-enclave read explanation)
    (is (= 39 (count nss)) "every namespace of the batch with a public defn")
    (is (not-any? #(re-find #"tools\.swarm\.jvm\." (str %)) nss)
        "tools/swarm/jvm/ is m30's")
    ;; 182 = 183 - the 2 tools.swarm.jvm defns (shim deleted by HAD-1)
    ;;           + memory-kanban.query/resolve-claimed-by (RS2-K1)
    ;; 192 = 182 + the 10 public fns of memory-kanban.transcript-card
    ;;           (parse-time, coordinator-agent, coordinator?, card-selection,
    ;;           entry-card, card-entry?, card-entries, closing-move,
    ;;           entry->card-facts, default-card-port) (RS2-I4b)
    ;; 193 = 192 + the public :memory.entry/accessed seam fn of
    ;;           memory.crud.retrieve
    ;; 203 = 193 + the 6 public fns of memory.crud.edge-queue (lookup,
    ;;           merge-edges, park!, remove!, pending-ids, drain!)
    ;;           + edge-outcome/queued-status
    ;;           + write/valid-reserved-id?, write/reserved-id-note,
    ;;             write/drain-queued-edges!
    ;;           (friction fix: memory add stage-budget overrun parks its KG
    ;;           edges in a durable queue). Each carries an m/=> contract, so
    ;;           covered == universe; the check stays exactly as strict.
    ;; 204 = 203 + memory.crud.retrieve/tag-update-plan (m/=> contract; the
    ;;           plan of a memory edit's tag update), so covered == universe.
    ;; 212 = 204 + the 3 public fns of memory.crud.content-path
    ;;           (read-plain-file, resolve-params, guard) + the 5 public fns of
    ;;           memory.crud.refusal (sealed-explanation, explain, message,
    ;;           sealed-response, partition-missing). Each carries an m/=>
    ;;           contract (read-plain-file and explain were the two gaps), so
    ;;           covered == universe.
    ;; 222 = 212 + the editor-free swarm (card 20261215211614-40938f04):
    ;;           core/vessel-registered?, core/dispatch-unavailable-error,
    ;;           status/headless-broadcast, status/headless-presets,
    ;;           status/headless-registry-rows, status/headless-status-payload,
    ;;           collect/headless-run-result, collect/event-from-entries,
    ;;           collect/entries-since, channel/dispatched-at. Each carries
    ;;           an m/=> contract, so covered == universe.
    (is (= 225 (count (:universe report))) "every public defn of the batch")
    (is (= 225 (count (:covered report))))))

(deftest every-m29-contract-generates-both-sides
  (let [nss (set (map (comp symbol namespace)
                      (:universe (coverage/coverage {:paths batch-paths}))))]
    (doseq [ns-sym nss
            :let [_ (require ns-sym)]
            [fn-sym {:keys [schema]}] (get (m/function-schemas) ns-sym)
            arity (if (= :function (m/type schema)) (m/children schema) [schema])
            side (take 2 (m/children arity))]
      (is (= 3 (count (mg/sample side {:size 3 :seed 7})))
          (str ns-sym "/" fn-sym " " (pr-str (m/form side)))))))
