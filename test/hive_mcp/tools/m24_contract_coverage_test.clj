(ns hive-mcp.tools.m24-contract-coverage-test
  "Contract coverage gate for the cov-mcp m24 batch: exactly the seventeen
   top-level tools namespaces below, not the tools/ sub-directories and not
   the other top-level tools files (those belong to m25..m31). Every public
   defn in them carries an m/=> contract; there are no exemptions."
  (:require [clojure.test :refer [deftest is]]
            [hive-schemas.coverage :as coverage]
            [malli.core :as m]
            [malli.generator :as mg]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private batch-files
  (mapv #(str "src/hive_mcp/tools/" % ".clj")
        ["agora" "analysis_bridge" "catchup" "cli" "clojure_discover" "composite"
         "core" "crystal" "diagnostics" "hive_project" "kg" "magit"
         "memory_kanban" "migration" "multi" "multi_async" "olympus"]))

(def ^:private batch-nss
  '[hive-mcp.tools.agora hive-mcp.tools.analysis-bridge hive-mcp.tools.catchup
    hive-mcp.tools.cli hive-mcp.tools.clojure-discover hive-mcp.tools.composite
    hive-mcp.tools.core hive-mcp.tools.crystal hive-mcp.tools.diagnostics
    hive-mcp.tools.hive-project hive-mcp.tools.kg hive-mcp.tools.magit
    hive-mcp.tools.memory-kanban hive-mcp.tools.migration hive-mcp.tools.multi
    hive-mcp.tools.multi-async hive-mcp.tools.olympus])

(coverage/deftest-contract-coverage m24-tools-contracts
  {:paths batch-files})

(deftest m24-gate-is-not-vacuous
  (let [report (coverage/coverage {:paths batch-files})]
    (is (= (set batch-nss) (set (map (comp symbol namespace) (:universe report))))
        "the universe is exactly the seventeen batch namespaces")
    ;; 138 = 135 + composite/loaded-var, current-at, stale-response (fix/friction-hot)
    ;; 139 = 138 + composite/fold-subdomain-props (AF-05, #711)
    ;; 144 = 139 + memory-kanban create* stages (validate-create-params!,
    ;; resolve-create-priority, create-extra-tags, create-card-content,
    ;; create-card-tags)
    ;; 145 = 144 + memory-kanban/handle-mem-kanban-diff (kanban diff, #766)
    ;; 154 = 145 + cli documented help (param-line, example-call,
    ;; format-command-help, format-documented-help) + composite command docs
    ;; and fallback (specs->input-schema, command-docs, response-text,
    ;; response-error?, fallback-answer) (#780)
    ;; 156 = 154 + memory-kanban compact-view, compact? (RS2-K1 kanban get
    ;; verbosity=compact)
    ;; 157 = 156 + memory-kanban create-triple-refusal (CBC-CARD-TRIPLE-IMPL)
    ;; 159 = 157 + memory-kanban short-task-id?, expand-short-task-id
    ;; (8-hex id suffix on kanban update)
    ;; 162 = 159 + editor-free wrap/generate work (cards 20261215211614-2a2573a7,
    ;; 20261215211633-44b5383b): tools.crystal/gather-context,
    ;; tools.hive-project/implicit-write-verdict, tools.hive-project/local-type->project-type
    ;; 165 = 162 + memory-kanban handle-mem-kanban-attach,
    ;; handle-mem-kanban-attachments, handle-mem-kanban-detach (KANBAN-IMAGES)
    ;; 167 = 165 + memory-kanban phase-agents-param, reset-context-param
    ;; (L1216-PHASE-AGENTS: the snake/kebab readers of kanban create/update)
    ;; 169 = 167 + memory-kanban handle-mem-kanban-release,
    ;; handle-mem-kanban-transfer (KANBAN-RELEASE-IF-OWNER)
    ;; 170 = 169 + crystal/wrap-refusal (why a wrap of another session is refused)
    (is (= 170 (count (:universe report))) "every public defn of the batch")
    (is (= 170 (count (:covered report))))))

(deftest every-m24-contract-generates-both-sides
  (doseq [ns-sym batch-nss
          [fn-sym {:keys [schema]}] (get (m/function-schemas) ns-sym)
          arity (if (= :function (m/type schema)) (m/children schema) [schema])
          side (take 2 (m/children arity))]
    (is (= 3 (count (mg/sample side {:size 3 :seed 7})))
        (str ns-sym "/" fn-sym " " (pr-str (m/form side))))))
