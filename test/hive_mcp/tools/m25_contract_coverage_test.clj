(ns hive-mcp.tools.m25-contract-coverage-test
  "Contract coverage gates for the cov-mcp m25 batch: the seven top-level
   tools namespaces below (the other top-level tools files belong to m24
   and m26..m31) and the whole tools/agent directory. Every public defn in
   them carries an m/=> contract; there are no exemptions."
  (:require [clojure.test :refer [deftest is]]
            [hive-schemas.coverage :as coverage]
            [malli.core :as m]
            [malli.generator :as mg]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private top-level-files
  (mapv #(str "src/hive_mcp/tools/" % ".clj")
        ["op_outcome" "presets" "projectile" "registry" "result_bridge"
         "schema_keys" "session_complete"]))

(def ^:private agent-dir "src/hive_mcp/tools/agent")

(def ^:private top-level-nss
  '[hive-mcp.tools.op-outcome hive-mcp.tools.presets hive-mcp.tools.projectile
    hive-mcp.tools.registry hive-mcp.tools.result-bridge hive-mcp.tools.schema-keys
    hive-mcp.tools.session-complete])

(def ^:private agent-nss
  '[hive-mcp.tools.agent.dag hive-mcp.tools.agent.dispatch hive-mcp.tools.agent.helpers
    hive-mcp.tools.agent.lifecycle hive-mcp.tools.agent.reconcile hive-mcp.tools.agent.spawn
    hive-mcp.tools.agent.status])

(coverage/deftest-contract-coverage m25-top-level-tools-contracts
  {:paths top-level-files})

(coverage/deftest-contract-coverage m25-tools-agent-contracts
  {:paths [agent-dir]})

(deftest m25-gates-are-not-vacuous
  (let [top   (coverage/coverage {:paths top-level-files})
        agent (coverage/coverage {:paths [agent-dir]})]
    (is (= (set top-level-nss) (set (map (comp symbol namespace) (:universe top)))))
    (is (= (set agent-nss) (set (map (comp symbol namespace) (:universe agent)))))
    ;; 49, not 50: registry/get-base-tools is `(defn ^:private ...)`, which
    ;; hive-schemas 0.2.5's scanner reads as private (0.2.2 looked only at the
    ;; head). The var is private; its m/=> contract stays.
    ;; 50 = 49 + projectile/search-directory-refusal (project search refuses a
    ;; directory it cannot honour; carries its m/=> contract, so covered == universe).
    ;; 50 stays 50: editor-absent? moved out of tools.projectile into
    ;; tools.project-local (a kernel ns both fallbacks share), where the
    ;; m24 batch gate counts it.
    ;; 51 = 50 + projectile/search-pattern (project search reads `pattern`,
    ;; else `query`; carries its m/=> contract, so covered == universe).
    (is (= 51 (count (:universe top)) (count (:covered top))) "every top-level public defn")
    ;; 49 on staging (tier-model and request-caller) + 6 card-brief fns in
    ;; tools.agent.spawn (card-links, card-refusal, default-card-brief,
    ;; card-brief, card-of-record-line, resolve-brief): 49 -> 55; + effort-refusal: 56;
    ;; + resume-task-id (spawn, with its m/=> contract): 57.
    ;; + route-why (spawn, with its m/=> contract; the spawn reply says which
    ;;   layer chose the model that runs, GUARD-ROUTE-PIN): 58.
    ;; + current-run-tasks (lifecycle, with its m/=> contract; agent collect
    ;;   answers only the tasks of the agent's current run): 59.
    ;; + backed-status? (lifecycle, with its m/=> contract; agent cleanup keeps
    ;;   a ling whose headless backend still holds its loop, :aborting included): 60.
    ;; + shout-ring (status, the LIVE agent shout ring the digest projects): 61.
    ;; + run-answer (lifecycle: collect's run-status fallback for a native
    ;; subscription run, with its m/=> contract): 62.
    ;; FB-2 (spawn preflight / dry_run) adds 8 contracted public fns in
    ;; tools.agent.spawn (provider-backend, backend-provider-refusal,
    ;; credential-message, vessel-need, accepted-modes, accepted-mode?,
    ;; admission-verdict, dry-run?): 70 == covered.
    ;; + reconcile-split and helpers/split-elisp-lings (with their m/=>
    ;; contracts; agent status names the rows it hides): 73.
    ;; + ended-row? and mark-unconfirmed (reconcile.clj, with their m/=>
    ;; contracts; a row is hidden only on a recorded end of its run, and the
    ;; unconfirmed mark and age of a silent row nothing knows): 75.
    ;; - lifecycle/backed-status?, read by nothing since cleanup goes by the
    ;; recorded end: 74.
    (is (= 74 (count (:universe agent)) (count (:covered agent))) "every tools/agent public defn")))

(deftest every-m25-contract-generates-both-sides
  (doseq [ns-sym (concat top-level-nss agent-nss)
          [fn-sym {:keys [schema]}] (get (m/function-schemas) ns-sym)
          arity (if (= :function (m/type schema)) (m/children schema) [schema])
          side (take 2 (m/children arity))]
    (is (= 3 (count (mg/sample side {:size 3 :seed 7})))
        (str ns-sym "/" fn-sym " " (pr-str (m/form side))))))
