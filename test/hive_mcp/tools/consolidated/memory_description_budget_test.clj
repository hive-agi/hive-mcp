(ns hive-mcp.tools.consolidated.memory-description-budget-test
  "The memory tool description is sent with every tools/list, so per-command
   rules live in `<cmd> help` (handler docstrings) and the description stays
   small. These tests pin both halves: the budget, and that no rule was lost."
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [hive-mcp.tools.consolidated.memory :as memory]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(deftest the-description-stays-within-its-budget
  (is (< (count (:description memory/tool-def)) 2000)
      "per-command rules belong in `<cmd> help`, not the always-sent description"))

(deftest the-description-keeps-the-axiom-gate-and-async-rule
  (let [desc (:description memory/tool-def)]
    (is (str/includes? desc "NOMINATION"))
    (is (str/includes? desc "async:false"))
    (is (str/includes? desc "<cmd> help"))))

(defn- command-help [cmd]
  (str (:text ((:handler memory/tool-def) {:command (str cmd " help")}))))

(deftest command-help-carries-the-rules-moved-out-of-the-description
  (doseq [[cmd needle] [["add" "axiom-candidate"]
                        ["add" "scope:project:<id>"]
                        ["review" "audit trail"]
                        ["edit" "find+replace"]
                        ["batch-edit" "dry-run:true"]
                        ["reembed" "embedding-model swap"]
                        ["reconcile" "i_mean_it=true"]
                        ["migrate-scoped" "batch-get"]]]
    (is (str/includes? (command-help cmd) needle)
        (str cmd " help names " needle))))
