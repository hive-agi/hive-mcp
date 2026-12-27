(ns hive-mcp.tools.kanban.review-provenance-test
  "Local policy checks, synthetic data only. No transport or store."
  (:require [clojure.test :refer [deftest is]]
            [hive-mcp.tools.kanban.triple :as t]
            [hive-mcp.tools.kanban.triple-attest :as att]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- accepted [record]
  (:facts (att/attested [{:tag "fixture"}]
                        {:claim {:owner "author"}
                         :evidence-by {"fixture" record}} "sample")))

(deftest known-unattributable-is-not-independent
  (is (empty? (accepted {:writer "reviewer" :unattributable? true}))))

(deftest legacy-needs-revalidation
  (is (empty? (accepted "reviewer")) "A name alone cannot certify lineage"))

(deftest memory-needs-provenance
  (is (empty? (t/entry-facts [{:tags ["check:sample" "sha:example"]}]))
      "Require independent provenance before issuing a memory fact"))

(deftest basis-is-exact
  (is (false? (t/established? {:check "sample"} "next"
                               [{:check "sample" :sha "previous" :stamp :tested}]))))

(deftest card-content-is-owned-by-kanban
  (let [plan (requiring-resolve 'hive-mcp.tools.memory.crud.edit/build-updates)
        entry {:type "note" :tags ["kanban"] :content "{\"title\":\"before\"}"}]
    (binding [t/*enabled?* true]
      (is (not (contains? (first (plan entry {:content "{\"title\":\"after\"}"})) :content))
          "Generic edit planning should send protected cards through kanban, not plan raw replacement"))))

(deftest verified-context-is-conveyed
  (let [request (requiring-resolve 'hive-mcp.context.request/*request-ctx*)
        wave (requiring-resolve 'hive-mcp.batch/execute-wave)
        result (promise)
        handler (fn [args] (deliver result (att/caller-of args)) {:ok true})]
    (with-bindings {request {:identity {:verified? true :caller-id "fixture-author"}}}
      @(future (wave (constantly handler) [{:id "check" :tool "fixture" :command "check"}])))
    (is (= "fixture-author" (deref result 5000 :no-call)))))
