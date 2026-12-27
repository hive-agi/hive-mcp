(ns hive-mcp.tools.kanban.contract-coverage-test
  "Contract coverage gate for tools/kanban and tools/kanban/list (cov-mcp
   m28), plus facets for the kanban namespaces that had none: predicates,
   catchup-block and effects. Every public defn under src/hive_mcp/tools/kanban
   carries an m/=> contract; there are no exemptions."
  (:require [clojure.test :refer [deftest is]]
            [hive-mcp.tools.kanban.catchup-block :as cb]
            [hive-mcp.tools.kanban.effects :as effects]
            [hive-mcp.tools.kanban.predicates :as pred]
            [hive-schemas.coverage :as coverage]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [malli.core :as m]
            [malli.generator :as mg]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private kanban-dir "src/hive_mcp/tools/kanban")

(def ^:private kanban-nss
  '[hive-mcp.tools.kanban.catchup-block hive-mcp.tools.kanban.claim hive-mcp.tools.kanban.coeffects
    hive-mcp.tools.kanban.effects hive-mcp.tools.kanban.events
    hive-mcp.tools.kanban.filters hive-mcp.tools.kanban.fx-builders hive-mcp.tools.kanban.migration
    hive-mcp.tools.kanban.port hive-mcp.tools.kanban.predicates
    hive-mcp.tools.kanban.transitions hive-mcp.tools.kanban.update
    hive-mcp.tools.kanban.list.plan hive-mcp.tools.kanban.list.source
    hive-mcp.tools.kanban.diff hive-mcp.tools.kanban.card-brief
    hive-mcp.tools.kanban.owner-liveness hive-mcp.tools.kanban.attachments
    hive-mcp.tools.kanban.handover])

(coverage/deftest-contract-coverage tools-kanban-contracts
  {:paths [kanban-dir]})

(deftest tools-kanban-gate-is-not-vacuous
  (let [report (coverage/coverage {:paths [kanban-dir]})]
    ;; 140 = 132 + RS2-K1: list/plan claimed-by-filter, claimed-by?,
    ;; select-claimed-by; catchup-block held-cards, cards-held-by,
    ;; gather-board, caller-section, cached-board
    ;; 145 = 140 + RS2-I2: card-brief triple-lines, dag-prompt,
    ;; rules-section, report-line, render
    ;; 144 = 145 - filters/->instant: hive-schemas 0.2.5's scanner reads
    ;; `(defn ^:private ...)` as private (0.2.2 looked only at the head), and
    ;; ->instant is a private var. Its m/=> contract stays.
    ;; 149 = 144 + HYGIENE-C6: effects card-done-payload; owner-liveness
    ;; coordinator-status, adapter?, liveness, install!
    ;; 150 = 149 + C6 fix round 2: effects publish-card-done! (the publish
    ;; moved out of the fx runner, after the commit)
    ;; 174 = 150 + CBC-CARD-TRIPLE-IMPL: triple (22 public defns: enabled?,
    ;; claim-gated?, withdrawal-step, evidence-basis, requires-of,
    ;; establishes-of, declares?, tag-facts, entry-facts, established?,
    ;; evidence-state, default-ports, card-evidence, requires-state, read-ctx,
    ;; holder-verdict?, required-rules, refusal, close-content, relevant?,
    ;; ctx-for, register!) + events requires-check-fx, dispatch-requires-check!
    ;; 191 = 174 + CBC-CARD-TRIPLE-ON: triple evidence-tag?, writer-of;
    ;; triple-attest evidence-writers, attested, record-writer; triple-decl
    ;; declaration-problems, declaration-refusal, triple-edit,
    ;; apply-triple-edit, with-triple-edit, dependents, register!;
    ;; requires-check open-dependents, reopened?, after-commit!; events
    ;; after-commit, triple-off-error
    ;; 207 = 198 + KANBAN-IMAGES: attachments (attachments-of, listing,
    ;; with-attachment, without-attachment, attachments-fx, register!,
    ;; attach!, detach!, live-store-fn)
    ;; 221 = 207 + L1216-PHASE-AGENTS: 9 in phase-agents (normalize, valid?,
    ;; explain, shape, profile-ref?, ref-of, declared, agent-for, phases),
    ;; card-brief phase-agents-lines, predicates coerce-flag, events
    ;; invalid-phase-agents-error, invalid-reset-context-error and
    ;; reset-context-clear?. The snake/kebab param readers
    ;; (phase-agents-param, reset-context-param) live on
    ;; hive-mcp.tools.memory-kanban, which this gate does not walk (it covers
    ;; src/hive_mcp/tools/kanban only); they carry m/=> contracts too.
    ;; 227 = 221 + KANBAN-RELEASE-IF-OWNER: handover (release-fx,
    ;; transfer-fx, register!, dispatch-release!, dispatch-transfer!) and
    ;; claim strip-claim, public for it
    ;; 231 = 227 + ATTEST-2 and ATTEST-3: triple-attest caller-of,
    ;; writer-record, live-lineage?, verified-writer?
    ;; 243 = 231 + CBC-CARD-TRIPLE-ATTEST-4: holders (Holder, coordinator-id?,
    ;; agent-key, recorded, with-holders), attest-policy (Record, Question,
    ;; permits?), evidence-seal (card-domain, memory-domain, max-token-length,
    ;; seal, unseal), triple-attest rewritten (verified-agent, operator?,
    ;; lineage, holders-of, claimants, sign-slot, creator-of, evidence-writers,
    ;; attested, record-writer, writer-record, caller-of, slave-row),
    ;; triple holders-of/requirement-facts (private) and claim holders-of.
    ;; 244 = 243 + CBC-CARD-TRIPLE-ATTEST-4 review repairs: attest-policy
    ;; unreadable-holders (the holders whose lineage cannot be read).
    (is (= 244 (count (:universe report))) "every public defn of tools/kanban, tools/kanban/list and tools/kanban/diff")
    (is (= 244 (count (:covered report))))))

(deftest every-tools-kanban-contract-generates-both-sides
  (apply require kanban-nss)
  (doseq [ns-sym kanban-nss
          [fn-sym {:keys [schema]}] (get (m/function-schemas) ns-sym)
          arity (if (= :function (m/type schema)) (m/children schema) [schema])
          side (take 2 (m/children arity))]
    (is (= 3 (count (mg/sample side {:size 3 :seed 7})))
        (str ns-sym "/" fn-sym " " (pr-str (m/form side))))))

(def ^:private Status
  [:maybe [:enum "todo" "doing" "review" "done" "inprogress" "inreview" "bogus"]])

(deftrifecta-from-schema normalize-status-maps-the-aliases
  #'pred/normalize-status
  {:in [:cat Status]
   :out [:maybe :string]
   :rel (fn [[s] out] (= out (get {"inprogress" "doing" "inreview" "review"} s s)))
   :golden-path "test/golden/hive-mcp/tools/kanban/normalize-status.edn"
   :num-tests 100})

(deftrifecta-from-schema done-is-exactly-done
  #'pred/done?
  {:in [:cat Status]
   :out :boolean
   :rel (fn [[s] out] (= out (= "done" s)))
   :golden-path "test/golden/hive-mcp/tools/kanban/done.edn"
   :num-tests 100})

(def ^:private Summary
  [:maybe [:map {:closed true}
           [:counts [:map-of [:enum :todo :doing :done] [:int {:min 0 :max 5}]]]
           [:recent-todos [:vector {:max 2} [:map {:closed true}
                                             [:id [:enum "a" "b"]] [:title [:enum "t"]] [:tags [:= []]]]]]
           [:scope-tag [:maybe [:enum "scope:project:x"]]]]])

(deftrifecta-from-schema catchup-section-is-the-summary-plus-a-hint
  #'cb/catchup-section
  {:in [:cat Summary]
   :out [:maybe [:map [:hint :string]]]
   :rel (fn [[{:keys [counts recent-todos] :as s}] out]
          ;; an empty board (no counts, no todos) is not news: nil
          (if (or (pos? (apply + (vals (or counts {})))) (seq recent-todos))
            (= s (dissoc out :hint))
            (nil? out)))
   :classify (fn [_ out] (if out :news :empty))
   :classify-domain #{:news :empty}
   :golden-path "test/golden/hive-mcp/tools/kanban/catchup-section.edn"
   :num-tests 100})

(deftrifecta-from-schema archive-task-data-keeps-the-id
  #'effects/archive-task-data
  {:in [:cat [:maybe [:map {:closed true}
                      [:id [:enum "a" "b"]]
                      [:tags [:vector {:max 2} [:enum "kanban" "x"]]]]]
        [:enum "a" "b"]]
   :out [:map [:id any?] [:tags any?]]
   :rel (fn [[e tid] out]
          (and (= tid (:id out)) (= (or (:tags e) []) (:tags out))))
   :golden-path "test/golden/hive-mcp/tools/kanban/archive-task-data.edn"
   :num-tests 100})

(deftest valid-status-and-entry-predicates
  (is (true? (pred/valid-status? "todo")))
  (is (false? (pred/valid-status? "bogus")))
  (is (true? (pred/kanban-task-type? {:task-type "kanban"})))
  ;; the contract promises [:maybe [:= true]]: a non-kanban type is nil
  (is (nil? (pred/kanban-task-type? {:task-type "note"}))))

