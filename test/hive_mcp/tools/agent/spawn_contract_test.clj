(ns hive-mcp.tools.agent.spawn-contract-test
  "Contract facets for the spawn handler's pure readers: spawn-brief (task,
   else prompt, blank as absent, a disagreement refused), effective-parent
   (explicit parent, else the caller unless it is a sessionless coordinator
   lane), sandbox-decision (fails closed) and chat-point-refusal. A golden
   pins loop-opts, turn-budget-opt and the type refusal of handle-spawn."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-mcp.tools.agent.spawn :as sp]
            [hive-mcp.tools.agent.helpers :as h]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :as golden]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private Brief [:enum "" " " "fix the bug" "write tests"])

(defn- refused
  "Run f; an ex-info is :refused (spawn-brief's disagreement)."
  [f]
  (try (f) (catch clojure.lang.ExceptionInfo _ :refused)))

;; Inputs never disagree (prompt is blank, absent or equal to task), so the
;; contracted var answers instead of throwing; the refusal is pinned in
;; spawn-readers-golden.
(deftrifecta-from-schema spawn-brief-prefers-task-and-refuses-disagreement
  #'sp/spawn-brief
  {:in [:cat [:map {:gen/fmap (fn [{:keys [task prompt] :as m}]
                                (if (and (not (str/blank? task)) (not (str/blank? prompt)))
                                  (assoc m :prompt task)
                                  m))}
              [:task {:optional true} Brief] [:prompt {:optional true} Brief]]]
   :out [:maybe :string]
   :rel (fn [[{:keys [task prompt]}] out]
          (= (or (when-not (str/blank? task) task)
                 (when-not (str/blank? prompt) prompt))
             out))
   :classify (fn [[{:keys [task]}] out]
               (cond (nil? out) :none (= task out) :task :else :prompt))
   :classify-domain #{:none :task :prompt}
   :classify-floor 10
   :golden-path "test/golden/hive-mcp/tools/agent/spawn-brief.edn"
   :num-tests 150})

(deftrifecta-from-schema effective-parent-follows-the-caller-lanes
  #'sp/effective-parent
  {:in [:cat [:map
              [:parent {:optional true} [:enum "" "  " "ling-p"]]
              [:_caller_id {:optional true} [:enum "coordinator" "coordinator-hive" "coordinator:s1" "ling-c"]]]]
   :out [:maybe :string]
   :rel (fn [[{:keys [parent _caller_id]}] out]
          (cond (not (str/blank? parent))       (= parent out)
                (= "coordinator:s1" _caller_id) (= _caller_id out)
                (= "ling-c" _caller_id)         (= _caller_id out)
                :else                           (nil? out)))
   :classify (fn [_ out] (if out :attributed :root))
   :classify-domain #{:attributed :root}
   :golden-path "test/golden/hive-mcp/tools/agent/spawn-effective-parent.edn"
   :num-tests 120})

(deftrifecta-from-schema chat-point-refusal-names-what-would-be-dropped
  #'sp/chat-point-refusal
  {:in [:cat [:enum :claude :headless :hive-agent]
        [:map {:gen/fmap (fn [m] (if (or (:resume m) (:chat-run-id m)) m (assoc m :resume {:run-id "r"})))}
         [:resume {:optional true} [:map [:run-id [:enum "r"]]]]
         [:chat-run-id {:optional true} [:enum "c"]]
         [:llm-retries {:optional true} [:enum 1]]]
        [:or [:= #{}] [:= #{:sandbox}] [:= #{:chat-points}] [:= #{:chat-points :sandbox}]]]
   :out [:maybe :string]
   :rel (fn [[_ opts caps] out]
          (if (and (or (contains? opts :resume) (contains? opts :chat-run-id))
                   (not (contains? caps :chat-points)))
            (and (string? out)
                 (= (contains? opts :resume) (str/includes? out "resume"))
                 (= (contains? opts :chat-run-id) (str/includes? out "chat_run_id")))
            (nil? out)))
   :classify (fn [_ out] (if out :refused :admitted))
   :classify-domain #{:refused :admitted}
   :golden-path "test/golden/hive-mcp/tools/agent/spawn-chat-point-refusal.edn"
   :num-tests 120})

(golden/deftest-golden spawn-readers-golden
  "test/golden/hive-mcp/tools/agent/spawn-readers.edn"
  {:brief-refused (refused #(sp/spawn-brief {:task "a" :prompt "b"}))
   :sandbox       (mapv sp/sandbox-decision [nil true false "true" "false" "darkmatter" {:backend "x"}])
   :normalize-sb  [(sp/normalize-sandbox "true") (refused #(sp/normalize-sandbox "darkmatter"))]
   :loop-opts     (sp/loop-opts {:llm_retries 2 :chat_run_id "c" :resume {:run_id "r" :at {:seq 1}}} nil)
   :loop-bad      (refused #(sp/loop-opts {:llm_retries -1} nil))
   :resume        [(sp/normalize-resume nil) (sp/normalize-resume {:run_id "r" :prompt "p"})]
   :turn-budget   [(sp/turn-budget-opt identity {:initial 3}) (sp/turn-budget-opt nil nil)
                   (refused #(sp/turn-budget-opt nil {:initial 3}))]
   :time-budget   [(mapv sp/time-budget-opt [nil 1500 "1500" 0 -5])
                   (refused #(sp/time-budget-opt "soon"))
                   (refused #(sp/time-budget-opt 1.5))
                   (sp/loop-opts {:time_budget_ms 1500 :llm_retries 2} nil)
                   (sp/loop-opts {:time_budget_ms 0} nil)]
   :editor        [(sp/editor-preflight-refusal :headless (constantly false))
                   (some? (sp/editor-preflight-refusal :vterm (constantly false)))]
   :provider      (sp/provider-preflight-refusal :claude :anthropic)
   :grant-share   (sp/spawn-grant nil nil)
   :bad-type      (sp/handle-spawn {:type "nope"})})

(def ^:private card-edges
  [{:kg-edge/from "plan-1" :kg-edge/to "c-1" :kg-edge/relation :depends-on}
   {:kg-edge/from "c-1" :kg-edge/to "dec-1" :kg-edge/relation :refines}
   {:kg-edge/from "dec-2" :kg-edge/to "c-1" :kg-edge/relation :relates}])

;; RS2-I2: a spawn with a card. With no task the card brief is attached (and
;; the no-task warning is gone); with a task the task is kept plus one line;
;; a card that cannot be read is a refusal map, never a nil brief.
(golden/deftest-golden spawn-card-brief-golden
  "test/golden/hive-mcp/tools/agent/spawn-card-brief.edn"
  {:links        (sp/card-links "c-1" card-edges)
   :task+card    (sp/resolve-brief {:task "fix it" :kanban_task_id "c-1"} false)
   :task         (sp/resolve-brief {:task "fix it"} false)
   :resume+card  (sp/resolve-brief {:kanban_task_id "c-1"} true)
   :nothing      (sp/resolve-brief {} false)
   :card         (with-redefs [hive-spi.kanban.registry/get-task
                               (fn [id] {:id id :title "T" :description "D"})]
                   (binding [sp/*card-edges* (constantly card-edges)
                             sp/*memory-entry* (constantly nil)]
                     (sp/resolve-brief {:kanban_task_id "c-1"} false)))
   :card-missing (with-redefs [hive-spi.kanban.registry/get-task (constantly nil)]
                   (sp/resolve-brief {:kanban_task_id "c-x"} false))
   :provider-bad (with-redefs [hive-spi.kanban.registry/get-task (fn [_] (throw (ex-info "down" {})))]
                   (sp/resolve-brief {:kanban_task_id "c-y"} false))})

(deftest ports-are-callable
  (is (m/validate [:maybe h/Port] (sp/turn-budget-normalizer)))
  (is (ifn? sp/*editor-reachable?*))
  (is (ifn? sp/*get-slave*)))
