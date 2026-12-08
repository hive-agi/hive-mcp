(ns hive-mcp.tools.kanban.triple-test
  "The card triple core: declarations, evidence derivation, the switch, the
   three open choices, and the guard on each writer (move, update, claim,
   create) with the switch on and off."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.kanban.update :as update]
            [hive-mcp.tools.memory-kanban :as mk]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private tid "20261208000000-aaaaaaaa")

(defn- card [status & {:keys [requires establishes sha closed-sha claim tags]}]
  {:id      tid
   :tags    (into ["kanban" status "priority-medium" "scope:project:hive-mcp"] tags)
   :content (cond-> {:task-type "kanban" :title "t" :status status :priority "medium"}
              requires    (assoc :requires requires)
              establishes (assoc :establishes establishes)
              sha         (assoc :sha sha)
              closed-sha  (assoc :closed-sha closed-sha)
              claim       (assoc :claim claim))})

(defn- ports
  "Fake reads: `cards` by id, `evidence` a set of [check sha stamp]."
  [cards evidence]
  {:get-entry        (fn [id] (get cards id))
   :evidence-entries (fn [c s]
                       (for [[c' s' st] evidence :when (and (= c c') (= s s'))]
                         {:tags [(str "check:" c') (str "sha:" s') (str "stamp:" (name st))]}))})

(def ^:private no-ports (ports {} #{}))

(deftest declarations-normalize
  (let [c {:requires ["c1" {:card "c2"} {:check "k" :sha "s"} {"check" "j" "sha" "t" "level" "proven"}]
           :establishes ["a" :b {:check "review" :kind :verdict} {"check" "p" "level" "proven"}]}]
    (is (= [{:card "c1"} {:card "c2"} {:check "k" :sha "s" :level :tested}
            {:check "j" :sha "t" :level :proven}]
           (triple/requires-of c)))
    (is (= [{:check "a" :kind nil :level :tested} {:check "b" :kind nil :level :tested}
            {:check "review" :kind :verdict :level :tested} {:check "p" :kind nil :level :proven}]
           (triple/establishes-of c)))
    (is (triple/declares? c))
    (is (not (triple/declares? {:title "x"})))))

(deftest evidence-is-read-from-sha-carrying-tags-and-memories
  (testing "a verdict tag counts only with a sha, and only for a :verdict check"
    (let [est [{:check "review" :kind :verdict :level :tested}]]
      (is (= :none (:evidence (triple/evidence-state est "s1" (triple/tag-facts ["verdict:pass"])))))
      (is (= :all (:evidence (triple/evidence-state est "s1" (triple/tag-facts ["verdict:pass@s1"])))))
      (is (= :none (:evidence (triple/evidence-state est "s2" (triple/tag-facts ["verdict:pass@s1"])))))
      (is (= :none (:evidence (triple/evidence-state [{:check "unit" :kind nil :level :tested}] "s1"
                                                     (triple/tag-facts ["verdict:pass@s1"])))))))
  (testing "evidence:<check>@<sha> tags, partial and all"
    (let [est (triple/establishes-of {:establishes ["a" "b"]})]
      (is (= {:evidence :partial :missing ["b"]}
             (triple/evidence-state est "s1" (triple/tag-facts ["evidence:a@s1"]))))
      (is (= {:evidence :all :missing []}
             (triple/evidence-state est "s1" (triple/tag-facts ["evidence:a@s1" "evidence:b@s1"]))))))
  (testing "memory stamps must reach the check's level; unproven and stale count for nothing"
    (let [est [{:check "p" :kind nil :level :model-checked}]]
      (is (= :none (:evidence (triple/evidence-state est "s" (triple/entry-facts [{:tags ["check:p" "sha:s" "stamp:tested"]}])))))
      (is (= :all (:evidence (triple/evidence-state est "s" (triple/entry-facts [{:tags ["check:p" "sha:s" "stamp:proven"]}])))))
      (is (= :none (:evidence (triple/evidence-state est "s" (triple/entry-facts [{:tags ["check:p" "sha:s" "stamp:stale"]}])))))))
  (testing "no sha, no evidence"
    (is (= :none (:evidence (triple/evidence-state [{:check "a"}] nil (triple/tag-facts ["evidence:a@s1"]))))))
  (testing "nothing established is all evidence"
    (is (= :all (:evidence (triple/evidence-state [] nil []))))))

(deftest requires-are-derived-from-the-required-cards-and-checks
  (let [done-dep (card "done" :establishes ["a"] :sha "s9" :tags ["evidence:a@s9"])
        bare-dep (card "done" :establishes ["a"] :sha "s9")
        open-dep (card "doing")]
    (is (:requires-met (triple/requires-state {:requires ["d"]} (ports {"d" done-dep} #{}))))
    (is (not (:requires-met (triple/requires-state {:requires ["d"]} (ports {"d" bare-dep} #{}))))
        "a done card without its own evidence does not meet a requirement")
    (is (not (:requires-met (triple/requires-state {:requires ["d"]} (ports {"d" open-dep} #{})))))
    (is (not (:requires-met (triple/requires-state {:requires ["missing"]} no-ports))))
    (is (:requires-met (triple/requires-state {:requires [{:check "k" :sha "s"}]} (ports {} #{["k" "s" :tested]}))))
    (is (not (:requires-met (triple/requires-state {:requires [{:check "k" :sha "s"}]} (ports {} #{["k" "t" :tested]})))))
    (is (= {:requires-met true :unmet []} (triple/requires-state {} no-ports)) "no requirement is met")))

(deftest the-switch-is-off-by-default-and-read-from-config
  (let [cfg (fn [v] (fn [svc k & {:keys [default]}]
                      (if (= [svc k] [:kanban :card-triple-guards]) v default)))]
    (with-redefs [hive-mcp.config.core/get-service-value (cfg nil)]
      (is (false? (triple/enabled?)) "absent key is off"))
    (with-redefs [hive-mcp.config.core/get-service-value (cfg true)]
      (is (true? (triple/enabled?))))
    (binding [triple/*enabled?* false]
      (with-redefs [hive-mcp.config.core/get-service-value (cfg true)]
        (is (false? (triple/enabled?)) "the binding wins")))))

(deftest open-choice-1-a-claim-that-writes-a-holder-is-gated
  (is (true? (triple/claim-gated?)))
  (is (= #{:requires-met} (triple/required-rules :claim nil :take)))
  (is (= #{} (triple/required-rules :claim nil :keep)))
  (is (= #{} (triple/required-rules :claim nil :skip))))

(deftest open-choice-2-a-withdrawn-requirement-strips-the-claim-and-moves-to-todo
  (is (= {:new-status "todo"} (triple/withdrawal-step {:status "doing"} false)))
  (is (= {:new-status "todo"} (triple/withdrawal-step {:status "review" :claim {:owner "a"}} false)))
  (is (nil? (triple/withdrawal-step {:status "review"} false)) "nothing held, nothing in doing")
  (is (nil? (triple/withdrawal-step {:status "doing" :claim {:owner "a"}} true)))
  (binding [triple/*enabled?* true]
    (let [entry (card "doing" :requires ["dep"] :claim {:owner "coordinator:1" :since "t0"})
          fx    (events/requires-check-fx {:kanban/entry entry :kanban/project-id "hive-mcp"
                                           :kanban/triple-ctx (triple/ctx-for entry [:kanban/requires-check {}] no-ports)}
                                          [:kanban/requires-check {:task-id tid}])
          c     (get-in fx [:kanban/facade-update :payload :content])]
      (is (= "todo" (:status c)))
      (is (nil? (:claim c)) "the claim is stripped in the same commit"))
    (let [entry (card "doing" :requires ["dep"])
          ok    (ports {"dep" (card "done")} #{})]
      (is (contains? (events/requires-check-fx {:kanban/entry entry
                                                :kanban/triple-ctx (triple/ctx-for entry [:kanban/requires-check {}] ok)}
                                               [:kanban/requires-check {:task-id tid}])
                     :kanban/requires-held)))))

(deftest open-choice-3-evidence-is-pinned-to-the-sha-the-card-was-closed-on
  (is (= "s1" (triple/evidence-basis {:status "doing" :sha "s1"} nil)))
  (is (= "s2" (triple/evidence-basis {:status "doing" :sha "s1"} "s2")) "the done move names its sha")
  (is (= "s1" (triple/evidence-basis {:status "done" :sha "s5" :closed-sha "s1"} nil))
      "a done card stays judged on its close sha, a newer card sha does not reopen it")
  (binding [triple/*enabled?* true]
    (let [entry (card "review" :establishes ["a"] :tags ["evidence:a@s1"])
          ctx   (triple/ctx-for entry [:kanban/move {:new-status "done" :sha "s1"}] no-ports)
          fx    (events/move-fx {:kanban/entry entry :kanban/project-id "hive-mcp" :kanban/triple-ctx ctx}
                                [:kanban/move {:task-id tid :new-status "done" :sha "s1"}])]
      (is (= "s1" (get-in fx [:kanban/facade-update :payload :content :closed-sha]))))))

(defn- refused [fx] (get-in fx [:kanban/triple-refused :rule]))

(deftest every-writer-runs-the-guard-when-on
  (binding [triple/*enabled?* true]
    (let [unmet  (card "todo" :requires ["dep"])
          noevid (card "review" :establishes ["a"] :sha "s1")
          cofx   (fn [e ev] {:kanban/entry e :kanban/project-id "hive-mcp"
                             :kanban/claim-ctx {}
                             :kanban/triple-ctx (triple/ctx-for e ev no-ports)})]
      (testing "move into doing with unmet requires"
        (let [ev [:kanban/move {:task-id tid :new-status "doing" :owner "coordinator:1"}]]
          (is (= :requires-met (refused (events/move-fx (cofx unmet ev) ev))))))
      (testing "move into done without evidence"
        (let [ev [:kanban/move {:task-id tid :new-status "done"}]]
          (is (= :establishes-evidence (refused (events/move-fx (cofx noevid ev) ev))))))
      (testing "update (move + edit) refuses as a whole"
        (let [ev [:kanban/update {:task-id tid :new-status "done" :title "new" :add-tags ["verdict:pass"]}]
              fx (update/update-fx (cofx noevid ev) ev)]
          (is (= #{:kanban/triple-refused} (set (keys fx))))))
      (testing "claim without a move that writes a holder"
        (let [ev [:kanban/claim {:task-id tid :owner "coordinator:1"}]]
          (is (= :requires-met (refused (events/claim-fx (cofx unmet ev) ev))))))
      (testing "create straight into doing or done"
        (is (= :requires-met (:rule (mk/create-triple-refusal {:requires ["dep"]} {:status "doing"} no-ports))))
        (is (= :establishes-evidence
               (:rule (mk/create-triple-refusal {:establishes ["a"] :sha "s1"} {:status "done"} no-ports))))
        (is (nil? (mk/create-triple-refusal {:requires ["dep"]} {:status "todo"} no-ports)))))))

(deftest off-the-guards-change-nothing
  (binding [triple/*enabled?* false]
    (let [unmet (card "todo" :requires ["dep"] :establishes ["a"])
          ev    [:kanban/move {:task-id tid :new-status "done"}]
          ctx   (triple/ctx-for unmet ev no-ports)]
      (is (= triple/off-ctx ctx))
      (is (contains? (events/move-fx {:kanban/entry unmet :kanban/project-id "hive-mcp" :kanban/triple-ctx ctx} ev)
                     :kanban/facade-update))
      (is (nil? (get-in (events/move-fx {:kanban/entry unmet :kanban/project-id "hive-mcp" :kanban/triple-ctx ctx} ev)
                        [:kanban/facade-update :payload :content :closed-sha]))
          "off, a done move writes no :closed-sha")
      (is (nil? (mk/create-triple-refusal {:requires ["dep"]} {:status "doing"} no-ports))))))

(deftest a-card-that-declares-nothing-behaves-as-today-when-on
  (doseq [status ["todo" "doing" "review" "done"]]
    (let [e  (card "todo")
          ev [:kanban/move {:task-id tid :new-status status :owner "coordinator:1"}]
          on (binding [triple/*enabled?* true]
               (events/move-fx {:kanban/entry e :kanban/project-id "hive-mcp" :kanban/claim-ctx {}
                                :kanban/triple-ctx (triple/ctx-for e ev no-ports)} ev))
          off (events/move-fx {:kanban/entry e :kanban/project-id "hive-mcp" :kanban/claim-ctx {}} ev)
          scrub (fn [fx] (update-in fx [:kanban/facade-update :payload :content]
                                    dissoc :started :completed :claim))]
      (is (= (keys off) (keys on)) status)
      (is (= (scrub off) (scrub on)) status))))

(deftest refusal-reaches-the-boundary-as-an-error
  (let [res (#'events/result-from-fx {:kanban/triple-refused {:refused true :rule :establishes-evidence
                                                              :task-id tid :path :move :missing ["a"]
                                                              :basis "s1" :message "m"}}
                                     tid)]
    (is (= :kanban/triple-refused (:error res)))
    (is (= ["a"] (:missing res)))
    (is (= "m" (:message res)))))
