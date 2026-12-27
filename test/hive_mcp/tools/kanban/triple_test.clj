(ns hive-mcp.tools.kanban.triple-test
  "The card triple core: declarations, evidence derivation, the switch, the
   three open choices, and the guard on each writer (move, update, claim,
   create) with the switch on and off."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.swarm.datascript :as ds]
            [hive-mcp.test.stub.memory-store :as ms]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.transitions :as kt]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.kanban.update :as update]
            [hive-mcp.tools.memory.crud :as mem-crud]
            [hive-mcp.tools.memory-kanban :as mk]
            [hive-mcp.vectordb.kanban-facade :as kanban-facade]
            [hive-mcp.context.request :as req]
            [hive-mcp.tools.memory.evidence-provenance :as provenance]
            [hive-mcp.agent.identity :as identity]
            [hive-system.crypto.ed25519-der :as ed]
            [hive-mcp.tools.kanban.evidence-seal :as seal]
            [hive-mcp.tools.kanban.triple-attest :as attest]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private tid "20261208000000-aaaaaaaa")

(defn- card
  "A card fixture. Its `tags` are on record as written by a reviewer, not
   the claimant (N2: an unattributed evidence tag is no evidence), signed by
   the server for this card and tag."
  [status & {:keys [requires establishes sha closed-sha claim tags]}]
  {:id      tid
   :tags    (into ["kanban" status "priority-medium" "scope:project:hive-mcp"] tags)
   :content (cond-> {:task-type "kanban" :title "t" :status status :priority "medium"}
              requires    (assoc :requires requires)
              establishes (assoc :establishes establishes)
              sha         (assoc :sha sha)
              closed-sha  (assoc :closed-sha closed-sha)
              claim       (assoc :claim claim)
              (seq tags)  (assoc :evidence-by
                                 (into {} (map (fn [t]
                                                 [t (attest/sign-slot tid t {:writer "reviewer:9"})]))
                                       tags)))})

(defn- ports
  "Fake reads: `cards` by id, `evidence` a set of [check sha stamp]."
  [cards evidence]
  {:get-entry        (fn [id] (get cards id))
   :evidence-entries (fn [c s]
                       (for [[c' s' st] evidence :when (and (= c c') (= s s'))]
                         {:tags [(str "check:" c') (str "sha:" s') (str "stamp:" (name st))]}))})

(def ^:private no-ports (ports {} #{}))

(def ^:private signer (delay (identity/->signer (ed/generate-keypair))))

(clojure.test/use-fixtures :each
  (fn [f]
    ;; This suite models already-verified memory facts and server-signed
    ;; card records; the real signature path is exercised in
    ;; triple-provenance-test and attest-independence-test.
    (binding [seal/*signer* (constantly @signer)]
      (with-redefs [provenance/verified-writer (constantly {:writer "reviewer:9" :verified? true})]
        (f)))))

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

(deftest a-verdict-or-evidence-tag-without-a-sha-is-no-fact
  ;; Kills alone the mutant whose verdict pattern accepts a bare verdict:pass
  ;; (it would otherwise hide behind established?'s sha comparison).
  (is (= [] (triple/tag-facts ["verdict:pass" "verdict:pass@" "evidence:a" "evidence:a@" "verdict:fail@s1"])))
  (is (= [{:check "verdict" :sha "s1" :stamp :tested :source :verdict :tag "verdict:pass@s1"}]
         (triple/tag-facts ["verdict:pass" "verdict:pass@s1"]))))

(deftest a-fact-without-a-sha-establishes-nothing
  ;; Kills alone the mutant whose established? accepts a fact with a nil sha
  ;; (it would otherwise hide behind tag-facts never producing one).
  (doseq [f [{:check "a" :sha nil :stamp :tested :source :memory}
             {:check "a" :sha nil :stamp :proven :source :tag}
             {:check "verdict" :sha nil :stamp :tested :source :verdict}]]
    (is (false? (triple/established? {:check "a" :kind :verdict :level :tested} "s1" [f])) (pr-str f)))
  (is (true? (triple/established? {:check "a" :kind nil :level :tested} "s1"
                                  [{:check "a" :sha "s1" :stamp :tested :source :memory}]))))

(deftest requires-are-derived-from-the-required-cards-and-checks
  (let [done-dep (card "done" :establishes ["a"] :sha "s9" :tags ["evidence:a@s9"])
        bare-dep (card "done" :establishes ["a"] :sha "s9")
        open-dep (card "doing")]
    (is (:requires-met (triple/requires-state {:requires ["d"]} (ports {"d" done-dep} #{}) tid)))
    (is (not (:requires-met (triple/requires-state {:requires ["d"]} (ports {"d" bare-dep} #{}) tid)))
        "a done card without its own evidence does not meet a requirement")
    (is (not (:requires-met (triple/requires-state {:requires ["d"]} (ports {"d" open-dep} #{}) tid))))
    (is (not (:requires-met (triple/requires-state {:requires ["missing"]} no-ports tid))))
    (is (:requires-met (triple/requires-state {:requires [{:check "k" :sha "s"}]} (ports {} #{["k" "s" :tested]}) tid)))
    (is (not (:requires-met (triple/requires-state {:requires [{:check "k" :sha "s"}]} (ports {} #{["k" "t" :tested]}) tid))))
    (is (not (:requires-met (triple/requires-state {:requires [{:check "k" :sha "s"}]}
                                                   (ports {} #{["k" "s" :tested]}) nil)))
        "no card id: the independence judgment cannot be made, so the requirement is not met")
    (is (= {:requires-met true :unmet []} (triple/requires-state {} no-ports tid)) "no requirement is met")))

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
        (let [open-dep (ports {"dep" (card "review")} #{})]
          (is (= :requires-met (:rule (mk/create-triple-refusal {:requires ["dep"]} {:status "doing"} open-dep))))
          (is (nil? (mk/create-triple-refusal {:requires ["dep"]} {:status "todo"} open-dep))))
        (is (= :establishes-evidence
               (:rule (mk/create-triple-refusal {:establishes ["a"] :sha "s1"} {:status "done"} no-ports))))
        (is (= :declaration (:rule (mk/create-triple-refusal {:requires ["dep"]} {:status "todo"} no-ports)))
            "a required card that does not exist is refused in any status")))))

(defn- as-test-reviewer [f]
  (req/with-request-context {:identity {:verified? true :caller-id "coordinator:9"
                                        :session-role :coordinator}}
    (f)))

(deftest a-one-call-close-reads-the-tags-the-update-writes
  ;; `kanban update new_status=done add_tags=[verdict:pass@<sha>]` in ONE call:
  ;; the guard judges the card as the update leaves it, not as it was.
  (let [entry (card "review" :establishes [{:check "review" :kind :verdict}] :sha "s1")
        ev    (fn [add rm] [:kanban/update {:task-id tid :new-status "done" :_caller_id "coordinator:9"
                                            :add-tags add :remove-tags rm}])
        run   (fn [e]
                (update/update-fx {:kanban/entry entry :kanban/project-id "hive-mcp"
                                   :kanban/claim-ctx {}
                                   :kanban/triple-ctx (triple/ctx-for entry e no-ports)}
                                  e))]
    (binding [triple/*enabled?* true]
      (testing "the verdict tag added in the same call is the evidence"
        (let [fx (as-test-reviewer #(run (ev ["verdict:pass@s1"] [])))]
          (is (nil? (:kanban/triple-refused fx)))
          (is (= "done" (get-in fx [:kanban/facade-update :payload :content :status])))
          (is (= "s1" (get-in fx [:kanban/facade-update :payload :content :closed-sha])))
          (is (= {"verdict:pass@s1" {:writer "coordinator:9"}}
                 (attest/evidence-writers (get-in fx [:kanban/facade-update :payload :content])
                                          tid)))
          (is (string? (get-in fx [:kanban/facade-update :payload :content :evidence-by "verdict:pass@s1"]))
              "the card record is a signed token, not a plain map")
          (is (some #{"verdict:pass@s1"} (get-in fx [:kanban/facade-update :payload :tags])))))
      (testing "a verdict for another sha, or a bare verdict, is still refused"
        (is (= :establishes-evidence (refused (run (ev ["verdict:pass@s2"] [])))))
        (is (= :establishes-evidence (refused (run (ev ["verdict:pass"] []))))))
      (testing "evidence removed in the same call no longer counts"
        (let [held (update entry :tags conj "verdict:pass@s1")
              e    (ev [] ["verdict:pass@s1"])
              fx   (update/update-fx {:kanban/entry held :kanban/project-id "hive-mcp" :kanban/claim-ctx {}
                                      :kanban/triple-ctx (triple/ctx-for held e no-ports)}
                                     e)]
          (is (= :establishes-evidence (refused fx))))))
    (binding [triple/*enabled?* false]
      (testing "off, the context reads nothing and is the off context"
        (is (= triple/off-ctx (triple/ctx-for entry (ev ["verdict:pass@s1"] [])
                                                     {:get-entry (fn [_] (throw (ex-info "read" {})))
                                                      :evidence-entries (fn [_ _] (throw (ex-info "read" {})))})))))))

(deftest a-one-call-close-at-the-boundary
  ;; dispatch-update! with the real coeffects over the stub memory store.
  (let [review {:id "t9" :type "note" :tags ["kanban" "review" "priority-medium" "scope:project:p"]
                :content {:task-type "kanban" :title "T" :status "review" :priority "medium"
                          :establishes [{:check "review" :kind "verdict"}] :sha "s1"}}
        close  (fn [on? tag]
                 (ms/with-stub-store
                   (fn []
                     (ms/install! (ms/->stub [review]))
                     (binding [triple/*enabled?* on?]
                       (update/dispatch-update! {:task-id "t9" :new-status "done" :add-tags [tag] :_caller_id "coordinator:9"
                                                 :directory "/tmp/kanban-triple-test"})))))]
    (let [ok (as-test-reviewer #(close true "verdict:pass@s1"))]
      (is (nil? (:error ok)))
      (is (= "s1" (get-in ok [:ok :kanban/facade-update :payload :content :closed-sha]))))
    (is (= :kanban/triple-refused (:error (close true "verdict:pass@s2"))))
    (let [off (close false "verdict:pass@s2")]
      (is (nil? (:error off)) "off, nothing is guarded")
      (is (nil? (get-in off [:ok :kanban/facade-update :payload :content :closed-sha]))))))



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
                                    dissoc :started :completed :claim :holders))]
      (is (= (keys off) (keys on)) status)
      (is (= (scrub off) (scrub on)) status)
      (is (nil? (:holders (get-in off [:kanban/facade-update :payload :content])))
          "off, no holders list is written"))))

(deftest refusal-reaches-the-boundary-as-an-error
  (let [res (#'events/result-from-fx {:kanban/triple-refused {:refused true :rule :establishes-evidence
                                                              :task-id tid :path :move :missing ["a"]
                                                              :basis "s1" :message "m"}}
                                     tid)]
    (is (= :kanban/triple-refused (:error res)))
    (is (= ["a"] (:missing res)))
    (is (= "m" (:message res)))))

;; -----------------------------------------------------------------------------
;; Create: the card content written, switch off (as staging) and on
;; -----------------------------------------------------------------------------

(defn- staging-card-content
  "Oracle: `create-card-content` as staging 130bf077 had it. A create there
   wrote no card triple, whatever the call carried."
  [{:keys [title status priority context description now]}]
  (cond-> {:task-type "kanban" :title title :status status
           :priority priority :created now
           :started nil :context context}
    description (assoc :description description)))

(def ^:private now "2026-12-08T00:00:00")

(def ^:private create-inputs
  "Create calls carrying every shape of :requires, :establishes and :sha
   (absent, empty, blank, given), with and without a body, into each status."
  (for [requires    [nil [] ["dep"] [{:check "k" :sha "s"}] '("c1" "c2")]
        establishes [nil [] ["a"] [{:check "review" :kind "verdict"}] '("a" "b")]
        sha         [nil "" "s1"]
        description [nil "body"]
        status      ["todo" "doing" "review" "done"]]
    {:params (cond-> {:title "t" :context "ctx"}
               (some? requires)    (assoc :requires requires)
               (some? establishes) (assoc :establishes establishes)
               (some? sha)         (assoc :sha sha)
               description         (assoc :description description))
     :cctx   {:eff-dir "/tmp" :eff-agent "a" :priority "medium" :status status
              :project-id "hive-mcp" :idem-key nil}}))

(defn- written-content
  "The card content `persist-card!` hands the store for `params`, `cctx`:
   the JSON written, read back."
  [params cctx]
  (let [seen (atom nil)]
    (with-redefs [mem-crud/handle-add          (fn [m] (reset! seen (:content m)) {:type "text" :text "new-id"})
                  kanban-facade/active-key     (constantly :kanban)
                  kt/kanban-timestamp          (constantly now)
                  ds/register-kanban-movement! (fn [_] nil)]
      (#'mk/persist-card! params cctx))
    (some-> @seen json/read-str)))

(defn- expected-content
  "The content a create of `params` must write: staging's, plus the card
   triple when `triple?`."
  [params {:keys [status priority]} triple?]
  (let [{:keys [requires establishes sha]} params]
    (-> (staging-card-content {:title (:title params) :status status :priority priority
                               :context (:context params)
                               :description (mk/create-description params) :now now})
        (cond->
          (and triple? (seq requires))          (assoc :requires (vec requires))
          (and triple? (seq establishes))       (assoc :establishes (vec establishes))
          (and triple? (string? sha) (seq sha)) (assoc :sha sha))
        json/write-str
        json/read-str)))

(defn- create-diffs [triple?]
  (remove (fn [{:keys [params cctx]}]
            (= (expected-content params cctx triple?) (written-content params cctx)))
          create-inputs))

(deftest create-writes-the-staging-card-content-when-off
  (is (= 600 (count create-inputs)))
  (binding [triple/*enabled?* false]
    (let [diffs (create-diffs false)]
      (is (empty? diffs) (str (count diffs) " creates differ from staging, first: "
                              (pr-str (first diffs)))))))

(deftest create-stores-the-card-triple-when-on
  (binding [triple/*enabled?* true]
    (let [diffs (create-diffs true)]
      (is (empty? diffs) (str (count diffs) " creates differ, first: " (pr-str (first diffs)))))
    (testing "a stored triple is what the guard reads back"
      (let [c (written-content {:title "t" :requires ["dep"] :establishes ["a"] :sha "s1"}
                               {:status "todo" :priority "medium" :project-id "hive-mcp"})]
        (is (= ["dep"] (get c "requires")))
        (is (= ["a"] (get c "establishes")))
        (is (= "s1" (get c "sha")))))))
