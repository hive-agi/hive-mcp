(ns hive-mcp.tools.kanban.triple-on-test
  "What the card-triple guards must do before they are switched on (card
   20261210141039-6b6414ec, ruling 20261219140226-1a2c6438 item 7): the
   withdrawal is wired (N3), a claim made by agent spawn is gated, evidence
   a claimant wrote counts for nothing (N2), each lock is a refusal with a
   reason and has an edit path, and the hive-knowledge done path is guarded."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.test.stub.memory-store :as ms]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.context.request :as req]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.port :as kport]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.kanban.update :as update]
            [hive-mcp.tools.memory-kanban :as mk]
            [hive-spi.kanban :as kanban]
            [hive-mcp.tools.kanban.triple-decl :as decl]
            [hive-mcp.tools.kanban.triple-attest :as attest]
            [malli.core :as m]
            [hive-mcp.tools.kanban.requires-check :as rc]
            [taoensso.timbre :as log]
            [hive-mcp.tools.kanban.schema :as ks]
            [hive-mcp.tools.kanban.evidence-seal :as seal]
            [hive-mcp.tools.kanban.attest-policy :as policy]
            [hive-mcp.agent.identity :as identity]
            [hive-system.crypto.ed25519-der :as ed]
            [hive-mcp.tools.memory.evidence-provenance :as provenance]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- card
  [id status & {:keys [requires establishes sha claim tags evidence-by]}]
  {:id      id
   :type    "note"
   :tags    (into ["kanban" status "priority-medium" "scope:project:p"] tags)
   :content (cond-> {:task-type "kanban" :title (str "T " id) :status status :priority "medium"}
              requires    (assoc :requires requires)
              establishes (assoc :establishes establishes)
              sha         (assoc :sha sha)
              claim       (assoc :claim claim)
              evidence-by (assoc :evidence-by evidence-by))})

(defn- ports
  ([cards] (ports cards #{}))
  ([cards evidence]
   {:get-entry        (fn [id] (get cards id))
    :evidence-entries (fn [c s]
                        (for [[c' s'] evidence :when (and (= c c') (= s s'))]
                          {:tags [(str "check:" c') (str "sha:" s')]}))}))

(def ^:private signer (delay (identity/->signer (ed/generate-keypair))))

(defn- sign
  "A server-signed card record for `tag` on card `card-id` written by `writer`."
  ([card-id tag writer] (attest/sign-slot card-id tag {:writer writer}))
  ([card-id tag writer extra] (attest/sign-slot card-id tag (merge {:writer writer} extra))))

(defn- with-store
  "Run `f` over a stub store seeded with `entries`, guards `on?`."
  [on? entries f]
  (ms/with-stub-store
    (fn []
      (let [store (ms/install! (ms/->stub entries))]
        (binding [triple/*enabled?* on?
                  seal/*signer* (constantly @signer)]
          (f store))))))

(defn- stored [store id] (get (ms/entries store) id))
(defn- status-of [store id] (get-in (stored store id) [:content :status]))
(defn- claim-of [store id] (get-in (stored store id) [:content :claim]))

(def ^:private held {:owner "coordinator:holder" :since "t0"})

;; -----------------------------------------------------------------------------
;; N3: the withdrawal is wired, the spawn claim is gated (ruling 7a, 7b)
;; -----------------------------------------------------------------------------

(deftest a-spawn-claim-refused-by-the-guard-refuses-the-spawn
  (with-redefs [events/dispatch-claim! (fn [_] {:error :kanban/triple-refused
                                                :message "Card c cannot be taken into doing or claimed: requires not met"})]
    (is (re-find #"requires not met"
                 (str (spawn/kanban-claim-refusal {:kanban_task_id "c" :parent "coordinator:1"}))))))

(deftest a-required-card-reopened-withdraws-the-held-dependent
  (let [dep   (card "dep" "done" :establishes ["a"] :sha "s1" :tags ["evidence:a@s1"]
                    :evidence-by {"evidence:a@s1" (sign "dep" "evidence:a@s1" "reviewer:1")})
        held* (card "h" "doing" :requires ["dep"] :claim held)
        idle  (card "t" "todo" :requires ["dep"])]
    (testing "on: reopening the required card strips the claim and moves the dependent to todo"
      (with-store true [dep held* idle]
        (fn [store]
          (with-redefs [log/warn (fn [& args] (throw (ex-info "spurious WARN" {:args args})))]
            (is (nil? (:error (events/dispatch-move! {:task-id "dep" :new-status "review"})))
                "a no-op re-check of the unheld dependent 't' is ok, not write-failed (F4)"))
          (is (= "todo" (status-of store "h")))
          (is (nil? (claim-of store "h")))
          (is (= "todo" (status-of store "t")) "a card nobody holds is left alone"))))
    (testing "off: nothing is withdrawn"
      (with-store false [dep held* idle]
        (fn [store]
          (is (nil? (:error (events/dispatch-move! {:task-id "dep" :new-status "review"}))))
          (is (= "doing" (status-of store "h")))
          (is (= held (claim-of store "h"))))))))

(deftest a-requirement-added-to-a-held-card-withdraws-it
  (let [open (card "o" "review")
        h    (card "h" "doing" :claim held)]
    (with-store true [open h]
      (fn [store]
        (is (nil? (:error (events/dispatch-edit! {:task-id "h" :requires ["o"]}))))
        (is (= ["o"] (get-in (stored store "h") [:content :requires])))
        (is (= "todo" (status-of store "h")))
        (is (nil? (claim-of store "h")))))))

;; -----------------------------------------------------------------------------
;; Locks: each a refusal with a reason, and an edit path out
;; -----------------------------------------------------------------------------

(deftest an-unmet-requirement-names-why
  (let [ps (ports {"open" (card "open" "review")
                   "bare" (card "bare" "done" :establishes ["a"] :sha "s1")})]
    (is (= [{:card "gone" :reason :missing}
            {:card "open" :reason :open}
            {:card "bare" :reason :no-evidence}
            {:check "k" :sha nil :level :tested :reason :no-sha}
            {:check "k" :sha "s" :level :tested :reason :not-established}]
           (:unmet (triple/requires-state {:requires ["gone" "open" "bare" {:check "k"} {:check "k" :sha "s"}]} ps))))
    (binding [triple/*enabled?* true]
      (let [e   (card "x" "todo" :requires ["gone"])
            ev  [:kanban/move {:task-id "x" :new-status "doing"}]
            ctx (triple/ctx-for e ev ps)
            fx  (events/move-fx {:kanban/entry e :kanban/project-id "p" :kanban/claim-ctx {} :kanban/triple-ctx ctx} ev)]
        (is (re-find #"gone.*does not exist" (get-in fx [:kanban/triple-refused :message])))
        (is (re-find #"requires=" (get-in fx [:kanban/triple-refused :message])) "the refusal names the edit path")))))

(deftest declarations-that-can-never-be-met-are-refused
  (let [ps (ports {"a" (card "a" "todo" :requires ["b"])
                   "b" (card "b" "todo" :requires ["c"])
                   "c" (card "c" "todo")})]
    (binding [triple/*enabled?* true]
      (testing "a requires cycle"
        (let [r (decl/declaration-refusal "c" {:requires ["a"]} ps)]
          (is (= :declaration (:rule r)))
          (is (= [{:reason :cycle :card "a" :path ["c" "a" "b" "c"]}] (:problems r)))))
      (testing "a card that requires itself"
        (is (= [{:reason :cycle :card "c" :path ["c" "c"]}]
               (:problems (decl/declaration-refusal "c" {:requires ["c"]} ps)))))
      (testing "a required card that does not exist"
        (is (= [{:reason :missing :card "gone"}]
               (:problems (decl/declaration-refusal "n" {:requires ["gone"]} ps)))))
      (testing "an unestablishable check"
        (is (= [{:reason :unestablishable :check "p" :level :stale}]
               (:problems (decl/declaration-refusal "n" {:establishes [{:check "p" :level "stale"}]} ps))))
        (is (= [{:reason :unestablishable :check "k" :level :nonsense}]
               (:problems (decl/declaration-refusal "n" {:requires [{:check "k" :sha "s" :level "nonsense"}]} ps))))
        (is (= [{:reason :no-sha :check "k"}]
               (:problems (decl/declaration-refusal "n" {:requires [{:check "k"}]} ps)))))
      (testing "a sound declaration passes"
        (is (nil? (decl/declaration-refusal "n" {:requires ["c" {:check "k" :sha "s"}]
                                                   :establishes ["a" {:check "p" :level "proven"}]} ps)))))
    (binding [triple/*enabled?* false]
      (is (nil? (decl/declaration-refusal "c" {:requires ["a"]} ps)) "off, nothing is refused"))
    (binding [triple/*enabled?* true]
      (testing "create runs the declaration check"
        (is (= :declaration (:rule (mk/create-triple-refusal {:requires ["gone"]} {:status "todo"} ps))))))))

(deftest a-locked-card-is-unlocked-by-editing-its-requires
  (let [x (card "x" "todo" :requires ["gone"])]
    (with-store true [x]
      (fn [store]
        (is (= :kanban/triple-refused (:error (events/dispatch-move! {:task-id "x" :new-status "doing"}))))
        (is (nil? (:error (events/dispatch-edit! {:task-id "x" :requires []
                                                  :_caller_id "reviewer:9"}))))
        (is (nil? (get-in (stored store "x") [:content :requires])))
        (is (nil? (:error (events/dispatch-move! {:task-id "x" :new-status "doing"}))))
        (is (= "doing" (status-of store "x")))))))

(deftest a-triple-edit-is-audited-with-old-and-new-values
  (let [x (card "x" "todo" :requires ["gone"])]
    (with-store true [x]
      (fn [store]
        (let [res (events/dispatch-edit! {:task-id "x" :requires [] :_caller_id "reviewer:9"})
              tr  (get-in res [:ok :kanban/temporal-record :data])]
          (is (= :kanban-edit (get-in res [:ok :kanban/temporal-record :op])))
          (is (= ["gone"] (:old-requires tr)))
          (is (nil? (:new-requires tr)))
          (is (= "todo" (status-of store "x")))))))
  (testing "an establishes edit is audited too"
    (let [x (card "x" "todo")]
      (with-store true [x]
        (fn [_]
          (let [tr (get-in (events/dispatch-edit! {:task-id "x" :establishes ["a"]
                                                   :_caller_id "reviewer:9"})
                           [:ok :kanban/temporal-record :data])]
            (is (= ["a"] (:new-establishes tr)))
            (is (nil? (:old-establishes tr)))))))))

(deftest only-the-operator-or-creator-removes-or-weakens-establishes
  (let [est [{:check "a" :kind nil :level :tested}]]
    (doseq [status ["todo" "doing" "review"]]
      (testing (str "in " status ": nobody but the operator or the creator removes a check")
        (let [x (card "x" status :establishes est :claim held :sha "s1")]
          (with-store true [x]
            (fn [store]
              (doseq [who ["coordinator:holder" "reviewer:9"]]
                (let [res (events/dispatch-edit! {:task-id "x" :establishes [] :_caller_id who})]
                  (is (= :kanban/triple-refused (:error res)) (str "by " who))
                  (is (= :establishes-weakened (:rule res)))
                  (is (= est (get-in (stored store "x") [:content :establishes])) "nothing written")))
              (is (= :kanban/triple-refused
                     (:error (events/dispatch-edit! {:task-id "x" :establishes []
                                                     :_caller_id "coordinator:holder"
                                                     :steal-claim? true})))
                  "and steal_claim no longer bypasses it"))))))
    (testing "weakening the level or changing the kind is refused too"
      (binding [triple/*enabled?* true]
        (let [x (card "x" "review" :establishes [{:check "a" :level "proven"}] :claim held)]
          (is (some? (decl/weaken-refusal x {:task-id "x"}
                                          {:establishes [{:check "a" :level "tested"}]}))
              "proven -> tested is a weakening")
          (is (some? (decl/weaken-refusal x {:task-id "x"}
                                          {:establishes [{:check "a" :kind :verdict :level "proven"}]}))
              "a changed kind is a weakening")
          (is (nil? (decl/weaken-refusal x {:task-id "x"}
                                         {:establishes [{:check "a" :level "proven"}]}))))))))

(deftest a-status-move-with-a-triple-edit-is-judged-as-written
  (testing "new_status=done with establishes=[review] does not close a card it makes unmet (F3)"
    (let [x (card "x" "review" :sha "s1")]
      (with-store true [x]
        (fn [store]
          (let [res (update/dispatch-update! {:task-id "x" :new-status "done"
                                              :establishes ["review"] :_caller_id "reviewer:9"})]
            (is (= :kanban/triple-refused (:error res)))
            (is (= :establishes-evidence (:rule res)))
            (is (= "review" (status-of store "x")) "nothing written"))))))
  (testing "new_status=doing requires=[open] is refused as written, not taken then withdrawn"
    (let [x (card "x" "todo")
          o (card "o" "review")]
      (with-store true [x o]
        (fn [store]
          (let [res (update/dispatch-update! {:task-id "x" :new-status "doing" :requires ["o"]
                                              :_caller_id "coordinator:holder" :owner "coordinator:holder"})]
            (is (= :kanban/triple-refused (:error res)))
            (is (= :requires-met (:rule res)))
            (is (= "todo" (status-of store "x")))
            (is (nil? (claim-of store "x"))))))))
  (testing "new_status=doing requires=[] on a locked card is allowed: it unlocks it as written"
    (let [x (card "x" "todo" :requires ["gone"])]
      (with-store true [x]
        (fn [store]
          (is (nil? (:error (update/dispatch-update! {:task-id "x" :new-status "doing" :requires []
                                                      :_caller_id "coordinator:holder"
                                                      :owner "coordinator:holder"}))))
          (is (= "doing" (status-of store "x"))))))))

(deftest deleting-fails-closed-when-the-dependents-scan-fails-or-truncates
  (let [dep (card "dep" "done")]
    (testing "a scan that errors refuses the delete"
      (with-store true [dep]
        (fn [store]
          (with-redefs [rc/*board* (constantly nil)]
            (let [res (mk/handle-mem-kanban-delete {:task_id "dep"})]
              (is (:isError res))
              (is (re-find #"scan-failed" (str (:text res))))
              (is (some? (stored store "dep"))))))))
    (testing "a truncated scan refuses the delete"
      (with-store true [dep]
        (fn [store]
          (with-redefs [rc/*board* (constantly (vec (repeat rc/board-limit {:id "x" :tags [] :content {}})))]
            (let [res (mk/handle-mem-kanban-delete {:task_id "dep"})]
              (is (:isError res))
              (is (re-find #"truncated" (str (:text res))))
              (is (some? (stored store "dep"))))))))
    (testing "a missing card answers not-found without scanning the board"
      (with-store true [dep]
        (fn [_]
          (let [scanned (atom false)]
            (with-redefs [rc/*board* (fn [] (reset! scanned true) [])]
              (let [res (mk/handle-mem-kanban-delete {:task_id "nope"})]
                (is (:isError res))
                (is (re-find #"not found" (str (:text res))))
                (is (false? @scanned) "existence is checked before the scan (F5)")))))))))

(deftest a-triple-refusal-keeps-its-structured-reasons-through-the-result
  (let [res (#'events/result-from-fx {:kanban/triple-refused
                                      {:refused true :rule :declaration :task-id "x" :path :declare
                                       :problems [{:reason :missing :card "gone"}] :message "m"}} "x")]
    (is (= :kanban/triple-refused (:error res)))
    (is (= :declaration (:rule res)))
    (is (= [{:reason :missing :card "gone"}] (:problems res)) "N2: problems survive result-from-fx"))
  (let [res (#'events/result-from-fx {:kanban/triple-refused
                                      {:refused true :rule :establishes-evidence :task-id "x" :path :move
                                       :missing ["a"] :basis "s1" :self-attested ["evidence:a@s1"]
                                       :message "m"}} "x")]
    (is (= ["evidence:a@s1"] (:self-attested res)) "N2: self-attested survives result-from-fx"))
  (is (m/validate ks/TripleRefused
                  {:kanban/triple-refused {:refused true :rule :declaration :task-id "x"
                                           :path :declare :problems [] :message "m"}})
      "N1: TripleRefused accepts :rule :declaration"))



(deftest an-edit-that-would-lock-is-refused
  (let [a (card "a" "todo" :requires ["b"])
        b (card "b" "todo")]
    (with-store true [a b]
      (fn [store]
        (let [res (events/dispatch-edit! {:task-id "b" :requires ["a"]})]
          (is (= :kanban/triple-refused (:error res)))
          (is (= :declaration (:rule res)))
          (is (nil? (get-in (stored store "b") [:content :requires])) "nothing written"))
        (is (= :kanban/triple-refused
               (:error (update/dispatch-update! {:task-id "b" :new-status "review"
                                                 :establishes [{:check "p" :level "unproven"}]}))))))))

(deftest the-triple-fields-are-not-edited-while-off
  (with-store false [(card "x" "todo")]
    (fn [store]
      (let [res (events/dispatch-edit! {:task-id "x" :requires ["y"]})]
        (is (= :kanban/triple-off (:error res)))
        (is (nil? (get-in (stored store "x") [:content :requires])))))))

(deftest deleting-a-card-open-cards-require-is-refused
  (let [dep (card "dep" "done")
        d1  (card "d1" "todo" :requires ["dep"])]
    (with-store true [dep d1]
      (fn [store]
        (let [res (mk/handle-mem-kanban-delete {:task_id "dep"})]
          (is (:isError res))
          (is (re-find #"d1" (str (:text res))))
          (is (some? (stored store "dep"))))))
    (with-store false [dep d1]
      (fn [store]
        (mk/handle-mem-kanban-delete {:task_id "dep"})
        (is (nil? (stored store "dep")) "off, delete is unchanged")))))

;; -----------------------------------------------------------------------------
;; N2: evidence the claimant wrote is no evidence
;; -----------------------------------------------------------------------------

(clojure.test/use-fixtures :each
  (fn [f]
    (binding [seal/*signer* (constantly @signer)]
      (with-redefs [provenance/verified-writer (constantly {:writer "reviewer:9" :verified? true})]
        (f)))))

(deftest evidence-counts-only-when-someone-other-than-the-claimant-wrote-it
  (let [est    [{:check "a" :kind nil :level :tested}]
        judge  (fn [e] (:evidence (triple/card-evidence e "s1" (ports {}))))]
    (is (= :none (judge (card "x" "review" :establishes est :claim held :tags ["evidence:a@s1"])))
        "a tag with no writer on record is no evidence")
    (is (= :none (judge (card "x" "review" :establishes est :claim held :tags ["evidence:a@s1"]
                              :evidence-by {"evidence:a@s1" "coordinator:holder"})))
        "the claimant's own tag is no evidence")
    (is (= :all (judge (card "x" "review" :establishes est :claim held :tags ["evidence:a@s1"]
                             :evidence-by {"evidence:a@s1" (sign "x" "evidence:a@s1" "reviewer:9")}))))
    (is (= :all (:evidence (triple/card-evidence (card "x" "review" :establishes est :claim held)
                                                 "s1" (ports {} #{["a" "s1"]}))))
        "an evidence memory (the run spine) counts"))
  (testing "the writer is the caller the transport stamped, never agent_id (F1)"
    (binding [triple/*enabled?* true]
      (let [e    (card "x" "review" :establishes [{:check "review" :kind :verdict}] :sha "s1" :claim held)
            run  (fn [ev]
                   (update/update-fx {:kanban/entry e :kanban/project-id "p" :kanban/claim-ctx {}
                                      :kanban/triple-ctx (triple/ctx-for e ev (ports {}))} ev))]
        (testing "a spoofed agent_id cannot attest: the stamped caller is the holder"
          (let [fx (run [:kanban/update {:task-id "x" :new-status "done"
                                         :add-tags ["verdict:pass@s1"]
                                         :_caller_id "coordinator:holder"
                                         :agent-id "reviewer:9" :owner "coordinator:holder"}])]
            (is (= :establishes-evidence (get-in fx [:kanban/triple-refused :rule])))
            (is (= ["verdict:pass@s1"] (get-in fx [:kanban/triple-refused :self-attested])))))
        (testing "a bare-role coordinator agent-id still matches its session holder"
          (let [fx (run [:kanban/update {:task-id "x" :new-status "done"
                                         :add-tags ["verdict:pass@s1"]
                                         :_caller_id "coordinator:holder"
                                         :agent-id "coordinator"}])]
            (is (= :establishes-evidence (get-in fx [:kanban/triple-refused :rule])))))
        (testing "a write with no caller on record attests nothing"
          (let [fx (run [:kanban/update {:task-id "x" :new-status "done"
                                         :add-tags ["verdict:pass@s1"]
                                         :agent-id "reviewer:9"}])]
            (is (= :establishes-evidence (get-in fx [:kanban/triple-refused :rule])))
            (is (= ["verdict:pass@s1"] (get-in fx [:kanban/triple-refused :self-attested])))))
        (testing "a caller who is someone else closes the card and is recorded"
          (let [fx (req/with-request-context {:identity {:verified? true :caller-id "coordinator:9"
                                                            :session-role :coordinator}}
                     (run [:kanban/update {:task-id "x" :new-status "done"
                                           :add-tags ["verdict:pass@s1"]
                                           :_caller_id "coordinator:9"}]))]
            (is (nil? (:kanban/triple-refused fx)))
            (is (= {"verdict:pass@s1" {:writer "coordinator:9"}}
                   (attest/evidence-writers (get-in fx [:kanban/facade-update :payload :content]) "x"))))))))
  (testing "a ling the holder spawned is the claimant's lineage and attests nothing (F1)"
    (binding [triple/*enabled?* true]
      (with-redefs [attest/slave-row (fn [id]
                                       (when (= "ling-worker" id)
                                         {:slave/id "ling-worker" :slave/kanban-task-id "x"
                                          :slave/parent "coordinator:holder"
                                          :slave/spawned-by "coordinator:holder"}))]
        (let [e  (card "x" "review" :establishes [{:check "review" :kind :verdict}] :sha "s1" :claim held)
              ev [:kanban/update {:task-id "x" :new-status "done" :add-tags ["verdict:pass@s1"]
                                  :_caller_id "ling-worker" :agent-id "ling-worker"}]
              fx (update/update-fx {:kanban/entry e :kanban/project-id "p" :kanban/claim-ctx {}
                                    :kanban/triple-ctx (triple/ctx-for e ev (ports {}))} ev)]
          (is (= :establishes-evidence (get-in fx [:kanban/triple-refused :rule])))
          (is (= ["verdict:pass@s1"] (get-in fx [:kanban/triple-refused :self-attested])))))))
  (testing "off, no writer is recorded"
    (binding [triple/*enabled?* false]
      (let [e  (card "x" "review")
            ev [:kanban/edit {:task-id "x" :add-tags ["verdict:pass@s1"] :_caller_id "reviewer:9"}]
            fx (events/edit-fx {:kanban/entry e
                                :kanban/triple-ctx (triple/ctx-for e ev (ports {}))} ev)]
        (is (nil? (get-in fx [:kanban/facade-update :payload :content :evidence-by])))))))

(deftest a-caller-id-param-cannot-beat-a-verified-caller
  ;; R1: _caller_id is a tool argument; a verified request identity or the
  ;; request context's caller wins over it.
  (let [e   (card "x" "review" :establishes [{:check "review" :kind :verdict}] :sha "s1" :claim held)
        run (fn [ev]
              (binding [triple/*enabled?* true]
                (update/update-fx {:kanban/entry e :kanban/project-id "p" :kanban/claim-ctx {}
                                   :kanban/triple-ctx (triple/ctx-for e ev (ports {}))} ev)))]
    (testing "a verified holder cannot be spoofed away by a _caller_id param"
      (req/with-request-context {:caller-id "coordinator:holder"
                                 :identity {:verified? true :caller-id "coordinator:holder"}}
        (let [fx (run [:kanban/update {:task-id "x" :new-status "done"
                                       :add-tags ["verdict:pass@s1"]
                                       :_caller_id "coordinator:9"}])]
          (is (= :establishes-evidence (get-in fx [:kanban/triple-refused :rule])))
          (is (= ["verdict:pass@s1"] (get-in fx [:kanban/triple-refused :self-attested])))
          (is (= "coordinator:holder" (triple/writer-of {:_caller_id "coordinator:9"}))))))
    (testing "a verified non-holder cannot be spoofed into attesting as the holder"
      (req/with-request-context {:caller-id "coordinator:9"
                                 :identity {:verified? true :caller-id "coordinator:9" :session-role :coordinator}}
        (let [fx (run [:kanban/update {:task-id "x" :new-status "done"
                                       :add-tags ["verdict:pass@s1"]
                                       :_caller_id "coordinator:holder"}])]
          (is (nil? (:kanban/triple-refused fx)))
          (is (= {"verdict:pass@s1" {:writer "coordinator:9"}}
                 (attest/evidence-writers (get-in fx [:kanban/facade-update :payload :content]) "x"))))))
    (testing "the request context caller beats the param too (unverified context)"
      (req/with-request-context {:caller-id "coordinator:holder"}
        (let [fx (run [:kanban/update {:task-id "x" :new-status "done"
                                       :add-tags ["verdict:pass@s1"]
                                       :_caller_id "coordinator:9"}])]
          (is (= :establishes-evidence (get-in fx [:kanban/triple-refused :rule]))))))
    (testing "weaken-refusal: a claimant's _caller_id cannot hide behind a verified identity"
      (binding [triple/*enabled?* true]
        (let [x (card "x" "review" :establishes ["a"] :claim held)]
          (req/with-request-context {:caller-id "coordinator:holder"
                                     :identity {:verified? true :caller-id "coordinator:holder"}}
            (is (= :establishes-weakened
                   (:rule (decl/weaken-refusal x {:task-id "x" :_caller_id "coordinator:9"}
                                               {:establishes []}))))
            (is (= "coordinator:holder"
                   (triple/writer-of {:_caller_id "coordinator:9"})))))))))

(deftest a-lings-recorded-lineage-still-refuses-done-after-it-is-unregistered
  ;; R2: the lineage is recorded at write time; the judge reads the record, so
  ;; removing the registry row after the write changes nothing.
  (binding [triple/*enabled?* true]
    (let [row   (atom {:slave/id "ling-worker" :slave/kanban-task-id "x"
                       :slave/parent "coordinator:holder"
                       :slave/spawned-by "coordinator:holder"})
          e     (card "x" "review" :establishes [{:check "review" :kind :verdict}] :sha "s1" :claim held)
          write (fn [ev]
                  (req/with-request-context {:identity {:caller-id "ling-worker" :verified? true}}
                    (update/update-fx {:kanban/entry e :kanban/project-id "p" :kanban/claim-ctx {}
                                       :kanban/triple-ctx (triple/ctx-for e ev (ports {}))} ev)))]
      (with-redefs [attest/slave-row (fn [id] (when (= "ling-worker" id) @row))]
        (testing "a ling writes the verdict tag: the lineage is recorded, the tag counts for nothing"
          (let [fx    (write [:kanban/update {:task-id "x" :new-status "review"
                                              :add-tags ["verdict:pass@s1"]
                                              :_caller_id "ling-worker" :agent-id "ling-worker"}])
                by    (attest/evidence-writers (get-in fx [:kanban/facade-update :payload :content]) "x")]
            (is (= {"verdict:pass@s1" {:writer "ling-worker" :ancestors ["coordinator:holder"]
                                       :cards ["x"]}}
                   by))))
        (testing "a spawned writer with no registry row at write time adds no record"
          (reset! row nil)
          (let [fx (write [:kanban/update {:task-id "x" :new-status "review"
                                           :add-tags ["verdict:pass@s1"]
                                           :_caller_id "ling-worker"}])]
            (is (empty? (attest/evidence-writers (get-in fx [:kanban/facade-update :payload :content]) "x"))))))
      (testing "after the registry row is gone, the recorded lineage still refuses done"
        (reset! row nil)
        (with-redefs [attest/slave-row (fn [_] nil)]
          (let [written (card "x" "review" :establishes [{:check "review" :kind :verdict}] :sha "s1"
                              :claim held :tags ["verdict:pass@s1"]
                              :evidence-by {"verdict:pass@s1"
                                            (sign "x" "verdict:pass@s1" "ling-worker"
                                                  {:ancestors ["coordinator:holder"]
                                                   :cards ["x"]})})
                ev      [:kanban/move {:task-id "x" :new-status "done"}]
                fx      (events/move-fx {:kanban/entry written :kanban/project-id "p" :kanban/claim-ctx {}
                                         :kanban/triple-ctx (triple/ctx-for written ev (ports {}))} ev)]
            (is (= :establishes-evidence (get-in fx [:kanban/triple-refused :rule])))
            (is (= ["verdict:pass@s1"] (get-in fx [:kanban/triple-refused :self-attested]))))))
      (testing "a record bound to the card is refused on another card (no nil card matches)"
        (is (false? (policy/permits? {:act :attest-close
                                      :record {:writer "ling-other" :cards ["x"]}
                                      :holders [{:id "coordinator:holder"}]
                                      :card-id "x"})))))))

;; -----------------------------------------------------------------------------
;; The done path hive-knowledge takes, and the update sha (M3b)
;; -----------------------------------------------------------------------------

(deftest the-hive-knowledge-done-path-is-guarded
  ;; hive-knowledge history/move-to-done-with-history! moves through
  ;; hive-spi.kanban.registry/transition!, which is CoreKanban here.
  (let [x (card "x" "review" :establishes ["a"] :sha "s1")]
    (with-store true [x]
      (fn [store]
        (is (= :kanban/triple-refused
               (get-in (kanban/transition! (kport/->CoreKanban) {:task-id "x" :new-status "done"}) [:err :error])))
        (is (= "review" (status-of store "x")))))))

(deftest update-judges-a-done-move-on-the-sha-it-names
  (let [e (card "x" "review" :establishes ["a"] :tags ["evidence:a@s7"]
                :evidence-by {"evidence:a@s7" (sign "x" "evidence:a@s7" "reviewer:9")})]
    (binding [triple/*enabled?* true]
      (let [ev [:kanban/update {:task-id "x" :new-status "done" :title "t2" :sha "s7"}]
            fx (update/update-fx {:kanban/entry e :kanban/project-id "p" :kanban/claim-ctx {}
                                  :kanban/triple-ctx (triple/ctx-for e ev (ports {}))} ev)]
        (is (= "s7" (get-in fx [:kanban/facade-update :payload :content :closed-sha])))))))

(deftest off-the-two-arity-context-builds-no-ports
  (binding [triple/*enabled?* false]
    (with-redefs [triple/default-ports (fn [] (throw (ex-info "ports built" {})))]
      (is (= triple/off-ctx (triple/ctx-for (card "x" "todo") [:kanban/move {:new-status "done"}]))))))
