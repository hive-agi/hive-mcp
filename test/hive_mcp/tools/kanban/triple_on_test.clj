(ns hive-mcp.tools.kanban.triple-on-test
  "What the card-triple guards must do before they are switched on (card
   20261210141039-6b6414ec, ruling 20261219140226-1a2c6438 item 7): the
   withdrawal is wired (N3), a claim made by agent spawn is gated, evidence
   a claimant wrote counts for nothing (N2), each lock is a refusal with a
   reason and has an edit path, and the hive-knowledge done path is guarded."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.test.stub.memory-store :as ms]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.port :as kport]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.kanban.update :as update]
            [hive-mcp.tools.memory-kanban :as mk]
            [hive-spi.kanban :as kanban]
            [hive-mcp.tools.kanban.triple-decl :as decl]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(defn- with-store
  "Run `f` over a stub store seeded with `entries`, guards `on?`."
  [on? entries f]
  (ms/with-stub-store
    (fn []
      (let [store (ms/install! (ms/->stub entries))]
        (binding [triple/*enabled?* on?]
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
                    :evidence-by {"evidence:a@s1" "reviewer:1"})
        held* (card "h" "doing" :requires ["dep"] :claim held)
        idle  (card "t" "todo" :requires ["dep"])]
    (testing "on: reopening the required card strips the claim and moves the dependent to todo"
      (with-store true [dep held* idle]
        (fn [store]
          (is (nil? (:error (events/dispatch-move! {:task-id "dep" :new-status "review"}))))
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
        (is (nil? (:error (events/dispatch-edit! {:task-id "x" :requires []}))))
        (is (nil? (get-in (stored store "x") [:content :requires])))
        (is (nil? (:error (events/dispatch-move! {:task-id "x" :new-status "doing"}))))
        (is (= "doing" (status-of store "x")))))))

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

(deftest evidence-counts-only-when-someone-other-than-the-claimant-wrote-it
  (let [est    [{:check "a" :kind nil :level :tested}]
        judge  (fn [e] (:evidence (triple/card-evidence e "s1" (ports {}))))]
    (is (= :none (judge (card "x" "review" :establishes est :claim held :tags ["evidence:a@s1"])))
        "a tag with no writer on record is no evidence")
    (is (= :none (judge (card "x" "review" :establishes est :claim held :tags ["evidence:a@s1"]
                              :evidence-by {"evidence:a@s1" "coordinator:holder"})))
        "the claimant's own tag is no evidence")
    (is (= :all (judge (card "x" "review" :establishes est :claim held :tags ["evidence:a@s1"]
                             :evidence-by {"evidence:a@s1" "reviewer:9"}))))
    (is (= :all (:evidence (triple/card-evidence (card "x" "review" :establishes est :claim held)
                                                 "s1" (ports {} #{["a" "s1"]}))))
        "an evidence memory (the run spine) counts"))
  (testing "a claimant closing with its own verdict tag in one call is refused, naming why"
    (binding [triple/*enabled?* true]
      (let [e   (card "x" "review" :establishes [{:check "review" :kind :verdict}] :sha "s1" :claim held)
            ev  [:kanban/update {:task-id "x" :new-status "done" :add-tags ["verdict:pass@s1"]
                                 :owner "coordinator:holder"}]
            fx  (update/update-fx {:kanban/entry e :kanban/project-id "p" :kanban/claim-ctx {}
                                   :kanban/triple-ctx (triple/ctx-for e ev (ports {}))} ev)]
        (is (= :establishes-evidence (get-in fx [:kanban/triple-refused :rule])))
        (is (= ["verdict:pass@s1"] (get-in fx [:kanban/triple-refused :self-attested]))))
      (let [e   (card "x" "review" :establishes [{:check "review" :kind :verdict}] :sha "s1" :claim held)
            ev  [:kanban/update {:task-id "x" :new-status "done" :add-tags ["verdict:pass@s1"]
                                 :owner "reviewer:9"}]
            fx  (update/update-fx {:kanban/entry e :kanban/project-id "p" :kanban/claim-ctx {}
                                   :kanban/triple-ctx (triple/ctx-for e ev (ports {}))} ev)]
        (is (nil? (:kanban/triple-refused fx)) "a reviewer's verdict closes the card")
        (is (= {"verdict:pass@s1" "reviewer:9"}
               (get-in fx [:kanban/facade-update :payload :content :evidence-by]))
            "the writer is recorded in the same commit"))))
  (testing "off, no writer is recorded"
    (binding [triple/*enabled?* false]
      (let [e  (card "x" "review")
            ev [:kanban/edit {:task-id "x" :add-tags ["verdict:pass@s1"] :agent-id "reviewer:9"}]]
        (is (nil? (get-in (events/edit-fx {:kanban/entry e :kanban/triple-ctx (triple/ctx-for e ev (ports {}))} ev)
                          [:kanban/facade-update :payload :content :evidence-by])))))))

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
  (let [e (card "x" "review" :establishes ["a"] :tags ["evidence:a@s7"] :evidence-by {"evidence:a@s7" "reviewer:9"})]
    (binding [triple/*enabled?* true]
      (let [ev [:kanban/update {:task-id "x" :new-status "done" :title "t2" :sha "s7"}]
            fx (update/update-fx {:kanban/entry e :kanban/project-id "p" :kanban/claim-ctx {}
                                  :kanban/triple-ctx (triple/ctx-for e ev (ports {}))} ev)]
        (is (= "s7" (get-in fx [:kanban/facade-update :payload :content :closed-sha])))))))

(deftest off-the-two-arity-context-builds-no-ports
  (binding [triple/*enabled?* false]
    (with-redefs [triple/default-ports (fn [] (throw (ex-info "ports built" {})))]
      (is (= triple/off-ctx (triple/ctx-for (card "x" "todo") [:kanban/move {:new-status "done"}]))))))
