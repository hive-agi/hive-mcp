(ns hive-mcp.tools.kanban.phase-agents-test
  "Per-phase agent profiles on a kanban card: the :phase-agents schema
   (shape, not names), the pure read helper, the move/edit boundary that
   accepts or refuses one, and the rendered card brief.

   Design (coordinator directive 2026-12-16): phases are OPEN keywords; a
   phase value is an inline profile or a {:profile/ref x} reference; the
   read helper is pure; no spawn behaviour here."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :as golden]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-mcp.tools.kanban.card-brief :as cb]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.phase-agents :as pa]
            [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.kanban.port :as port]
            [hive-mcp.tools.kanban.update :as kanban-update]
            [hive-mcp.tools.kanban.events :as kanban-events]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; =============================================================================
;; Generators — a valid phase-agents value, and the shapes that must be refused
;; =============================================================================

(def gen-scalar
  (gen/elements [:anthropic :openai :opus :sonnet :high :low :builder "deepseek"
                 "opus" "x" 'sym]))

(def gen-inline
  (gen/fmap (fn [m] (if (empty? m) {:provider :anthropic} m))
            (gen/map (gen/elements [:provider :model :effort :role])
                     gen-scalar
                     {:max-elements 4})))

(def gen-ref
  (gen/fmap (fn [x] {:profile/ref x})
            (gen/elements [:card-reviewer :impl "20261216120000-abcdef12"])))

(def gen-profile (gen/one-of [gen-inline gen-ref]))

(def gen-phase-key
  (gen/elements [:plan :implement :review :deploy :custom-step]))

(def gen-phase-agents
  (gen/fmap (fn [m] (if (empty? m) {:plan {:provider :anthropic}} m))
            (gen/map gen-phase-key gen-profile {:max-elements 4})))

;; =============================================================================
;; 1. Schema: round-trip and idempotence (property)
;; =============================================================================

(defspec a-valid-phase-agents-value-round-trips 200
  (prop/for-all [v gen-phase-agents]
    (and (pa/valid? v)
         (= v (pa/normalize v))           ; keyword keys are already normalised
         (= v (pa/shape v))               ; shape is the normalised value
         (= (pa/normalize (pa/normalize v)) (pa/normalize v))  ; idempotent
         (nil? (pa/explain v)))))

(defspec a-json-round-tripped-phase-agents-reads-the-same 200
  (prop/for-all [v gen-phase-agents]
    (let [stringified (into {}
                            (map (fn [[k spec]]
                                   [(name k)
                                    (into {} (map (fn [[pk pv]]
                                                    [(if (keyword? pk)
                                                       (subs (str pk) 1)
                                                       pk)
                                                     pv])
                                                  spec))]))
                            v)]
      (and (pa/valid? stringified)
           (= v (pa/shape stringified))
           (= v (pa/declared {:content {:phase-agents stringified}}))))))

;; =============================================================================
;; 2. Schema: what is refused (shape, not names)
;; =============================================================================

(deftest open-phase-names-are-accepted
  (testing "any keyword is a phase — the DSL owns the step vocabulary"
    (is (pa/valid? {:plan {:provider :anthropic}}))
    (is (pa/valid? {:custom-step {:model :opus}}))
    (is (pa/valid? {:a {:role :builder} :b {:profile/ref :x}}))
    (is (= [] (pa/phases {:review {} :plan {:provider :x} :deploy {:profile/ref :r}}))
        "an empty profile invalidates the whole field: shape-validated, all or nothing")
    (is (= [:deploy :plan] (pa/phases {:plan {:provider :x} :deploy {:profile/ref :r}})))
    (is (= [:a :b] (pa/phases {:b {:profile/ref :x} :a {:role :builder}}))
        "phases sorted by name")))

(deftest a-malformed-phase-agents-is-refused
  (doseq [[label v] [["not a map" [:plan {:provider :x}]]
                     ["empty map" {}]
                     ["nil" nil]
                     ["string" "plan"]
                     ["an empty profile" {:plan {}}]
                     ["an unknown profile key" {:plan {:bogus 1}}]
                     ["inline and ref together" {:plan {:profile/ref :x :provider :y}}]
                     ["a ref with more keys" {:plan {:profile/ref :x :role :r}}]
                     ["a blank profile value" {:plan {:provider "  "}}]
                     ["a non-scalar profile value" {:plan {:provider 42}}]
                     ["a preset list of maps" {:plan {:presets [{:a 1}]}}]
                     ["a phase value that is a string" {:plan "anthropic"}]
                     ["a blank phase name" {"" {:provider :x}}]]]
    (is (not (pa/valid? v)) label)
    (is (some? (pa/explain v)) (str label " explains"))
    (is (nil? (pa/shape v)) (str label " shapes to nil"))))

(deftest a-profile-reference-is-read-as-a-reference
  (is (pa/profile-ref? {:profile/ref :card-reviewer}))
  (is (not (pa/profile-ref? {:provider :anthropic})))
  (is (= :card-reviewer (pa/ref-of {:profile/ref :card-reviewer})))
  (is (= "20261216120000-abcdef12" (pa/ref-of {:profile/ref "20261216120000-abcdef12"})))
  (is (nil? (pa/ref-of {:provider :anthropic}))))

;; =============================================================================
;; 3. The pure read helper — trifecta (golden + property + mutation)
;; =============================================================================

(defn run-agent-for [{:keys [card phase]}]
  (pa/agent-for card phase))

(deftrifecta agent-for-reads-a-phase
  hive-mcp.tools.kanban.phase-agents-test/run-agent-for
  {:golden-path "test/golden/kanban/phase-agents-agent-for.edn"
   :cases       {:inline-plan        {:card {:content {:phase-agents {:plan {:provider :anthropic :model :opus :effort :high}}}}
                                      :phase :plan}
                 :inline-from-field  {:card {:phase-agents {:plan {:model :opus}}}
                                      :phase :plan}
                 :ref-review         {:card {:content {:phase-agents {:review {:profile/ref :card-reviewer}}}}
                                      :phase :review}
                 :string-phase       {:card {:content {:phase-agents {:plan {:provider :anthropic}}}}
                                      :phase "plan"}
                 :undeclared-phase   {:card {:content {:phase-agents {:plan {:provider :anthropic}}}}
                                      :phase :review}
                 :no-phase-agents    {:card {:content {:title "x"}} :phase :plan}
                 :malformed-field    {:card {:content {:phase-agents {:plan {:bogus 1}}}} :phase :plan}
                 :nil-phase          {:card {:content {:phase-agents {:plan {:provider :x}}}}
                                      :phase nil}}
   :gen         (gen/let [pa-map gen-phase-agents
                          phase  gen-phase-key]
                  {:card {:content {:phase-agents pa-map}} :phase phase})
   :pred        (fn [r] (or (nil? r) (map? r)))
   :num-tests   100
   :mutations   [["always-nil"     (fn [_] nil)]
                 ["always-first"   (fn [{:keys [card]}] (first (vals (pa/declared card))))]
                 ["ignores-phase"  (fn [{:keys [card]}] (last (vals (pa/declared card))))]]})

(deftest agent-for-is-pure-and-total
  (testing "a card with no content, no field, a junk value: nil, never a throw"
    (doseq [card [nil {} "x" {:phase-agents nil} {:phase-agents {:plan {}}}
                  {:content "not-a-map"} {:content {:phase-agents []}}]]
      (is (nil? (pa/agent-for card :plan)) (pr-str card))))
  (testing "the answer is the declared spec, inline or ref, never resolved"
    (is (= {:profile/ref :x}
           (pa/agent-for {:content {:phase-agents {:plan {:profile/ref :x}}}} :plan)))
    (is (= {:provider :anthropic :model :opus :effort :high}
           (pa/agent-for {:content {:phase-agents {:plan {:provider :anthropic :model :opus :effort :high}}}}
                         :plan))
        "an inline profile answers as declared")))

;; =============================================================================
;; 4. The reset-context flag on a move — coercion and recording
;; =============================================================================

(deftest reset-context-is-coerced-from-a-boolean-or-its-spelling
  (is (true? (pred/coerce-flag true)))
  (is (false? (pred/coerce-flag false)))
  (is (true? (pred/coerce-flag "true")))
  (is (false? (pred/coerce-flag "False")))
  (is (nil? (pred/coerce-flag nil)))
  (doseq [bad [:yes 1 {} [] "maybe"]]
    (is (= :invalid (pred/coerce-flag bad)) (pr-str bad))))

(defn- move-content
  "The content a `:kanban/move` event writes, for an entry with CONTENT and
   the event payload PAYLOAD."
  [content payload]
  (let [fx (events/move-fx {:kanban/entry {:content content :tags []}
                            :kanban/project-id "p"}
                           [:kanban/move (merge {:task-id "t"} payload)])]
    (get-in fx [:kanban/facade-update :payload :content])))

(def ^:private stamped
  {:task-type "kanban" :status "doing" :reset-context true :reset-context-at "x"})

(deftest a-move-records-reset-context-on-the-card
  (testing "true records the flag and when; false records false, no stamp"
    (let [c (move-content {:task-type "kanban" :status "todo"} {:new-status "doing"
                                                              :reset-context true})]
      (is (true? (:reset-context c)))
      (is (string? (:reset-context-at c))))
    (let [c (move-content {:task-type "kanban" :status "todo"}
                          {:new-status "todo" :reset-context false})]
      (is (false? (:reset-context c)))
      (is (not (contains? c :reset-context-at))))))

(deftest an-internal-transition-keeps-the-reset-context-stamp
  (testing "a move with NO flag is an internal transition: the stamp survives"
    (doseq [status ["todo" "doing" "review" "done"]]
      (let [c (move-content stamped {:new-status status})]
        (is (true? (:reset-context c)) (str "kept on a move to " status))
        (is (= "x" (:reset-context-at c)) (str "stamp kept on a move to " status)))))
  (testing "the requires-check withdrawal goes through move-fx: stamp survives"
    (let [entry {:content stamped :tags ["kanban" "doing" "priority-medium" "scope:project:p"]}
          fx    (events/requires-check-fx
                 {:kanban/entry entry :kanban/project-id "p"
                  :kanban/triple-ctx {:enabled? true :requires-met false}}
                 [:kanban/requires-check {:task-id "t"}])
          c     (get-in fx [:kanban/facade-update :payload :content])]
      (is (= "todo" (:status c)) "the withdrawal moves the card")
      (is (true? (:reset-context c)) "the stamp written by a user move survives it")
      (is (= "x" (:reset-context-at c))))))

(deftest a-user-move-with-no-flag-clears-the-stamp
  (testing "dispatch-move! marks a user move with no flag to clear the stamp"
    (let [fx (events/move-fx {:kanban/entry {:content stamped :tags []}
                              :kanban/project-id "p"}
                             [:kanban/move {:task-id "t" :new-status "review"
                                            :clear-reset-context? true}])
          c  (get-in fx [:kanban/facade-update :payload :content])]
      (is (not (contains? c :reset-context)))
      (is (not (contains? c :reset-context-at)))
      (is (not (contains? c "reset-context")) "nor its JSON twin")))
  (testing "a user move WITH a flag keeps the flag, the stamp is not cleared"
    (let [c (move-content stamped {:new-status "review" :reset-context true
                                   :clear-reset-context? true})]
      (is (true? (:reset-context c)))
      (is (string? (:reset-context-at c))))))

(deftest the-port-transition-is-not-a-user-move
  (testing "port/transition! hands the move :internal? true, no flag"
    (let [seen (atom nil)]
      (with-redefs [kanban-events/dispatch-move!
                    (fn [p] (reset! seen p)
                      {:ok {:kanban/facade-update {:payload {:content {:task-type "kanban" :status "done"}
                                                            :tags ["kanban" "done"]}}}})]
        ;; the port implements hive-spi.kanban/IKanbanWrite: call the protocol
        ;; method the way a consumer does
        (.transition! (port/->CoreKanban) {:task-id "t" :new-status "done"}))
      (is (true? (:internal? @seen)) "the port's move is internal")
      (is (nil? (:reset-context @seen)) "and carries no flag")
      (is (false? (events/reset-context-clear? @seen nil))
          "so no clear signal is raised: the stamp survives")))
  (testing "a user move with no flag DOES raise the clear signal"
    (is (true? (events/reset-context-clear? {:task-id "t" :new-status "todo"} nil)))
    (is (false? (events/reset-context-clear? {:task-id "t" :new-status "todo"} true))
        "a move that sets the flag clears nothing")
    (is (false? (events/reset-context-clear? {:task-id "t" :new-status "todo" :internal? true} nil)))))

;; =============================================================================
;; 5. The create/update boundary accepts a valid :phase-agents and refuses a bad one
;; =============================================================================

(deftest create-validates-phase-agents
  (is (nil? (#'hive-mcp.tools.memory-kanban/validate-create-params!
             {:title "t" :phase-agents {:plan {:provider :anthropic}}})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid :phase-agents"
                        (#'hive-mcp.tools.memory-kanban/validate-create-params!
                         {:title "t" :phase-agents {:plan {:bogus 1}}})))
  (is (nil? (#'hive-mcp.tools.memory-kanban/validate-create-params! {:title "t"}))
      "absent is absent"))

(deftest the-card-content-carries-a-valid-phase-agents
  (let [content (#'hive-mcp.tools.memory-kanban/create-card-content
                 {:title "t" :status "todo" :priority "medium" :now "2026-01-01T00:00:00+0000"
                  :phase-agents {:plan {:provider :anthropic :model :opus}
                                 :review {:profile/ref :card-reviewer}}})]
    (is (= {:plan {:provider :anthropic :model :opus}
            :review {:profile/ref :card-reviewer}}
           (:phase-agents content)))))

(deftest dispatch-edit-refuses-an-invalid-phase-agents
  (is (= :kanban/invalid-phase-agents
         (:error (events/dispatch-edit! {:task-id "t" :phase-agents {:plan {}}})))))

(deftest one-update-commits-the-move-flag-and-the-profiles
  (testing "move + reset_context + phase-agents land in ONE facade-update"
    (let [entry {:id "t1" :tags ["kanban" "todo" "priority-medium" "scope:project:p"]
                 :content {:task-type "kanban" :title "T" :status "todo" :priority "medium"}}
          fx    (kanban-update/update-fx
                 {:kanban/entry entry :kanban/project-id "p"
                  :kanban/claim-ctx {:claims-on? false} :kanban/triple-ctx nil}
                 [:kanban/update {:task-id "t1" :new-status "doing" :reset-context true
                                  :phase-agents {:plan {:provider :anthropic :effort :high}
                                                 :review {:profile/ref :card-reviewer}}}])
          c     (get-in fx [:kanban/facade-update :payload :content])]
      (is (= "doing" (:status c)))
      (is (true? (:reset-context c)))
      (is (= {:plan {:provider :anthropic :effort :high} :review {:profile/ref :card-reviewer}}
             (:phase-agents c)))
      (is (= ["phase-agents"] (get-in fx [:kanban/edit-temporal-record :data :changed]))
          "the edit audit names the field it wrote"))))

(defn- run-kanban-create
  "The consolidated `kanban create` handler with the store write recorded.
   Answers [result call] where CALL is the mem-crud/handle-add args, the
   `:content` a JSON string like the real one."
  [params]
  (let [calls (atom [])]
    (with-redefs [hive-mcp.vectordb.kanban-facade/query-entries (fn [& _] [])
                  hive-mcp.tools.memory.scope/get-current-project-id (fn [& _] "cwd-project")
                  hive-mcp.tools.memory.crud/handle-add
                  (fn [args] (swap! calls conj args) {:type "text" :text "stub-id"})]
      [(hive-mcp.tools.consolidated.kanban/handle-kanban
        (assoc params :command "create"))
       (first @calls)])))

(def ^:private profiles
  {:plan {:provider :anthropic :model :opus :effort :high}
   :review {:profile/ref :card-reviewer}})

(deftest kanban-create-accepts-phase-agents-under-both-spellings
  (doseq [[label k] [["the advertised snake param" :phase_agents]
                     ["the kebab key" :phase-agents]]]
    (testing label
      (let [[result call] (run-kanban-create {:title "card" k profiles})
            stored  (json/read-str (:content call) :key-fn keyword)]
        (is (= "stub-id" (:text result)) "the create succeeded")
        (is (pa/valid? (:phase-agents stored))
            "the profile map landed in the card content, and reads back valid")
        (is (= {:plan {:provider "anthropic" :model "opus" :effort "high"}
                :review {:profile/ref "card-reviewer"}}
               (pa/shape (:phase-agents stored)))
            "JSON stores strings; the ref's lost namespace is restored on read")
        (is (= {:p {:provider "sk-model"}} (pa/shape {:p {:provider "sk-model"}}))
            "a non-secret name is still a name")
        (is (nil? (pa/shape {:p {:provider "sk-ant-api03-abcdefgh12345678"}}))
            "a credential-shaped value never stores")
        (is (nil? (pa/shape {:p {:presets []}})) "an empty presets list never stores")
        (is (nil? (pa/shape {:p {:presets nil}})) "a nil presets never stores")))))

(deftest kanban-create-refuses-an-invalid-phase-agents-under-both-spellings
  (doseq [[label k] [["the advertised snake param" :phase_agents]
                     ["the kebab key" :phase-agents]]]
    (testing label
      (let [[result call] (run-kanban-create {:title "card" k {:plan {:bogus 1}}})]
        (is (:isError result) "the create is refused")
        (is (re-find #"Invalid :phase-agents" (str (:text result))) "naming the field")
        (is (nil? call) "and nothing is written")))))

(deftest kanban-create-refuses-a-credential-shaped-profile-value
  (doseq [[label k] [["snake" :phase_agents] ["kebab" :phase-agents]]]
    (testing label
      (let [[result call] (run-kanban-create {:title "card" k
                                              {:plan {:provider "sk-ant-api03-abcdefgh12345678"}}})]
        (is (:isError result))
        (is (re-find #"Invalid :phase-agents" (str (:text result))))
        (is (nil? call))))))

(deftest dispatch-move-refuses-a-non-boolean-reset-context
  (is (= :kanban/invalid-reset-context
         (:error (events/dispatch-move! {:task-id "t" :new-status "todo" :reset-context :yes})))))

;; =============================================================================
;; 6. The rendered card brief — the phase-agents block
;; =============================================================================

(def ^:private card
  {:id "20261216190312-6c4f0948"
   :title "[L1216-PHASE-AGENTS] phase agents"
   :description "Do the work."
   :phase-agents {:plan   {:provider :anthropic :model :opus :effort :high}
                  :review {:profile/ref :card-reviewer}
                  :build  {:provider :deepseek :model :chat :presets [:fast :cheap]}}})

(deftest the-brief-renders-the-phase-agents-block
  (let [b (cb/render card)]
    (is (str/includes? b "Phase agents:\n- build: model=chat presets=fast,cheap provider=deepseek"))
    (is (str/includes? b "- plan: effort=high model=opus provider=anthropic"))
    (is (str/includes? b "- review: ref=card-reviewer"))
    (is (< (str/index-of b "Establishes:")
           (str/index-of b "Phase agents:")
           (str/index-of b "Linked memories:"))
        "the block sits between the triple and the linked memories")
    (is (str/ends-with? b "workspace=20261216190312-6c4f0948`") "workspace line stays last")))

(deftest the-brief-omits-the-block-when-the-card-declares-none
  (let [b (cb/render (dissoc card :phase-agents))]
    (is (not (str/includes? b "Phase agents:")))
    (is (nil? (cb/phase-agents-lines (dissoc card :phase-agents))))
    (is (nil? (cb/phase-agents-lines {:phase-agents {:plan {:bogus 1}}}))
        "a malformed field renders nothing rather than garbage")))

(deftest the-brief-reads-phase-agents-from-the-content-too
  (let [b (cb/render (-> card (dissoc :phase-agents)
                         (assoc :content {:phase-agents (:phase-agents card)})))]
    (is (str/includes? b "Phase agents:\n- build:"))))

(deftest the-brief-caps-the-phase-agents-block
  (let [many (into {} (map (fn [i] [(keyword (str "phase-" i))
                                    {:provider :anthropic :model :opus :effort :high}]))
                   (range 200))
        b    (cb/render (assoc card :phase-agents many))]
    (is (<= (count b) cb/max-chars))
    (is (str/includes? b "truncated"))
    (is (str/ends-with? b "workspace=20261216190312-6c4f0948`"))))

(golden/deftest-golden card-brief-phase-agents-golden
  "test/golden/hive-mcp/agent/card-brief-phase-agents.edn"
  {:block    (cb/phase-agents-lines card)
   :brief    (cb/render card {:linked ["20261216143613-0dd38bc2"]})
   :bare     (cb/render (dissoc card :phase-agents))
   :agent    (pa/agent-for card :plan)
   :ref      (pa/agent-for card :review)})
