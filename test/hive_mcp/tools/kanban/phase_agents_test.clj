(ns hive-mcp.tools.kanban.phase-agents-test
  "Per-phase agent profiles on a kanban card: the :phase-agents schema
   (shape, not names), the pure read helper, the move/edit boundary that
   accepts or refuses one, and the rendered card brief.

   Design (coordinator directive 2026-12-16): phases are OPEN keywords; a
   phase value is an inline profile or a {:profile/ref x} reference; the
   read helper is pure; no spawn behaviour here."
  (:require [clojure.string :as str]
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
            [hive-mcp.tools.kanban.update :as kanban-update]))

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

(deftest a-move-records-reset-context-in-the-card-content
  (testing "true records the flag and when; false records false; nil records nothing"
    (let [with-true  (events/move-fx {:kanban/entry {:content {:task-type "kanban" :status "todo"}
                                                     :tags []}
                                      :kanban/project-id "p"}
                                     [:kanban/move {:task-id "t" :new-status "doing"
                                                    :reset-context true}])
          content    (get-in with-true [:kanban/facade-update :payload :content])]
      (is (true? (:reset-context content)))
      (is (string? (:reset-context-at content))))
    (let [fx (events/move-fx {:kanban/entry {:content {:task-type "kanban" :status "doing"
                                                       :reset-context true :reset-context-at "x"}
                                             :tags []}
                              :kanban/project-id "p"}
                             [:kanban/move {:task-id "t" :new-status "todo"}])
          content (get-in fx [:kanban/facade-update :payload :content])]
      (is (not (contains? content :reset-context))
          "a move without the flag CLEARS a stale stamp: the flag describes THIS move")
      (is (not (contains? content :reset-context-at)) "and its timestamp")
      (is (not (contains? content "reset-context")) "nor its JSON twin"))
    (let [fx (events/move-fx {:kanban/entry {:content {:task-type "kanban" :status "todo"} :tags []}
                              :kanban/project-id "p"}
                             [:kanban/move {:task-id "t" :new-status "todo"
                                            :reset-context false}])
          content (get-in fx [:kanban/facade-update :payload :content])]
      (is (false? (:reset-context content)))
      (is (not (contains? content :reset-context-at))))))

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
