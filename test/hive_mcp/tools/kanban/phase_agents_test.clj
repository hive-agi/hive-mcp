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
            [hive-mcp.test.stub.memory-store :as ms]
            [hive-mcp.tools.consolidated.kanban :as ck]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-spi.kanban :as spi-kanban]
            [hive-mcp.tools.memory-kanban]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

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

;; =============================================================================
;; Live-shaped fixtures: a card as the kanban store holds it
;; =============================================================================

(def live-card-id
  "Id of the live card these fixtures are modelled on ([L1216-PI-DRIVER])."
  "20261216190432-63a1d985")

(defn live-card
  "A kanban entry shaped like `kanban get` answers 20261216190432-63a1d985 from
   the live store: memory-entry envelope (type note, permanent, project-id,
   knowledge-gaps), ZonedDateTime strings with a [Zone/Id] suffix on the
   envelope, a -0300 kanban timestamp in the content, and the content a
   JSON-OBJECT STRING with string keys (what a JSON-writing backend holds).
   CONTENT-EXTRA is merged into that content (string keys) before encoding."
  ([] (live-card {}))
  ([content-extra]
   {:id                live-card-id
    :type              "note"
    :duration          "permanent"
    :expires           ""
    :project-id        "hive-agent"
    :abstraction-level 2
    :knowledge-gaps    []
    :created           "2026-12-16T19:04:32.120394-03:00[America/Bahia]"
    :updated           "2026-12-16T19:04:32.120394-03:00[America/Bahia]"
    :tags              ["kanban" "doing" "priority-medium" "scope:project:hive-agent"
                        "agent:coordinator" "agent-session:coordinator:000d5ca0"]
    :content           (json/write-str
                        (merge {"task-type"   "kanban"
                                "title"       "[L1216-PI-DRIVER] hive-agent: run Pi as a ling backend"
                                "status"      "doing"
                                "priority"    "medium"
                                "created"     "2026-12-16T19:04:32-0300"
                                "started"     nil
                                "context"     nil
                                "description" "Origin: [LANDSCAPE-1216] 20261216185152-768cb830."}
                               content-extra))}))

(defn- with-live-store
  "Run (F store) with a stub memory store seeded with ENTRIES installed as the
   :default store, reads decoding the JSON content like the real backend. The
   prior registry is restored afterwards."
  [entries f]
  (let [store (ms/->stub entries {:decode-content? true})]
    (ms/with-stub-store
      (fn []
        (ms/install! store)
        (f store)))))

(defn- stored-content
  "The content of entry ID in STORE, decoded from its JSON string."
  [store id]
  (let [c (get-in (ms/entries store) [id :content])]
    (if (string? c) (json/read-str c :key-fn keyword) c)))

(deftest the-port-transition-is-not-a-user-move
  (testing "IKanbanWrite/transition! (the spawn-side move) keeps a user's reset-context stamp"
    (with-live-store [(live-card {"reset-context" true
                                  "reset-context-at" "2026-12-16T19:10:00-0300"})]
      (fn [store]
        (let [res (spi-kanban/transition! (port/->CoreKanban)
                                          {:task-id live-card-id :new-status "review"})
              c   (stored-content store live-card-id)]
          (is (= "inreview" (get-in res [:ok :status])) "the port moved the card")
          (is (= "review" (:status c)))
          (is (true? (:reset-context c)) "the stamp survives the internal move")
          (is (= "2026-12-16T19:10:00-0300" (:reset-context-at c)))))))
  (testing "a user move through the MCP handler with no flag clears it"
    (with-live-store [(live-card {"reset-context" true
                                  "reset-context-at" "2026-12-16T19:10:00-0300"})]
      (fn [store]
        (let [resp (ck/handle-kanban {:command "update" :task_id live-card-id :new_status "todo"})
              c    (stored-content store live-card-id)]
          (is (not (:isError resp)) (str (:text resp)))
          (is (= "todo" (:status c)))
          (is (not (contains? c :reset-context)))
          (is (not (contains? c :reset-context-at)))))))
  (testing "the clear signal: a user move with no flag only"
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
  "The consolidated `kanban create` MCP handler, run against a fresh stub
   memory store (no redefinition: the real write path through the memory
   port). Answers [result stored-content] where STORED-CONTENT is the card's
   content decoded from the JSON string the handler wrote, nil when nothing
   was written."
  [params]
  (with-live-store []
    (fn [store]
      (let [result (ck/handle-kanban (assoc params :command "create" :directory "/tmp/hive-agent"))
            [id e] (first (ms/entries store))]
        [result (when e (stored-content store id))]))))

(def ^:private profiles
  {:plan {:provider :anthropic :model :opus :effort :high}
   :review {:profile/ref :card-reviewer}})

(deftest kanban-create-accepts-phase-agents-under-both-spellings
  (doseq [[label k v] [["the advertised snake param, JSON-shaped (what an MCP call carries)"
                        :phase_agents {"plan" {"provider" "anthropic" "model" "opus" "effort" "high"}
                                       "review" {"profile/ref" "card-reviewer"}}]
                       ["the advertised snake param, keyword-shaped" :phase_agents profiles]
                       ["the kebab key a Clojure caller passes" :phase-agents profiles]]]
    (testing label
      (let [[result stored] (run-kanban-create {:title "card" k v})]
        (is (not (:isError result)) (str (:text result)))
        (is (some? stored) "the card was written")
        (is (= {:plan {:provider "anthropic" :model "opus" :effort "high"}
                :review {:profile/ref "card-reviewer"}}
               (pa/shape (:phase-agents stored)))
            "the profile map landed in the card content; JSON loses the ref's namespace, restored on read"))))
  (testing "the schema refuses credential-shaped values and empty presets"
    (is (= {:p {:provider "sk-model"}} (pa/shape {:p {:provider "sk-model"}}))
        "a non-secret name is still a name")
    (is (nil? (pa/shape {:p {:provider "sk-ant-api03-abcdefgh12345678"}})))
    (is (nil? (pa/shape {:p {:presets []}})))
    (is (nil? (pa/shape {:p {:presets nil}})))))

(deftest kanban-create-refuses-an-invalid-phase-agents-under-both-spellings
  (doseq [[label k] [["the advertised snake param" :phase_agents]
                     ["the kebab key" :phase-agents]]]
    (testing label
      (let [[result stored] (run-kanban-create {:title "card" k {"plan" {"bogus" 1}}})]
        (is (:isError result) "the create is refused")
        (is (re-find #"Invalid :phase-agents" (str (:text result))) "naming the field")
        (is (nil? stored) "and nothing is written")))))

(deftest kanban-create-refuses-a-credential-shaped-profile-value
  (doseq [[label k] [["snake" :phase_agents] ["kebab" :phase-agents]]]
    (testing label
      (let [[result stored] (run-kanban-create {:title "card" k
                                                {"plan" {"provider" "sk-ant-api03-abcdefgh12345678"}}})]
        (is (:isError result))
        (is (re-find #"Invalid :phase-agents" (str (:text result))))
        (is (nil? stored) "the key never reaches the store")))))

(deftest kanban-update-edits-phase-agents-alone-through-the-handler
  (testing "an edit-only update carrying only snake phase_agents is accepted and written"
    (with-live-store [(live-card)]
      (fn [store]
        (let [resp (ck/handle-kanban {:command "update" :task_id live-card-id
                                      :phase_agents {"implement" {"provider" "openai" "model" "gpt-5"}}})
              c    (stored-content store live-card-id)]
          (is (not (:isError resp)) (str (:text resp)))
          (is (= "doing" (:status c)) "no status named, no move")
          (is (= {:implement {:provider "openai" :model "gpt-5"}} (pa/shape (:phase-agents c))))))))
  (testing "an invalid snake value on an edit-only update is refused, card untouched"
    (with-live-store [(live-card)]
      (fn [store]
        (let [before (stored-content store live-card-id)
              resp   (ck/handle-kanban {:command "update" :task_id live-card-id
                                        :phase_agents {"plan" {}}})]
          (is (:isError resp))
          (is (re-find #"phase-agents" (str (:text resp))))
          (is (= before (stored-content store live-card-id))))))))

(deftest kanban-update-records-reset-context-through-the-handler
  (doseq [[label v] [["boolean" true] ["string spelling" "true"]]]
    (testing label
      (with-live-store [(live-card)]
        (fn [store]
          (let [resp (ck/handle-kanban {:command "update" :task_id live-card-id
                                        :new_status "review" :reset_context v
                                        :phase_agents {"review" {"profile/ref" "card-reviewer"}}})
                c    (stored-content store live-card-id)]
            (is (not (:isError resp)) (str (:text resp)))
            (is (= "review" (:status c)))
            (is (true? (:reset-context c)) "the snake flag is recorded on the card")
            (is (re-find #"^\d{4}-\d{2}-\d{2}T" (str (:reset-context-at c))))
            (is (= {:review {:profile/ref "card-reviewer"}} (pa/shape (:phase-agents c)))
                "move + flag + profiles in one call"))))))
  (testing "a non-boolean snake flag is refused at the handler"
    (with-live-store [(live-card)]
      (fn [store]
        (let [resp (ck/handle-kanban {:command "update" :task_id live-card-id
                                      :new_status "review" :reset_context "maybe"})]
          (is (:isError resp))
          (is (= "doing" (:status (stored-content store live-card-id)))))))))

(deftest a-spawned-brief-renders-the-live-cards-phase-agents
  (testing "spawn/default-card-brief (the :spawn/card-brief production seam) reads the
            card through the kanban port and renders its phase-agents block"
    (with-live-store [(live-card {"phase-agents" {"plan" {"provider" "anthropic" "model" "opus" "effort" "high"}
                                                  "review" {"ref" "card-reviewer"}}})]
      (fn [_]
        (binding [spawn/*card-edges* (fn [_] [])
                  spawn/*card-plans* (fn [_ _] [])]
          (let [{:keys [brief refused]} (spawn/default-card-brief live-card-id {})]
            (is (nil? refused) (pr-str refused))
            (is (str/includes? brief "Phase agents:\n- plan: effort=high model=opus provider=anthropic\n- review: ref=card-reviewer"))))))))

(deftest a-spawned-brief-lists-the-live-cards-attachments
  (with-live-store [(live-card {"attachments" [{"sha256" "ab12" "path" "/p/ab12" "caption" "the bug" "role" "evidence"}]})]
    (fn [_]
      (binding [spawn/*card-edges* (fn [_] [])
                spawn/*card-plans* (fn [_ _] [])]
        (is (str/includes? (str (:brief (spawn/default-card-brief live-card-id {})))
                           "Attached images (open the file to see one):\n- /p/ab12 (evidence): the bug"))))))

(deftest agent-for-reads-a-raw-store-entry
  (testing "the read helper answers for the entry as the store returns it (content a JSON string)"
    (let [entry (live-card {"phase-agents" {"plan" {"provider" "anthropic"} "review" {"ref" "card-reviewer"}}})]
      (is (string? (:content entry)))
      (is (= {:provider "anthropic"} (pa/agent-for entry :plan)))
      (is (= {:profile/ref "card-reviewer"} (pa/agent-for entry "review")))
      (is (= [:plan :review] (pa/phases entry)))
      (is (= {:provider "anthropic"}
             (pa/agent-for (json/read-str (json/write-str entry)) :plan))
          "and a fully string-keyed entry (\"content\")")
      (is (nil? (pa/agent-for (live-card) :plan)) "a live card that declares none answers nil"))))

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
