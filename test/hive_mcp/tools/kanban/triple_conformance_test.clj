(ns hive-mcp.tools.kanban.triple-conformance-test
  "Conformance of the hive-mcp kanban writers to the card-triple model
   (hive-knowledge test/hive_knowledge/cbc/card_triple.clj, plan CbC kit D9).

   The model's guarded transitions are replayed as data against the REAL pure
   handlers (events/move-fx, events/claim-fx, update/update-fx and
   memory-kanban/create-triple-refusal), over every combination of the two
   model fields (:requires-met true/false, :establishes-evidence
   none/partial/all), with the guards switched on. For each step the model
   says enabled or disabled; the code must commit or refuse to match.

   Model rows (card_triple.clj `requires-guarded` and `evidence-guarded`):
     claim.move-to-doing/{skip,take,keep,steal,reclaim}  needs requires-met
     claim.claim/{take,steal,reclaim}                    needs requires-met
     claim/move-to-done                                  needs evidence = all
   plus the moves the model keeps always open: move-to-todo, move-to-review,
   and claim/{skip,keep}; and the hive-mcp writers the model has no name for
   (update, create), which must behave as the move they perform.

   A build in which ONE writer skips the guard is refuted: `skipping` answers
   the guard's refusal as nil for one path only, and the replay then finds a
   state where the model disables a step the code commits."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.kanban.update :as update]
            [hive-mcp.tools.memory-kanban :as mk]
            [hive-mcp.tools.memory.evidence-provenance :as provenance]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private tid "20261208000000-cccccccc")

(clojure.test/use-fixtures :each
  (fn [f]
    (with-redefs [provenance/verified-writer (constantly {:writer "reviewer:9" :verified? true})]
      (f))))

;; -----------------------------------------------------------------------------
;; Model states realized as real cards
;; -----------------------------------------------------------------------------

(def ^:private evidence-tags
  {:none [] :partial ["evidence:a@s1"] :all ["evidence:a@s1" "evidence:b@s1"]})

(defn- ports
  "Reads that realize :requires-met (the required card is done, or still
   open) and :establishes-evidence (from the card's tags, so memory answers
   none; create has no card yet and reads the same facts from memory). The
   required card always exists, so the declaration itself is sound."
  [requires-met? evidence]
  {:get-entry        (fn [_] {:content {:task-type "kanban" :status (if requires-met? "done" "review")} :tags []})
   :evidence-entries (fn [c s] (when (some #{(str "evidence:" c "@" s)} (evidence-tags evidence))
                                 [{:tags [(str "check:" c) (str "sha:" s)]}]))})

(defn- realize
  "A real card in `status` declaring requires and establishes, whose derived
   fields are `evidence` (by its tags, on record as a reviewer's), holder
   `claim`."
  [status evidence claim]
  {:id      tid
   :tags    (into ["kanban" status "priority-medium" "scope:project:hive-mcp"] (evidence-tags evidence))
   :content (cond-> {:task-type "kanban" :title "t" :status status :priority "medium"
                     :requires ["dep"] :establishes ["a" "b"] :sha "s1"
                     :evidence-by (zipmap (evidence-tags evidence) (repeat {:writer "reviewer:9" :verified? true}))}
              claim (assoc :claim claim))})

;; -----------------------------------------------------------------------------
;; The model's transitions, as data
;; -----------------------------------------------------------------------------

(def model-steps
  "{:id :path :to :claim :owner :steal? :ctx :needs} per model transition
   that writes; :needs is a subset of #{:requires-met :evidence-all}."
  (let [own  {:owner "coordinator:1" :since "t0"}
        live {:holder-live? true :same-lineage? false}
        dead {:holder-live? false :same-lineage? false}]
    [{:id :claim.move-to-doing/take    :path :move   :to "doing"  :owner "coordinator:1" :ctx live :needs #{:requires-met}}
     {:id :claim.move-to-doing/skip    :path :move   :to "doing"  :owner nil             :ctx live :needs #{:requires-met}}
     {:id :claim.move-to-doing/keep    :path :move   :to "doing"  :claim own :owner "coordinator:1" :ctx live :needs #{:requires-met}}
     {:id :claim.move-to-doing/steal   :path :move   :to "doing"  :claim own :owner "coordinator:2" :ctx live :steal? true :needs #{:requires-met}}
     {:id :claim.move-to-doing/reclaim :path :move   :to "doing"  :claim own :owner "coordinator:2" :ctx dead :needs #{:requires-met}}
     {:id :claim.claim/take            :path :claim  :owner "coordinator:1" :ctx live :needs #{:requires-met}}
     {:id :claim.claim/steal           :path :claim  :claim own :owner "coordinator:2" :ctx live :steal? true :needs #{:requires-met}}
     {:id :claim.claim/reclaim         :path :claim  :claim own :owner "coordinator:2" :ctx dead :needs #{:requires-met}}
     {:id :claim.claim/keep            :path :claim  :claim own :owner "coordinator:1" :ctx live :needs #{}}
     {:id :claim.claim/skip            :path :claim  :owner nil :ctx live :needs #{}}
     {:id :claim/move-to-done          :path :move   :to "done"   :claim own :ctx live :needs #{:evidence-all}}
     {:id :claim/move-to-todo          :path :move   :to "todo"   :claim own :ctx live :needs #{}}
     {:id :claim/move-to-review        :path :move   :to "review" :claim own :ctx live :needs #{}}
     {:id :update/move-to-done         :path :update :to "done"   :claim own :ctx live :needs #{:evidence-all}}
     {:id :update/move-to-doing        :path :update :to "doing"  :owner "coordinator:1" :ctx live :needs #{:requires-met}}
     {:id :update/move-to-review       :path :update :to "review" :ctx live :needs #{}}
     {:id :create/into-doing           :path :create :to "doing"  :needs #{:requires-met}}
     {:id :create/into-done            :path :create :to "done"   :needs #{:evidence-all}}
     {:id :create/into-todo            :path :create :to "todo"   :needs #{}}]))

(defn- model-enabled?
  [{:keys [needs]} requires-met? evidence]
  (and (or (not (needs :requires-met)) requires-met?)
       (or (not (needs :evidence-all)) (= :all evidence))))

(defn- code-outcome
  "What the real code does with `step` in the realized state: :commit,
   :triple-refused, or :other (a claim refusal, or no write)."
  [{:keys [path to claim owner ctx steal?]} requires-met? evidence]
  (let [ps    (ports requires-met? evidence)
        entry (realize (if (= "done" to) "review" "todo") evidence claim)
        event (case path
                :move   [:kanban/move {:task-id tid :new-status to :owner owner :steal-claim? steal?}]
                :update [:kanban/update {:task-id tid :new-status to :title "x" :owner owner :steal-claim? steal?}]
                :claim  [:kanban/claim {:task-id tid :owner owner :steal-claim? steal?}]
                :create nil)
        cofx  (when event
                {:kanban/entry entry :kanban/project-id "hive-mcp" :kanban/claim-ctx ctx
                 :kanban/triple-ctx (triple/ctx-for entry event ps)})
        fx    (case path
                :move   (events/move-fx cofx event)
                :update (update/update-fx cofx event)
                :claim  (events/claim-fx cofx event)
                :create (if-let [r (mk/create-triple-refusal
                                    {:requires ["dep"] :establishes ["a" "b"] :sha "s1"}
                                    {:status to} ps)]
                          {:kanban/triple-refused r}
                          {:kanban/facade-update {}}))]
    (cond
      (:kanban/triple-refused fx) :triple-refused
      (:kanban/facade-update fx)  :commit
      :else                       :other)))

(defn replay
  "Every disagreement between the model and the code, over every step and
   every combination of the two model fields: [{:step :requires-met
   :evidence :model :code}]."
  []
  (binding [triple/*enabled?* true]
    (vec (for [step model-steps
               rm   [true false]
               ev   [:none :partial :all]
               :let [model (if (model-enabled? step rm ev) :commit :triple-refused)
                     code  (code-outcome step rm ev)]
               :when (not= model code)]
           {:step (:id step) :requires-met rm :evidence ev :model model :code code}))))

(deftest the-code-conforms-to-the-model
  (is (= [] (replay))))

(deftest every-model-guarded-transition-is-replayed
  (is (= #{:claim.move-to-doing/skip :claim.move-to-doing/take :claim.move-to-doing/keep
           :claim.move-to-doing/steal :claim.move-to-doing/reclaim
           :claim.claim/take :claim.claim/steal :claim.claim/reclaim
           :claim/move-to-done}
         (set (keep #(when (and (seq (:needs %)) (#{"claim.move-to-doing" "claim.claim" "claim"} (namespace (:id %))))
                       (:id %))
                    model-steps)))
      "the replay covers the model's requires-guarded and evidence-guarded lists"))

(defn- skipping
  "Run `f` in a build where writer `path` skips the guard."
  [path f]
  (let [real triple/refusal]
    (with-redefs [triple/refusal (fn [req] (when-not (= path (:path req)) (real req)))]
      (f))))

(deftest a-build-where-one-writer-skips-the-guard-is-refuted
  (doseq [path [:move :claim :create]]
    (testing (str "the " path " writer skips the guard")
      (let [diffs (skipping path replay)]
        (is (seq diffs) "the replay finds a step the model disables and the code commits")
        (is (every? #(and (= :triple-refused (:model %)) (= :commit (:code %))) diffs)))))
  (testing "update reaches the guard only through move-fx: skipping :move also breaks update"
    (is (some #(= :update/move-to-done (:step %)) (skipping :move replay)))))

(deftest off-the-context-reads-nothing
  (binding [triple/*enabled?* false]
    (doseq [step model-steps :when (not= :create (:path step))]
      (let [entry (realize (if (= "done" (:to step)) "review" "todo") :none (:claim step))
            ev    [:kanban/move {:task-id tid :new-status (or (:to step) "doing")}]]
        (is (= triple/off-ctx (triple/ctx-for entry ev (ports false :none))) (str (:id step)))))
    (is (nil? (mk/create-triple-refusal {:requires ["dep"]} {:status "doing"} (ports false :none))))))
