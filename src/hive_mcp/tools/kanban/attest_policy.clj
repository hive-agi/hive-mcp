(ns hive-mcp.tools.kanban.attest-policy
  "Who may attest a card's checks, and who may remove one. `permits?` is the
   only place these rules live (operator rulings of 2026-12-22, card
   20261221232513-6f60bb83); a new ruling changes this function and nothing
   else. Pure: the callers read the registry, the signatures and the request."
  (:require [malli.core :as m]
            [hive-mcp.tools.kanban.holders :as holders]
            [clojure.string :as str]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def Record
  "Who wrote a piece of evidence, as signed at write time: the agent, the
   caller id it spoke under when that names another agent, everyone up its
   chain of spawners, and the cards it or they were spawned for."
  [:map
   [:writer :string]
   [:caller {:optional true} [:maybe :string]]
   [:ancestors {:optional true} [:maybe [:sequential :string]]]
   [:cards {:optional true} [:maybe [:sequential :string]]]])

(def Question
  "What `permits?` is asked. :attest-close and :attest-requirement carry the
   evidence :record, the card's :holders and :card-id; :remove-check carries
   the verified :actor, the card's :creator and whether the actor is the
   :operator?."
  [:map
   [:act [:enum :attest-close :attest-requirement :remove-check]]
   [:record {:optional true} [:maybe Record]]
   [:holders {:optional true} [:maybe [:sequential holders/Holder]]]
   [:card-id {:optional true} [:maybe :string]]
   [:actor {:optional true} [:maybe :string]]
   [:creator {:optional true} [:maybe :string]]
   [:operator? {:optional true} [:maybe :boolean]]])

(defn- independent?
  "Is the writer of `record` independent of everyone who has held the card?
   Not when it held the card, was spawned for it or descends from an agent
   that was, descends from a ling that held it, or is an ancestor of a
   holder. Descending from a COORDINATOR that held it is allowed: that is how
   a coordinator gets its own card reviewed (ruling 3).

   No card id, no judgment: without it the \"spawned for this card\" test
   cannot be made, so the answer is no (review defect F). A holder whose
   lineage could not be read when it was recorded makes the answer no too,
   and says so: its ancestry is unknown, so nothing can be shown independent
   of it (review defect C)."
  [{:keys [record holders card-id]}]
  (let [{:keys [writer caller ancestors cards]} record
        writer?   (into #{} (keep holders/agent-key) [writer caller])
        ancestor? (into #{} (keep holders/agent-key) ancestors)
        card?     (some-> card-id str str/trim not-empty)]
    (boolean
     (and card?
          (seq writer?)
          (not (some #(= card? %) (map str cards)))
          (not-any? :unreadable holders)
          (not-any? (fn [{:keys [id ancestors]}]
                      (let [h (holders/agent-key id)]
                        (or (writer? h)
                            (and (ancestor? h) (not (holders/coordinator-id? h)))
                            (some writer? (keep holders/agent-key ancestors)))))
                    holders)))))

(defn unreadable-holders
  "The holders of `holders` whose lineage could not be read when they were
   recorded, as [{:holder id :reason text}]. While the list is not empty no
   evidence can count for the card: an ancestor of such a holder is unknown,
   so no writer can be shown independent of it (review defect C)."
  [holders]
  (into []
        (keep (fn [{:keys [id unreadable]}]
                (when unreadable
                  {:holder id :reason (str unreadable)})))
        holders))

(defn permits?
  "May this happen to a card?

     :attest-close        does this evidence count towards closing the card
     :attest-requirement  does it count for a {:check :sha} the card requires
                          (ruling 2: the same independence)
     :remove-check        may this actor remove, replace or weaken a check the
                          card establishes (ruling 1: the operator or the
                          card's creator, whoever holds the card)"
  [{:keys [act actor creator operator?] :as question}]
  (case act
    (:attest-close :attest-requirement) (independent? question)
    :remove-check (boolean (or operator?
                               (and actor creator
                                    (= (holders/agent-key actor) (holders/agent-key creator)))))))

(m/=> permits? [:=> [:cat Question] :boolean])
(m/=> unreadable-holders [:=> [:cat [:maybe [:sequential holders/Holder]]]
                          [:vector [:map [:holder :string] [:reason :string]]]])
