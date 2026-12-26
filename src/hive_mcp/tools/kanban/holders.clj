(ns hive-mcp.tools.kanban.holders
  "Everyone who has held a card: the card content's `:holders`, one permanent
   list. Only `with-holders` writes it, and it only adds. The claim functions
   that set, hand over or clear a claim (`claim/apply-claim`,
   `claim/strip-claim`) go through it, so no kanban verb loses a holder.

   Pure. Agents are compared by `agent-key`."
  (:require [clojure.string :as str]
            [hive-mcp.channel.audience :as audience]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def Holder
  "An agent that has held a card, and everyone up its chain of spawners as
   far as the registry could tell."
  [:map [:id :string] [:ancestors {:optional true} [:maybe [:sequential :string]]]])

(defn- agent-part
  "What precedes the first colon of `id`."
  [id]
  (first (str/split (str id) #":" 2)))

(defn coordinator-id?
  "Does `id` name a coordinator lane? A ling's name never starts so."
  [id]
  (str/starts-with? (str (agent-part id)) "coordinator"))

(defn agent-key
  "The identity an agent is compared by, or nil for a blank id. A coordinator
   session folds its spellings (`audience/coordinator-session`); a ling drops
   the `:<instance>` its transport adds, so `ling-a:12345` is `ling-a`."
  [id]
  (let [s (str id)]
    (when-not (str/blank? s)
      (if (coordinator-id? s)
        (if-let [session (audience/coordinator-session s)] (str "coordinator:" session) s)
        (not-empty (agent-part s))))))

(defn recorded
  "The holders on record in `content`, oldest first. Tolerates
   JSON-roundtripped string keys."
  [content]
  (let [field (fn [m k] (when (map? m) (or (get m k) (get m (name k)))))
        hs    (field content :holders)]
    (into []
          (keep (fn [h]
                  (when-let [id (agent-key (field h :id))]
                    (let [up (filterv string? (field h :ancestors))]
                      (cond-> {:id id} (seq up) (assoc :ancestors up))))))
          (when (sequential? hs) hs))))

(defn- add-holder
  [holders {:keys [id ancestors]}]
  (if-let [k (agent-key id)]
    (let [i  (or (first (keep-indexed (fn [i h] (when (= k (:id h)) i)) holders))
                 (count holders))
          up (into [] (distinct) (concat (get-in holders [i :ancestors])
                                         (keep agent-key ancestors)))]
      (assoc holders i (cond-> {:id k} (seq up) (assoc :ancestors up))))
    holders))

(defn with-holders
  "`content` with `holders` added to its list. An agent is listed once and its
   ancestors only grow. Unchanged when nothing is new."
  [content holders]
  (let [before (recorded content)
        after  (reduce add-holder before holders)]
    (if (= before after)
      content
      (-> content (dissoc "holders") (assoc :holders after)))))

(m/=> coordinator-id? [:=> [:cat :any] :boolean])
(m/=> agent-key [:=> [:cat :any] [:maybe :string]])
(m/=> recorded [:=> [:cat [:maybe :map]] [:vector Holder]])
(m/=> with-holders [:=> [:cat [:maybe :map] [:sequential Holder]] [:maybe :map]])
