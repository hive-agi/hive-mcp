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
   far as the registry could tell. `:unreadable` is set when that chain cannot
   be read and the record carries no complete chain of its own: an ancestor of
   such a holder is unknown, so no writer can be shown independent of it."
  [:map [:id :string] [:ancestors {:optional true} [:maybe [:sequential :string]]]
   [:unreadable {:optional true} [:maybe :string]]])

(defn- agent-part
  "What precedes the first colon of `id`, trimmed."
  [id]
  (first (str/split (str/trim (str id)) #":" 2)))

(defn coordinator-id?
  "Does `id` name a coordinator lane? Exactly the two spellings in use: the
   bare role `coordinator` and a session lane `coordinator:<session>` (the
   one `audience/coordinator-session` reads). A ling may not be named so
   (`hive-mcp.agent.grant/name-refusal`, checked on the real spawn path), and
   an id that merely begins with those letters, such as the
   `coordinator-<project>` reader lane or a name that slipped through, is NOT
   a coordinator: it is an agent whose lineage has to be read."
  [id]
  (let [s (str/trim (str id))]
    (or (= (agent-part s) "coordinator")
        (and (str/starts-with? s "coordinator:")
             (some? (audience/coordinator-session s))))))

(defn agent-key
  "The identity an agent is compared by, or nil for a blank id. Ids are
   trimmed first, so \" ling-a \" and \"ling-a\" are one agent. A coordinator
   session folds its spellings (`audience/coordinator-session`); a ling drops
   the `:<instance>` its transport adds, so `ling-a:12345` is `ling-a`."
  [id]
  (let [s (some-> id str str/trim not-empty)]
    (when s
      (if (coordinator-id? s)
        (if-let [session (audience/coordinator-session s)]
          (str "coordinator:" session)
          "coordinator")
        (not-empty (str/trim (agent-part s)))))))

(defn recorded
  "The holders on record in `content`, oldest first. Tolerates
   JSON-roundtripped string keys. A holder recorded with an unreadable
   lineage keeps its `:unreadable` reason."
  [content]
  (let [field (fn [m k] (when (map? m) (or (get m k) (get m (name k)))))]
    (into []
          (keep (fn [h]
                  (when-let [id (agent-key (field h :id))]
                    (let [up   (filterv string? (field h :ancestors))
                          why  (some-> (field h :unreadable) str not-empty)]
                      (cond-> {:id id}
                        (seq up) (assoc :ancestors up)
                        why      (assoc :unreadable why))))))
          (let [hs (field content :holders)]
            (when (sequential? hs) hs)))))

(defn- add-holder
  "`holders` with `h` added (or its record grown). An agent is listed once;
   its ancestors only grow, and an `:unreadable` reason it carries is kept
   until an ancestor chain replaces it: a holder whose lineage IS readable
   now is no longer unreadable."
  [holders {:keys [id ancestors unreadable]}]
  (if-let [k (agent-key id)]
    (let [i     (or (first (keep-indexed (fn [i h] (when (= k (:id h)) i)) holders))
                    (count holders))
          prev  (get holders i)
          up    (into [] (distinct) (concat (:ancestors prev) (keep agent-key ancestors)))
          why   (when-not (seq up) (or (some-> (or (:unreadable prev) unreadable) str not-empty)))]
      (assoc holders i (cond-> {:id k}
                         (seq up) (assoc :ancestors up)
                         why      (assoc :unreadable why))))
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
