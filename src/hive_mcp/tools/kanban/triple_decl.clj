(ns hive-mcp.tools.kanban.triple-decl
  "Card-triple declarations that can never be met, and who is withdrawn when
   a requirement stops holding (card 20261210141039-6b6414ec).

   `declaration-refusal` refuses, when the guards are on, a create or an edit
   whose :requires names a card that does not exist, closes a requires cycle,
   or names a check with no sha; or whose :establishes or :requires asks for
   a stamp level no evidence can reach (:unproven, :stale, unknown). Each
   problem carries its reason; an existing locked card is unlocked by an edit
   of its :requires / :establishes / :sha through `kanban update`.

   `dependents` answers the open cards that require a card, the readers of
   the Q2 withdrawal (`events/dispatch-requires-check!`) and of the delete
   guard."
  (:require [clojure.string :as str]
            [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.kanban.transitions :as kt]
            [hive-mcp.tools.kanban.triple :as triple]
            [malli.core :as m]
            [hive-mcp.tools.kanban.triple-attest :as attest]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def triple-keys
  "The content keys of the card triple an edit may set. The card :sha is not
   one: a move into done names the sha it is judged on (`sha=`), which wins
   over the card's own (`triple/evidence-basis`), so a stale :sha locks
   nothing."
  [:requires :establishes])

(defn- raw-level [x]
  (let [l (or (get x :level) (get x "level"))]
    (cond (keyword? l) l (string? l) (keyword (str/replace l #"^:" "")) :else nil)))

(defn- level-problems
  "Every ref or check in `xs` whose stamp level no evidence reaches."
  [xs]
  (keep (fn [x]
          (when (map? x)
            (let [l (raw-level x)]
              (when (and l (not (contains? triple/levels l)))
                {:reason :unestablishable :check (str (or (get x :check) (get x "check"))) :level l}))))
        xs))

(defn- card-cycle
  "The requires path from `start` back to `task-id`, or nil. Depth-first over
   the required cards' own :requires, read through `get-entry`."
  [task-id start get-entry]
  (loop [stack [[start [task-id start]]] seen #{}]
    (when-let [[id path] (peek stack)]
      (cond
        (= id task-id) path
        (seen id)      (recur (pop stack) seen)
        :else
        (let [reqs (keep :card (triple/requires-of (kt/entry-content (get-entry id))))]
          (recur (into (pop stack) (map (fn [r] [r (conj path r)]) reqs)) (conj seen id)))))))

(defn declaration-problems
  "Pure over `ports`: why the triple declared in `content` for card `task-id`
   could never be met: [{:reason :missing|:cycle|:no-sha|:unestablishable ...}]."
  [task-id content {:keys [get-entry]}]
  (let [as-vec (fn [k] (let [v (kt/content-val content k nil)] (cond (nil? v) [] (sequential? v) v :else [v])))
        reqs   (triple/requires-of content)]
    (vec (concat
          (mapcat (fn [{:keys [card check sha]}]
                    (cond
                      (and card (= card task-id)) [{:reason :cycle :card card :path [task-id card]}]
                      (and card (nil? (get-entry card))) [{:reason :missing :card card}]
                      card (when-let [p (card-cycle task-id card get-entry)]
                             [{:reason :cycle :card card :path p}])
                      (nil? sha) [{:reason :no-sha :check check}]))
                  reqs)
          (level-problems (as-vec :requires))
          (level-problems (as-vec :establishes))))))

(def ^:private problem-text
  {:missing "names a card that does not exist" :cycle "closes a requires cycle"
   :no-sha "names a check with no sha" :unestablishable "asks for a stamp no evidence reaches"})

(defn declaration-refusal
  "nil, or the refusal of writing `content` as card `task-id`'s triple when
   the guards are on: {:refused true :rule :declaration :problems [..] :message}."
  [task-id content ports]
  (when (triple/enabled?)
    (when-let [ps (seq (declaration-problems task-id content ports))]
      {:refused true :rule :declaration :task-id task-id :path :declare :problems (vec ps)
       :message (str "Card " task-id " declares a card triple that can never be met: "
                     (str/join "; " (map (fn [{:keys [reason card check path level]}]
                                           (str (or card check) " " (problem-text reason)
                                                (when path (str " " (str/join " -> " path)))
                                                (when level (str " " level))))
                                         ps))
                     ". Fix requires/establishes and write it again.")})))

(defn triple-edit
  "The triple part of an edit payload: {k v} for each of `triple-keys` the
   payload carries with a non-nil value (an empty collection clears it), or
   nil. A nil value is no edit."
  [payload]
  (not-empty (into {} (filter (comp some? val)) (select-keys payload triple-keys))))

(defn apply-triple-edit
  "`content` with the triple `edit` written: an empty or blank value removes
   the key."
  [content edit]
  (reduce-kv (fn [c k v]
               (let [c (dissoc c k (name k))]
                 (if (or (nil? v) (and (coll? v) (empty? v)) (and (string? v) (str/blank? v)))
                   c
                   (assoc c k (if (sequential? v) (vec v) v)))))
             content edit))

(defn with-triple-edit
  "Content an edit or update event `payload` writes, beyond its title,
   description and tags, when the guards are on: its triple edit applied and
   the writer of its evidence tags on record (`attest/record-writer`). Off,
   `content` unchanged."
  [content payload]
  (if (triple/enabled?)
    (-> (if-let [e (triple-edit payload)] (apply-triple-edit content e) content)
        (attest/record-writer (:add-tags payload) (:remove-tags payload)
                              (triple/writer-of payload) triple/evidence-tag?))
    content))

(defn dependents
  "Ids of the cards in `entries` that are not done and require `task-id`."
  [task-id entries]
  (vec (keep (fn [e]
               (let [c (kt/entry-content e)]
                 (when (and (not (pred/done? (kt/content-val c :status "todo")))
                            (some #(= task-id (:card %)) (triple/requires-of c)))
                   (:id e))))
             entries)))

(defn- declaration-cofx
  "Coeffect `:kanban/declaration`: when the guards are on and the event
   carries a triple edit, the refusal of the content it would write (nil when
   sound); nil otherwise, with no read."
  [coeffects]
  (let [[_ payload] (:event coeffects)
        edit  (triple-edit payload)
        entry (:kanban/entry coeffects)]
    (assoc coeffects :kanban/declaration
           (when (and edit entry (triple/enabled?))
             (declaration-refusal (:task-id payload)
                                  (apply-triple-edit (or (kt/entry-content entry) {}) edit)
                                  (triple/default-ports))))))

(defn register!
  "Register the `:kanban/declaration` coeffect. Key-addressed, idempotent."
  []
  ((requiring-resolve 'hive.events.cofx/reg-cofx) :kanban/declaration declaration-cofx)
  true)

(m/=> declaration-problems [:=> [:cat :any [:maybe :map] :map] [:vector :map]])
(m/=> declaration-refusal [:=> [:cat :any [:maybe :map] :map] [:maybe :map]])
(m/=> triple-edit [:=> [:cat [:maybe :map]] [:maybe :map]])
(m/=> apply-triple-edit [:=> [:cat [:maybe :map] :map] :map])
(m/=> dependents [:=> [:cat :any [:sequential :map]] [:vector :any]])
(m/=> with-triple-edit [:=> [:cat [:maybe :map] [:maybe :map]] [:maybe :map]])
(m/=> register! [:=> [:cat] [:= true]])
