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
            [hive-mcp.tools.kanban.triple-attest :as attest]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.resilience.swallow :as swallow]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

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

(defn triple-audit
  "The audit diff of a triple edit from content `old` to content `new`:
   {:old-requires :new-requires :old-establishes :new-establishes} with the raw
   values, or nil when neither moved. Merged into the :kanban-edit temporal
   record so a triple change is audited (F2)."
  [old new]
  (let [g (fn [c k] (let [v (when (map? c) (get c k))] (when (some? v) v)))
        o (fn [k] (some-> (g old k)))]
    (when (not= [(o :requires) (o :establishes)] [(g new :requires) (g new :establishes)])
      {:old-requires    (o :requires)
       :new-requires    (g new :requires)
       :old-establishes (o :establishes)
       :new-establishes (g new :establishes)})))

(defn merge-triple-audit
  "`audit` (the edit audit of title/description/priority/tags, or nil) merged
   with the triple diff of `old` -> `new` content (`triple-audit`): the audit
   record carries the triple change even when no other field moved (F2)."
  [audit old new]
  (let [td (triple-audit old new)]
    (if (nil? td)
      audit
      (merge {:changed      []
              :old-title    nil :new-title    nil
              :old-priority nil :new-priority nil}
             audit td))))

(defn dependents
  "Ids of the cards in `entries` that are not done and require `task-id`."
  [task-id entries]
  (vec (keep (fn [e]
               (let [c (kt/entry-content e)]
                 (when (and (not (pred/done? (kt/content-val c :status "todo")))
                            (some #(= task-id (:card %)) (triple/requires-of c)))
                   (:id e))))
             entries)))

(defn- check-levels
  "Map check-name -> level keyword of an establishes vector, normalized."
  [content]
  (into {} (map (juxt :check :level)) (triple/establishes-of content)))

(defn weakens-establishes?
  "Does editing a card from content `old` to content `new` remove an
   establishes check or lower its level?"
  [old new]
  (let [o (check-levels old) n (check-levels new)]
    (boolean
     (some (fn [[c l]]
             (let [l' (get n c)]
               (or (nil? l') (< (get triple/levels l' 0) (get triple/levels l 0)))))
           o))))

(defn- claimant?
  "Is the write's caller the card's claim holder or its lineage?"
  [content payload]
  (let [holder (some-> (claim/claim-of content) :owner)]
    (boolean
     (when holder
       (let [caller (some-> (or (:_caller_id payload)
                                (swallow/attempt ((requiring-resolve 'hive-mcp.context.request/current-caller-id))))
                            ((requiring-resolve 'hive-mcp.context.request/session-agent-id) nil))
             w      ((requiring-resolve 'hive-mcp.tools.kanban.claim/owner-key) caller)]
         (and w (attest/lineage? w holder (kt/content-val content :task-id nil))))))))

(defn weaken-refusal
  "nil, or the refusal of an edit that removes or weakens `establishes` on a
   card in doing or review written by its own claimant, unless steal_claim
   (F2). A non-claimant, or a card in todo or done, is allowed."
  [entry payload content-new]
  (when (triple/enabled?)
    (let [content (or (kt/entry-content entry) {})
          status  (pred/normalize-status (kt/content-val content :status "todo"))]
      (when (and (#{"doing" "review"} status)
                 (weakens-establishes? content content-new)
                 (claimant? content payload)
                 (not (#{true "true"} (:steal-claim? payload))))
        {:refused true :rule :establishes-weakened :task-id (:task-id payload) :path :declare
         :message (str "Card " (:task-id payload) " is " status " and its claimant may not remove or weaken"
                       " establishes (it would bypass the done guard); a non-claimant reviewer must write it,"
                       " or pass steal_claim=true")}))))

(defn- declaration-cofx
  "Coeffect `:kanban/declaration`: when the guards are on and the event
   carries a triple edit, the refusal of the content it would write (nil when
   sound): a declaration that can never be met, or the claimant weakening its
   own establishes on a card in doing or review (F2). nil otherwise, no read."
  [coeffects]
  (let [[_ payload] (:event coeffects)
        edit  (triple-edit payload)
        entry (:kanban/entry coeffects)
        newc  (when (and edit entry) (apply-triple-edit (or (kt/entry-content entry) {}) edit))]
    (assoc coeffects :kanban/declaration
           (when (and edit entry (triple/enabled?))
             (or (weaken-refusal entry payload newc)
                 (declaration-refusal (:task-id payload) newc (triple/default-ports)))))))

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
(m/=> triple-audit [:=> [:cat [:maybe :map] [:maybe :map]] [:maybe :map]])
(m/=> merge-triple-audit [:=> [:cat [:maybe :map] [:maybe :map] [:maybe :map]] [:maybe :map]])
(m/=> weakens-establishes? [:=> [:cat [:maybe :map] [:maybe :map]] :boolean])
(m/=> weaken-refusal [:=> [:cat [:maybe :map] [:maybe :map] [:maybe :map]] [:maybe :map]])
(m/=> register! [:=> [:cat] [:= true]])
