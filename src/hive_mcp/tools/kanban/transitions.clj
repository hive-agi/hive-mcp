(ns hive-mcp.tools.kanban.transitions
  "Pure functions computing kanban state transitions.

   Inputs: existing entry + target status + project context.
   Outputs: new content map, new tag vector, slim view, project-id extracted from tags.

   No side effects. Safe to property-test."
  (:require [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.memory.scope :as scope]
            [clojure.string :as str]
            [clojure.data.json :as json]
            [clojure.walk :as walk]
            [hive-mcp.tools.kanban.schema :as ks]
            [malli.core :as m]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.tools.kanban.phase-agents :as pa])
  (:import [java.time ZonedDateTime]
           [java.time.format DateTimeFormatter]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private timestamp-format
  (DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ssZ"))

(defn kanban-timestamp
  "ISO-8601 timestamp string for kanban created/started/completed fields."
  []
  (.format (ZonedDateTime/now) timestamp-format))

(defn content-val
  "Get value from a content map, trying keyword then string key, with default.
   Tolerates JSON-roundtripped maps where keys may be strings."
  [content k default]
  (if-let [v (get content k)]
    v
    (if-let [v2 (get content (name k))]
      v2
      default)))

(defn build-kanban-tags
  "Tag vector for a kanban entry: [\"kanban\" status \"priority-<p>\" scope]."
  [status priority project-id]
  (conj ["kanban" status (str "priority-" priority)]
        (scope/make-scope-tag project-id)))

(defn extract-project-id-from-tags
  "Pull the bare project id out of an entry's tag vector (drops the
   `scope:project:` prefix). Returns nil if no scope tag present."
  [entry]
  (some (fn [tag]
          (when-let [s (when (some? tag) (str tag))]
            (when (.startsWith ^String s "scope:project:")
              (subs s (count "scope:project:")))))
        (:tags entry)))

(defn task->slim
  "Project a kanban entry to its slim public shape."
  ([entry] (task->slim entry false))
  ([entry multi-project?]
   (let [content (:content entry)]
     (cond-> {:id (:id entry)
              :title    (content-val content :title nil)
              :status   (content-val content :status nil)
              :priority (content-val content :priority nil)}
       multi-project? (assoc :project (extract-project-id-from-tags entry))))))

(defn entry-content
  "Content map of a kanban entry. Map content passes through; a JSON-object
   string is decoded with keyword keys; anything else, including a string that
   does not decode to a map, is nil."
  [entry]
  (let [raw (:content entry)]
    (cond
      (map? raw) raw
      (string? raw) (let [v (swallow/attempt-ex (json/read-str raw :key-fn keyword))]
                      (when (map? v) v))
      :else nil)))

(defn task->detail
  "Project a kanban entry to its detail shape: the slim shape over the decoded
   content, plus :description when present and :context, with keyword keys at
   every depth, when it is a map. The slim shape of a map-content entry is
   exactly the slim keys of its detail."
  ([entry] (task->detail entry false))
  ([entry multi-project?]
   (let [content     (entry-content entry)
         description (content-val content :description nil)
         context     (content-val content :context nil)]
     (cond-> (task->slim (assoc entry :content content) multi-project?)
       (some? description) (assoc :description description)
       (map? context)      (assoc :context (walk/keywordize-keys context))))))

(defn compute-new-content
  "Pure: derive the new content map for a status transition.
   - `doing` stamps `:started`
   - `done`  stamps `:completed`
   Other transitions only update `:status`.

   `reset-context?` is the optional flag a move may carry (kanban update
   reset_context), as a tri-state:
     nil      KEEP whatever the card recorded. This is the default and what
              every INTERNAL transition does (a requires withdrawal, the
              port's transition!): a stamp written by an explicit user move
              must survive them;
     :clear   DROP `:reset-context` and `:reset-context-at` (a user status
              move that carries no flag: the flag describes THAT move);
     true     record `:reset-context true` + `:reset-context-at` now;
     false    record `:reset-context false`, no stamp.
   The flag is card DATA: the spawner that reads it is another card's work."
  ([content new-status] (compute-new-content content new-status nil))
  ([content new-status reset-context?]
   (let [now   (kanban-timestamp)
         set+  (fn [c k v] (-> c (dissoc (name k)) (assoc k v)))
         clear (fn [c] (dissoc c :reset-context :reset-context-at
                               (name :reset-context) (name :reset-context-at)))
         base  (cond-> (set+ (if (= :clear reset-context?) (clear (or content {})) (or content {}))
                             :status new-status)
                 (= new-status "doing") (set+ :started now)
                 (= new-status "done")  (set+ :completed now))]
     (case reset-context?
       true  (-> base (set+ :reset-context true) (set+ :reset-context-at now))
       false (set+ base :reset-context false)
       base))))

(defn compute-new-tags
  "Pure: derive the new tag vector for a status transition, MERGING onto the
   entry's `existing-tags`. Only the status tag is swapped and the priority
   tag reset to `priority`; every other tag — topical, agent attribution,
   extra scope tags — is preserved. The status tag is REPLACED, never
   unioned: no token of `pred/status-tag-set` other than `new-status`
   survives. Result is distinct, canonical tags first."
  [existing-tags new-status priority project-id]
  (let [kept (->> (or existing-tags [])
                  (filter string?)
                  (remove pred/status-tag-set)
                  (remove #(str/starts-with? % "priority-")))]
    (->> (concat ["kanban" new-status (str "priority-" priority)
                  (scope/make-scope-tag project-id)]
                 kept)
         distinct
         vec)))

(defn current-status [entry] (content-val (:content entry) :status "todo"))
(defn current-priority [entry] (content-val (:content entry) :priority "medium"))
(defn current-title [entry] (content-val (:content entry) :title nil))

(defn- scope-project-tag?
  "True when tag string starts with `scope:project:`."
  [tag]
  (and (some? tag)
       (.startsWith ^String (str tag) "scope:project:")))

(defn tag-deltas?
  "True when the ±tags delta asks for at least one tag to be added or removed."
  [{:keys [add-tags remove-tags]}]
  (boolean (or (seq add-tags) (seq remove-tags))))

(defn apply-tag-deltas
  "Pure: `tags` with the ±tags delta applied: the string `:add-tags` appended,
   then every `:remove-tags` member dropped, distinct, in order. Removal wins
   over addition, so adding and removing one tag leaves it out. Reserved tags
   are not checked here: the dispatch boundary refuses them
   (`pred/reserved-tags`). Shared by `retag-transition` and `edit-tags`."
  [tags {:keys [add-tags remove-tags]}]
  (let [remove-set (set (or remove-tags []))]
    (->> (filter string? (or add-tags []))
         (into (vec (or tags [])))
         (remove #(contains? remove-set %))
         distinct
         vec)))

(defn retag-transition
  "Pure: derive the tag-only mutation for a retag.

   With a non-blank `new-project-id` this is a SCOPE MOVE: every existing
   `scope:project:*` tag is stripped and the new scope spliced in.
   With a blank/nil `new-project-id` the entry keeps its current scope and
   only the `±tags` deltas apply, so a pure tag edit needs no project move.

   Preserves status, priority, content — only tags change.

   Returns {:old-project-id .. :new-project-id .. :old-tags .. :new-tags ..
            :status .. :priority .. :title ..}. When no move is requested
   `:new-project-id` equals `:old-project-id`."
  [entry new-project-id deltas]
  (let [old-tags    (vec (or (:tags entry) []))
        old-pid     (extract-project-id-from-tags entry)
        status      (current-status entry)
        priority    (current-priority entry)
        title       (current-title entry)
        move?       (not (str/blank? (str new-project-id)))
        target-pid  (if move? new-project-id old-pid)
        base        (if move?
                      (conj (filterv (complement scope-project-tag?) old-tags)
                            (scope/make-scope-tag new-project-id))
                      old-tags)
        new-tags    (apply-tag-deltas base deltas)]
    {:old-project-id old-pid
     :new-project-id target-pid
     :old-tags       old-tags
     :new-tags       new-tags
     :status         status
     :priority       priority
     :title          title}))

(defn reprioritize-tags
  "Pure: swap the `priority-*` tag for `priority`, leaving every other tag
   untouched. Distinct, priority tag first."
  [existing-tags priority]
  (->> (or existing-tags [])
       (filter string?)
       (remove #(str/starts-with? % "priority-"))
       (cons (str "priority-" priority))
       distinct
       vec))

(defn- put-field
  "Assoc `k` and drop its JSON-roundtripped string twin, so `content-val`
   cannot read a stale value through the string key."
  [content k v]
  (-> content (dissoc (name k)) (assoc k v)))

(m/=> put-field [:=> [:cat :map :keyword :any] :map])

(defn append-description
  "Pure: `current` description with the non-blank `addition` appended after a
   blank line. A blank/nil `addition` leaves `current` standing; a blank/nil
   `current` yields the addition alone. Unlike `description=` (a full replace)
   this never loses the existing text."
  [current addition]
  (if (and (string? addition) (not (str/blank? addition)))
    (if (and (string? current) (not (str/blank? current)))
      (str current "\n\n" addition)
      addition)
    current))

(def description-history-limit
  "How many replaced descriptions a card keeps in `:description-history`."
  20)

(defn description-history
  "The card's `:description-history` as a vector of keyword-keyed revision
   maps, oldest first. Tolerates JSON-roundtripped (string-keyed) content."
  [content]
  (let [h (content-val content :description-history nil)]
    (if (sequential? h)
      (mapv (fn [rev] (if (map? rev) (walk/keywordize-keys rev) {:description rev})) h)
      [])))

(defn push-description-history
  "Pure: `history` with `old-desc` appended as a revision stamped `at` and,
   when given, `agent-id`. Keeps the newest `description-history-limit`
   revisions. A blank `old-desc` leaves `history` unchanged."
  [history old-desc at agent-id]
  (if (and (string? old-desc) (not (str/blank? old-desc)))
    (let [rev (cond-> {:description old-desc :replaced-at at}
                (and (string? agent-id) (not (str/blank? agent-id))) (assoc :agent agent-id))
          h   (conj (vec history) rev)]
      (vec (take-last description-history-limit h)))
    (vec history)))

(defn edit-transition
  "Pure: derive the content edit for a task. A field is edited only when
   `edits` carries a non-blank string for it; anything else leaves the
   current value standing. Status, scope and every other tag are preserved.

   `:append-description` is applied AFTER `:description`: it extends the
   description that results (the replaced one when both are given, else the
   current one), so history can grow without being rewritten.

   When `:description` replaces a non-blank description, the old text is
   pushed onto `:description-history` (oldest first, bounded by
   `description-history-limit`) with `:replaced-at` (`:at` in `edits`, else
   now) and `:agent` (`:agent-id` in `edits`), so a replace is never a loss.
   An append alone keeps the old text inside the new one and records nothing.

   `:phase-agents` is the per-phase agent profile map
   (`phase-agents/PhaseAgents`): the edit carries one only when it is a VALID
   value (`phase-agents/valid?`), written normalised (keyword phase keys);
   an invalid value is refused at the boundary, and here it leaves the card's
   field standing rather than storing a shape nothing can read.

   `:new-tags` is nil unless the priority changed. Priority lives in BOTH
   the content map and a `priority-*` tag — `kanban get` reads content while
   `kanban list :priority` filters on the tag — so an edit that moves one
   without the other makes a task answer differently depending on which
   command found it.

   Returns {:old-title .. :new-title .. :old-priority .. :new-priority ..
            :changed #{:title :description :priority :phase-agents}
            :new-content .. :new-tags ..}."
  [entry edits]
  (let [content   (or (:content entry) {})
        pick      (fn [k current]
                    (let [v (get edits k)]
                      (if (and (string? v) (not (str/blank? v))) v current)))
        old-title (current-title entry)
        old-desc  (content-val content :description nil)
        old-prio  (current-priority entry)
        new-title (pick :title old-title)
        new-desc  (append-description (pick :description old-desc)
                                      (get edits :append-description))
        new-prio  (pick :priority old-prio)
        new-pa    (pa/shape (get edits :phase-agents))
        old-pa    (pa/declared content)
        changed   (cond-> #{}
                    (not= new-title old-title) (conj :title)
                    (not= new-desc old-desc)   (conj :description)
                    (not= new-prio old-prio)   (conj :priority)
                    (and new-pa (not= new-pa old-pa)) (conj :phase-agents))
        replaced? (and (changed :description)
                       (not= old-desc (pick :description old-desc))
                       (string? old-desc) (not (str/blank? old-desc)))
        new-content (cond-> content
                      (changed :title)       (put-field :title new-title)
                      (changed :description) (put-field :description new-desc)
                      replaced?              (put-field :description-history
                                                        (push-description-history
                                                         (description-history content)
                                                         old-desc
                                                         (or (get edits :at) (kanban-timestamp))
                                                         (get edits :agent-id)))
                      (changed :priority)    (put-field :priority new-prio)
                      (changed :phase-agents) (put-field :phase-agents new-pa))]
    {:old-title    old-title
     :new-title    new-title
     :old-priority old-prio
     :new-priority new-prio
     :changed      changed
     :new-content  new-content
     :new-tags     (when (changed :priority)
                     (reprioritize-tags (:tags entry) new-prio))}))

;; -----------------------------------------------------------------------------
;; Edit steps: an edit (and the edit half of an update) is the pipeline
;;   edit-transition -> edit-tags -> edit-changed -> edit-audit   (edit-plan)
;; Every step is pure and answers a value object of hive-mcp.tools.kanban.schema.
;; -----------------------------------------------------------------------------

(defn edit-tags
  "Pure: the tag vector an edit writes, or nil when it writes none. The ±tags
   delta applies over the priority-moved tags (`edit-transition`'s :new-tags)
   when the priority moved, else over the entry's own, so a verdict tag and a
   priority change land in ONE commit (RUN-LEDGER-3). Without a delta this is
   `new-tags` unchanged."
  [entry new-tags deltas]
  (if (tag-deltas? deltas)
    (apply-tag-deltas (or new-tags (vec (:tags entry))) deltas)
    new-tags))

(defn edit-changed
  "Pure: every field an edit changed: the content fields `edit-transition`
   found, plus :tags when a ±tags delta actually moved the tag vector (a delta
   that adds a tag already present is no change)."
  [entry field-changes new-tags deltas]
  (cond-> (set field-changes)
    (and (tag-deltas? deltas) (not= new-tags (vec (:tags entry)))) (conj :tags)))

(defn tag-diff
  "Pure: the audit diff from `old-tags` to `new-tags`: the tags that landed and
   the tags that left, each in its own side's order."
  [old-tags new-tags]
  {:added-tags   (vec (remove (set old-tags) new-tags))
   :removed-tags (vec (remove (set new-tags) old-tags))})

(defn edit-audit
  "Pure: the `:data` of an edit's `:kanban-edit` audit record, or nil when
   nothing changed, so a no-op edit leaves no audit noise. `edit` is the
   `edit-transition` result. Carries the `tag-diff` when the tags changed, so
   the trail can reconstruct a verdict change."
  [entry {:keys [old-title new-title old-priority new-priority]} changed new-tags]
  (when (seq changed)
    (cond-> {:changed      (vec (sort (map name changed)))
             :old-title    old-title
             :new-title    new-title
             :old-priority old-priority
             :new-priority new-priority}
      (contains? changed :tags) (merge (tag-diff (:tags entry) new-tags)))))

(defn edit-plan
  "Pure: the edit of `entry` by `edits` (`edit-transition`'s fields) and the
   ±tags `deltas`, as the values its effects are built from:
   {:new-content :new-tags :changed :audit}. :new-tags is nil when the edit
   writes no tags, :audit nil when nothing changed."
  [entry edits deltas]
  (let [{:keys [new-content] :as edit} (edit-transition entry edits)
        new-tags (edit-tags entry (:new-tags edit) deltas)
        changed  (edit-changed entry (:changed edit) new-tags deltas)]
    {:new-content new-content
     :new-tags    new-tags
     :changed     changed
     :audit       (edit-audit entry edit changed new-tags)}))

(defn transition
  "Pure: derive {:old-status :new-status :new-content :new-tags :title :project-id}.
   Caller supplies project-id (typically from coeffect). Tags MERGE onto the
   entry's existing tags — see compute-new-tags.

   `reset-context?` is the optional flag a move carries (kanban update
   reset_context): true records `:reset-context true` + `:reset-context-at`
   in the new content, false records `:reset-context false`, nil records
   nothing (see `compute-new-content`)."
  ([entry new-status project-id] (transition entry new-status project-id nil))
  ([entry new-status project-id reset-context?]
   (let [new-status (pred/normalize-status new-status)
         old-status (current-status entry)
         priority   (current-priority entry)
         title      (current-title entry)]
     {:old-status  old-status
      :new-status  new-status
      :priority    priority
      :title       title
      :project-id  project-id
      :new-content (compute-new-content (:content entry) new-status reset-context?)
      :new-tags    (compute-new-tags (:tags entry) new-status priority project-id)})))

(defn sort-by-priority-then-created
  "Stable order: priority asc, then id asc (id encodes creation timestamp)."
  [tasks]
  (sort (fn [a b]
          (let [pa (get pred/priority-order
                        (content-val a :priority "medium") 1)
                pb (get pred/priority-order
                        (content-val b :priority "medium") 1)]
            (if (zero? (compare pa pb))
              (compare (str (:id a)) (str (:id b)))
              (compare pa pb))))
        tasks))

(defn effective-dir
  "Resolve directory: explicit > current request context."
  [directory current-directory-fn]
  (or directory (current-directory-fn)))

;; ============================================================
;; List filter predicates (token-budget filters for list-slim*)
;; ============================================================

(defn substring-ci?
  "Case-insensitive substring match. Nil-safe."
  [needle haystack]
  (boolean (and needle haystack
                (str/includes? (str/lower-case (str haystack))
                               (str/lower-case (str needle))))))

(defn entry-matches-query?
  "True iff `q` (case-insensitive substring) appears in entry's title or
   description. Blank/nil query => match all."
  [entry q]
  (or (nil? q) (and (string? q) (str/blank? q))
      (let [content (:content entry)
            title   (content-val content :title "")
            desc    (content-val content :description "")]
        (or (substring-ci? q title)
            (substring-ci? q desc)))))

(defn entry-tags-match?
  "True iff entry's tags satisfy `extra-tags` under `mode`.
   mode = :all (every tag present, AND) | :any (at least one, OR).
   Empty/nil extra-tags => match all."
  [entry extra-tags mode]
  (if (empty? extra-tags)
    true
    (let [entry-tags (set (:tags entry))]
      (case mode
        :any (boolean (some #(contains? entry-tags %) extra-tags))
        ;; default :all
        (every? #(contains? entry-tags %) extra-tags)))))

(defn entry-priority?
  "True iff entry's priority equals `priority`. Nil priority => match all."
  [entry priority]
  (or (nil? priority)
      (= priority (content-val (:content entry) :priority nil))))

(defn entry-after-ts?
  "True iff the entry's timestamp for `kind` (:created or :updated) is
   strictly greater than `threshold` (ISO-8601 string compare).
   Nil threshold => match all.

   Source order:
   - :created  → content :created, then top-level :created
   - :updated  → top-level :updated, content :updated, content :started, content :completed"
  [entry kind threshold]
  (or (nil? threshold)
      (let [content (:content entry)
            ts (case kind
                 :created (or (content-val content :created nil)
                              (:created entry))
                 :updated (or (:updated entry)
                              (content-val content :updated nil)
                              (content-val content :started nil)
                              (content-val content :completed nil))
                 nil)]
        (boolean (and ts
                      (pos? (compare (str ts) (str threshold))))))))

(defn paginate
  "Skip `offset` then take `limit`. Both optional, both positive numbers
   when provided."
  [coll offset limit]
  (cond->> coll
    (and (number? offset) (pos? offset)) (drop offset)
    (and (number? limit)  (pos? limit))  (take limit)))

(defn project-fields
  "Project a task map down to a subset of fields. `fields` is a seq of
   strings or keywords; nil/empty returns the task untouched."
  [task fields]
  (if (or (nil? fields) (empty? fields))
    task
    (select-keys task (mapv #(if (keyword? %) % (keyword (name %))) fields))))

(defn post-filters?
  "True iff any clojure-side filter (post-store-fetch) is in play. Used
   to bump the store fetch window so narrow matches aren't truncated by
   the default active-task cap."
  [{:keys [query priority created_after updated_after
           tags tag_match offset limit fields]}]
  (boolean (or (and (string? query) (not (str/blank? query)))
               priority
               created_after
               updated_after
               (and (or (= tag_match "any") (= tag_match :any)) (seq tags))
               offset
               limit
               (seq fields))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Supplier
  "A zero-arg directory supplier (`ctx/current-directory`)."
  [:fn {:gen/elements [(constantly nil) (constantly "/tmp/proj")]} ifn?])

(m/=> kanban-timestamp [:=> [:cat] ks/KanbanTimestamp])
(m/=> content-val [:=> [:cat :any :keyword :any] :any])
(m/=> build-kanban-tags [:=> [:cat [:maybe :string] :any [:maybe :string]] [:vector [:maybe :string]]])
(m/=> extract-project-id-from-tags [:=> [:cat ks/MaybeEntry] [:maybe :string]])
(m/=> task->slim [:function
                  [:=> [:cat ks/EntryIn] ks/SlimTask]
                  [:=> [:cat ks/EntryIn :any] ks/SlimTask]])
(m/=> entry-content [:=> [:cat ks/MaybeEntry] [:maybe [:map-of :any :any]]])
(m/=> task->detail [:function
                    [:=> [:cat ks/EntryIn] ks/DetailTask]
                    [:=> [:cat ks/EntryIn :any] ks/DetailTask]])
(m/=> compute-new-content [:=> [:cat [:maybe [:map-of :any :any]] [:maybe :string]] [:map-of :any :any]])
(m/=> compute-new-tags [:=> [:cat ks/TagsIn [:maybe :string] :any [:maybe :string]] [:vector [:maybe :string]]])
(m/=> current-status [:=> [:cat ks/MaybeEntry] :any])
(m/=> current-priority [:=> [:cat ks/MaybeEntry] :any])
(m/=> current-title [:=> [:cat ks/MaybeEntry] :any])
(m/=> retag-transition [:=> [:cat ks/EntryIn [:maybe :string] ks/RetagOpts] ks/RetagResult])
(m/=> reprioritize-tags [:=> [:cat ks/TagsIn :any] ks/StringTags])
(m/=> append-description [:=> [:cat :any [:maybe :string]] :any])
(m/=> description-history [:=> [:cat [:maybe [:map-of :any :any]]] [:vector :map]])
(m/=> push-description-history [:=> [:cat [:maybe [:sequential :any]] :any :any :any] [:vector :map]])
(m/=> edit-transition [:=> [:cat ks/EntryIn ks/Edits] ks/EditResult])
(m/=> tag-deltas? [:=> [:cat ks/TagDeltas] :boolean])
(m/=> apply-tag-deltas [:=> [:cat ks/TagsIn ks/TagDeltas] ks/DeltaTags])
(m/=> edit-tags [:=> [:cat ks/EntryIn [:maybe ks/StringTags] ks/TagDeltas] [:maybe ks/DeltaTags]])
(m/=> edit-changed [:=> [:cat ks/EntryIn ks/FieldChanges [:maybe ks/DeltaTags] ks/TagDeltas]
                    ks/EditChanged])
(m/=> tag-diff [:=> [:cat ks/TagsIn [:maybe ks/DeltaTags]] ks/TagDiff])
(m/=> edit-audit [:=> [:cat ks/EntryIn ks/EditResult ks/EditChanged [:maybe ks/DeltaTags]]
                  [:maybe ks/EditAudit]])
(m/=> edit-plan [:=> [:cat ks/EntryIn ks/Edits ks/TagDeltas] ks/EditPlan])
(m/=> transition [:=> [:cat ks/EntryIn [:maybe :string] [:maybe :string]] ks/TransitionResult])
(m/=> sort-by-priority-then-created [:=> [:cat [:maybe [:sequential ks/Task]]] [:sequential ks/Task]])
(m/=> effective-dir [:=> [:cat [:maybe :string] Supplier] [:maybe :string]])
(m/=> substring-ci? [:=> [:cat [:maybe :string] :any] :boolean])
(m/=> entry-matches-query? [:=> [:cat ks/EntryIn [:maybe :string]] :boolean])
(m/=> entry-tags-match? [:=> [:cat ks/EntryIn ks/TagsIn [:maybe [:or :keyword :string]]] :boolean])
(m/=> entry-priority? [:=> [:cat ks/EntryIn [:maybe :string]] :boolean])
(m/=> entry-after-ts? [:=> [:cat ks/EntryIn :keyword [:maybe :string]] :boolean])
(m/=> paginate [:=> [:cat [:maybe [:sequential :any]] :any :any] [:maybe [:sequential :any]]])
(m/=> project-fields [:=> [:cat [:maybe [:map-of :any :any]] ks/Fields] [:maybe [:map-of :any :any]]])
(m/=> post-filters? [:=> [:cat ks/ListParams] :boolean])