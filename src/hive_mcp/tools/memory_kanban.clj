(ns hive-mcp.tools.memory-kanban
  "MCP handlers for kanban tasks. Pure orchestration delegates to:

   - hive-mcp.tools.kanban.predicates  — status enums + entry shape
   - hive-mcp.tools.kanban.transitions — pure derivation of new state
   - hive-mcp.tools.kanban.events      — event-driven move semantics

   Status transitions are SOFT: moving to `done` retags the entry as
   `done` (status field + tag) and stamps `:completed`, but the memory
   entry id and KG edges are preserved.

   Hard delete remains available via the explicit `delete*` path for
   duplicates / cancellations."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.memory.temporal :as temporal]
            [hive-mcp.project.tree :as tree]
            [hive-mcp.swarm.datascript :as ds]
            [hive-mcp.tools.core :as core :refer [mcp-json mcp-error]]
            [hive-mcp.tools.kanban.attachments :as attachments]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.events :as kanban-events]
            [hive-mcp.tools.kanban.predicates :as kp]
            [hive-mcp.tools.kanban.transitions :as kt]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.memory.core :refer [with-store]]
            [hive-mcp.tools.memory.crud :as mem-crud]
            [hive-mcp.tools.memory.format :as fmt]
            [hive-mcp.tools.memory.scope :as scope]
            [hive-mcp.tools.memory.search :as mem-search]
            [hive-mcp.protocols.memory :as proto]
            [hive-mcp.knowledge-graph.edges :as kg-edges]
            [taoensso.timbre :as log]
            [hive-mcp.tools.kanban.filters :as kf]
            [hive-mcp.vectordb.kanban-facade :as kanban-facade]
            [hive-mcp.tools.memory-kanban.query :as query]
            [hive-mcp.session.current :as session]
            [malli.core :as m]
            [hive-mcp.tools.kanban.update :as kanban-update]
            [hive-mcp.tools.kanban.children :as children]
            [hive-mcp.tools.kanban.create-scope :as create-scope]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.presence.hooks :as presence-hooks]
            [hive-mcp.tools.kanban.phase-agents :as pa]
            [hive-mcp.tools.kanban.triple-decl :as decl]
            [hive-mcp.tools.memory.card-boundary :as card-boundary]
            [hive-mcp.tools.kanban.handover :as handover]
            [hive-mcp.tools.kanban.triple-attest :as attest]))

(declare query-kanban-entries resolve-project-ids-with-descendants effective-dir stats* filter-kanban-by-tags list-slim*)
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; ============================================================
;; Result DSL boundary
;; ============================================================

(defn- safe-call
  "Execute thunk f, catch exceptions as MCP errors."
  [category f]
  (try (f)
       (catch Exception e
         (log/error e (str (name category) " failed"))
         (mcp-error (.getMessage e)))))

(m/=> safe-call [:=> [:cat :keyword ifn?] core/McpResponse])

;; ============================================================
;; Movement tracking — used by create + delete paths
;; (move uses the event-driven path which handles tracking itself)
;; ============================================================

(defn- track-movement!
  "Record a kanban status transition for wrap harvest. Non-fatal.

   Stamps the writing session's id so a scoped wrap can tell whose row it is
   (see tools.kanban.effects/track-movement!). Kanban 20260915164015-7e057e5b."
  [{:keys [task-id title from to project-id]}]
  (try
    (ds/register-kanban-movement!
     {:task-id task-id :title title :from from :to to :project-id project-id
      :session-id (swallow/attempt (session/session-id {:project-id project-id}))})
    (catch Exception e
      (log/debug "track-movement! failed (non-fatal):" (.getMessage e)))))

;; ============================================================
;; Idempotency-key (b+ retry safety)
;;
;; Without this, re-running a wrap-ceremony DSL batch after a transient
;; failure mints fresh kanban ids for every `b+` and pollutes the board
;; with duplicates. Memory `m+` is dedup'd by content-hash; this gives
;; `b+` the same retry-safe property.
;;
;; The key is carried as a tag (`idempotency:<key>`) on the entry. A
;; create call with an idempotency-key first looks up an existing entry
;; carrying that tag in the same project scope; if found, returns its
;; id verbatim (no second write). If not found, the new entry is
;; tagged so the next retry within TTL hits.
;; ============================================================

(defn- idempotency-tag
  "Build the canonical tag string for an idempotency key. Returns nil
   when the key is blank — keeps the no-key path zero-overhead."
  [k]
  (when (and k (string? k) (not (str/blank? k)))
    (str "idempotency:" k)))

(defn- normalize-idempotency-key
  "Pull the idempotency key from any of the accepted param shapes
   (`:idempotency_key`, `:idempotency-key`, `:idk`). Returns the
   string or nil. Centralised so the DSL surface and direct callers
   stay symmetric."
  [params]
  (or (:idempotency_key params)
      (:idempotency-key params)
      (:idk params)))

(defn- find-by-idempotency-key
  "Return the id of an existing kanban entry tagged with
   `idempotency:<key>` in `project-id`'s scope, or nil. Wraps the
   facade in `safe-call`-style rescue so a transient backend failure
   never breaks the create path — a missed lookup degrades to
   'create as if no key', which is the same behaviour the caller
   would have got pre-feature."
  [idem-key project-id]
  (when-let [tag (idempotency-tag idem-key)]
    (try
      (let [results (kanban-facade/query-entries
                     :type             "note"
                     :tags             ["kanban" tag]
                     :project-id       project-id
                     :limit            1
                     :include-expired? false)]
        (some-> (first results) :id))
      (catch Throwable t
        (log/debug "idempotency lookup failed (non-fatal):" (ex-message t))
        nil))))

;; ============================================================
;; Descendant aggregation (HCR Wave 5)
;; ============================================================

;; ============================================================
;; Pure operations
;; ============================================================

(defn create-description
  "The card body of a kanban create: :description, else a non-blank string
   :content. `content` is the multi DSL's body alias for memory add; a kanban
   create that received it used to drop the body while reporting success
   (kanban 20260921210947-5c988302)."
  [{:keys [description content]}]
  (or description
      (when (and (string? content) (not (str/blank? content))) content)))

(defn phase-agents-param
  "The :phase-agents of a kanban create/update request: the advertised snake
   `phase_agents` param (the name in the tool schema, like every sibling),
   else the kebab `:phase-agents` a direct Clojure caller passes (the key the
   content map stores). nil when neither is present, so absent stays absent
   rather than becoming an empty map."
  [{:keys [phase_agents] :as params}]
  (or phase_agents (:phase-agents params)))

(m/=> phase-agents-param [:=> [:cat [:maybe :map]] :any])

(defn reset-context-param
  "The :reset_context of a kanban move request, in either spelling: the
   advertised snake `reset_context`, else the kebab `:reset-context`. nil when
   absent (a move that asks for no reset)."
  [{:keys [reset_context] :as params}]
  (or reset_context (:reset-context params)))

(m/=> reset-context-param [:=> [:cat [:maybe :map]] :any])

(defn validate-create-params!
  "Stage 1 of kanban create: reject a blank title, an unknown status or an
   invalid :phase-agents value by throwing a :validation-error ex-info. Returns
   nil when the params are valid. `phase_agents` (snake) and `:phase-agents`
   (kebab) name the same field (see `phase-agents-param`)."
  [{:keys [title status] :as params}]
  (when (or (nil? title) (and (string? title) (str/blank? title)))
    (throw (ex-info "Kanban task requires a non-empty title" {:type :validation-error})))
  (when (and status (not (kp/valid-status? (kp/normalize-status status))))
    (throw (ex-info (str "Invalid kanban status: " (pr-str status)
                         ". Must be one of " kp/valid-statuses
                         " (aliases: " (keys kp/status-enum->tag) ")")
                    {:type :validation-error})))
  (let [phase-agents (phase-agents-param params)]
    (when (and (some? phase-agents) (not (pa/valid? phase-agents)))
      (throw (ex-info (str "Invalid :phase-agents: " (pr-str phase-agents)
                           ". Expected a map of phase keyword -> {:provider :model :effort :presets :role}"
                           " or {:profile/ref <keyword or memory id>}")
                      {:type :validation-error
                       :explain (pa/explain phase-agents)}))))
  nil)

(m/=> validate-create-params! [:=> [:cat :map] :nil])

(defn resolve-create-priority
  "Priority precedence: explicit :priority param > a priority-{high,medium,low}
   tag in :tags (the priority-* tag convention audit cards already use) > medium."
  [priority tags]
  (or priority
      (some (fn [t]
              (when (and (string? t) (str/starts-with? t "priority-"))
                (let [p (subs t 9)]
                  (when (#{"high" "medium" "low"} p) p))))
            tags)
      "medium"))

(m/=> resolve-create-priority [:=> [:cat [:maybe :string] [:maybe [:sequential :any]]] :string])

(defn create-extra-tags
  "Caller-supplied tags (e.g. wave:N from plan-to-kanban, epic:foo) to merge with
   the standard kanban tag set. priority-* and scope:project:* are stripped: the
   former is canonicalized via :priority and re-emitted by build-kanban-tags, the
   latter is owned by the resolved project scope. Non-sequential tags yield [].
   Audit kanban 20260429203429: :tags used to be silently dropped."
  [tags]
  (if (sequential? tags)
    (into [] (comp (filter string?)
                   (remove #(or (str/starts-with? % "priority-")
                                (str/starts-with? % "scope:project:"))))
          tags)
    []))

(m/=> create-extra-tags [:=> [:cat :any] [:vector :string]])

(defn create-card-content
  "The kanban card payload map (serialized to JSON as the entry content).
   `now` is the creation timestamp, injected so the stage stays pure. A card
   triple (:requires, :establishes, :sha) is carried only when given, and
   :phase-agents only when it is a valid value (the boundary refuses an
   invalid one)."
  [{:keys [title status priority context description now requires establishes sha phase-agents]}]
  (let [profiles (pa/shape phase-agents)]
    (cond-> {:task-type "kanban" :title title :status status
             :priority priority :created now
             :started nil :context context}
      description       (assoc :description description)
      (seq requires)    (assoc :requires (vec requires))
      (seq establishes) (assoc :establishes (vec establishes))
      (and (string? sha) (not (str/blank? sha))) (assoc :sha sha)
      (some? profiles)  (assoc :phase-agents profiles))))

(m/=> create-card-content [:=> [:cat :map] :map])
(m/=> create-triple-refusal [:function
                             [:=> [:cat :map :map] [:maybe :map]]
                             [:=> [:cat :map :map [:maybe :map]] [:maybe :map]]])

(defn create-card-tags
  "Full tag vector of a new card: standard kanban tags, caller extras, and the
   idempotency tag when a key was supplied. Distinct, order-preserving."
  [status priority project-id extra-tags idem-tag]
  (vec (distinct (concat (kt/build-kanban-tags status priority project-id)
                         extra-tags
                         (when idem-tag [idem-tag])))))

(m/=> create-card-tags [:=> [:cat :any :any :any [:maybe [:sequential :string]] [:maybe :string]] [:vector :any]])

(defn- resolve-create-context
  "Collect stage: every ambient read a create needs (caller directory, agent,
   project scope, idempotency lookup), resolved once into a plain map."
  [{:keys [agent_id tags status priority] :as params}]
  (let [eff-dir    (ctx/resolve-caller-directory params)
        project-id (or (create-scope/explicit-project-id params)
                       (scope/get-current-project-id eff-dir))
        idem-key   (normalize-idempotency-key params)]
    {:eff-dir     eff-dir
     ;; HCR: explicit :directory > :_caller_cwd (bb-mcp session pwd) >
     ;; request-ctx > server user.dir.
     :eff-agent   (or agent_id (ctx/current-agent-id) (System/getenv "CLAUDE_SWARM_SLAVE_ID"))
     :priority    (resolve-create-priority priority tags)
     :status      (or (kp/normalize-status status) "todo")
     :project-id  project-id
     :idem-key    idem-key
     ;; A tagged entry already in this project scope short-circuits the write,
     ;; making `b+` safe to re-run in a partially-failed wrap-ceremony batch.
     :existing-id (find-by-idempotency-key idem-key project-id)}))

(defn create-triple-refusal
  "The card-triple guard on a create: a declaration that can never be met
   (`decl/declaration-refusal`) is refused in any status; a card created into
   doing needs its :requires met, one created into done needs evidence for
   every check it :establishes, exactly as a move there would. nil when
   allowed (always when the guards are off). `ports` defaults to the live
   reads.

   The guard judges the card under `:card-id` of `cctx`, or \"(new card)\"
   when none is given: a card that does not exist yet was named by no spawn,
   so no writer's record can carry its id (review defect F)."
  ([params cctx] (create-triple-refusal params cctx nil))
  ([{:keys [requires establishes sha]} {:keys [status card-id]} ports]
   (let [entry {:id     (or card-id "(new card)")
                :content (cond-> {:task-type "kanban" :status "todo"}
                           (seq requires)    (assoc :requires (vec requires))
                           (seq establishes) (assoc :establishes (vec establishes))
                           sha               (assoc :sha sha))
                :tags  []}
         event [:kanban/move {:new-status status :sha sha}]
         ctx   (if ports (triple/ctx-for entry event ports) (triple/ctx-for entry event))]
     (or (decl/declaration-refusal "(new card)" (:content entry) (or ports (triple/default-ports)))
         (triple/refusal {:task-id "(new card)" :path :create :new-status status :ctx ctx})))))

(defn- persist-card!
  "Persist a validated card through the memory write pipeline. The internal
   binding is not a tool argument; only the kanban path may create cards.
   With the guards on, the card's `:creator` is signed for `:card-id` from the
   verified caller (`attest/sign-slot`, `attest/writer-record`), when that
   caller is attributable."
  [{:keys [title] :as params}
   {:keys [eff-dir eff-agent priority status project-id idem-key card-id]}]
  (let [triple? (triple/enabled?)
        creator (when (and triple? card-id)
                  (when-let [r (attest/writer-record (attest/verified-agent))]
                    (attest/sign-slot card-id "creator" r)))
        content (cond-> (create-card-content
                         {:title title :status status :priority priority
                          :context (:context params) :description (create-description params)
                          :requires (when triple? (:requires params))
                          :establishes (when triple? (:establishes params))
                          :sha (when triple? (:sha params))
                          :phase-agents (phase-agents-param params) :now (kt/kanban-timestamp)})
                  creator (assoc :creator creator))
        tags (create-card-tags status priority project-id
                               (create-extra-tags (:tags params))
                               (idempotency-tag idem-key))
        crud-result (binding [card-boundary/*kanban-create?* true]
                      (mem-crud/handle-add {:type "note"
                                            :content (json/write-str content)
                                            :tags tags :directory eff-dir
                                            :agent_id eff-agent :duration "permanent"
                                            :knowledge_gaps []
                                            :reserved_id (:reserved_id params)
                                            :store-key (kanban-facade/active-key)}))]
    (log/info "kanban-create result:" crud-result)
    (if (:isError crud-result)
      crud-result
      (do (track-movement! {:task-id (or (:text crud-result) "unknown")
                            :title title :from nil :to status :project-id project-id})
          {:type "text" :text (:text crud-result)}))))

(defn- retry-create-hit?
  "The stored card a `kanban create` carrying `:reserved_id` would duplicate:
   the id's entry when the store already holds it. nil when no reserved_id is
   given or nothing is stored under it."
  [{:keys [reserved_id]}]
  (when (and (string? reserved_id) (not (str/blank? reserved_id)))
    (or (swallow/attempt (kanban-facade/get-entry-by-id reserved_id))
        (swallow/attempt (proto/get-entry (proto/get-store (kanban-facade/active-key)) reserved_id))
        (swallow/attempt (proto/get-entry (proto/get-store) reserved_id)))))

(defn- card-title
  "The title a stored entry declares when it IS a kanban card (`:task-type`
   \"kanban\" in its decoded content, or the `kanban` tag), or nil for an
   entry that is no card. Tolerates JSON-roundtripped string keys."
  [entry]
  (when entry
    (let [content (kt/entry-content entry)
          card?   (or (kp/kanban-task-type? content)
                      (some #{"kanban"} (:tags entry)))]
      (when card?
        (some-> (kt/content-val content :title nil) str)))))

(defn- stored-create-answer
  "The answer of a create retried with its `reserved_id` whose card already
   landed: the stored card's receipt, as the first create answered it, with
   nothing written. The stored entry is answered ONLY when it is a kanban card
   with the same `title`: anything else under that id is another entry, and a
   retry of a create must not report it as the card it never wrote (review
   defect E). nil when there is nothing stored under the id."
  [entry title]
  (when entry
    (when (= (some-> title str) (card-title entry))
      (core/mcp-json (fmt/entry->receipt entry)))))

(defn- refused-reserved-id
  "The refusal of a create whose `reserved_id` is already stored as something
   that is NOT the card this call would write: an entry under that id with
   another title, or an entry that is no kanban card. It names the id and
   writes nothing (review defect E)."
  [params entry]
  (when entry
    (when-not (stored-create-answer entry (:title params))
      (mcp-error (str "kanban create: reserved_id " (:reserved_id params)
                      " is already taken by an entry that is not this card ("
                      (if-let [t (card-title entry)]
                        (str "a kanban card titled " (pr-str t))
                        "not a kanban card")
                      "). Nothing was written; pass another reserved_id, or read that entry"
                      " with `kanban get task_id=" (:reserved_id params) "`.")))))

(defn- create*
  "Create a kanban card: validate -> collect context -> (idempotency hit |
   stored reserved_id | card-triple guard | persist). Each stage is a small
   named fn; this is the pipeline. A create retried with a `:reserved_id` the
   store already holds answers the stored card, and writes nothing, ONLY when
   that entry is a card with the same title; anything else under that id is
   refused, naming the id (review defect E). A card created straight into
   doing or done passes the same guard as a move there
   (`create-triple-refusal`). With the guards on the card's `:creator` is
   signed for the id it is written under (reserved before the write)."
  [params]
  (validate-create-params! params)
  (let [{:keys [existing-id idem-key] :as cctx} (resolve-create-context params)]
    (if existing-id
      (do
        (log/info "kanban-create idempotency hit — returning existing id"
                  {:idempotency-key idem-key :id existing-id})
        {:type "text" :text existing-id})
      (let [stored (retry-create-hit? params)]
        (if-let [hit (stored-create-answer stored (:title params))]
          hit
          (if-let [refusal (refused-reserved-id params stored)]
            refusal
            (if-let [refused (create-triple-refusal params cctx)]
              (mcp-error (:message refused))
              (let [id (or (when (and (string? (:reserved_id params))
                                      (not (str/blank? (:reserved_id params))))
                             (:reserved_id params))
                           (swallow/attempt (proto/generate-id)))]
                (persist-card! (cond-> params id (assoc :reserved_id id))
                               (assoc cctx :card-id id))))))))))

(defn- live-child-deps
  "Production reads for `children/open-children`: the KG edge queries and a
   kanban-store-first entry lookup."
  []
  {:edges-from kg-edges/get-edges-from
   :edges-to   kg-edges/get-edges-to
   :get-entry  (fn [id]
                 (or (swallow/attempt (kanban-facade/get-entry-by-id id))
                     (swallow/attempt (proto/get-entry (proto/get-store) id))))})

(defn with-open-children
  "When `new-status` is done, attach the card's open KG children to the slim
   view as :open_children plus a :hint, so the caller can close or re-parent
   them. Advisory only: callers attach it AFTER the move committed, so the
   hint says the card moved; it never claims nothing changed (tool-friction
   20261103111352-281e0c13). Read-only and non-fatal: a failed lookup returns
   `slim` unchanged. `deps` defaults to the live KG + store reads."
  ([slim task-id new-status]
   (with-open-children slim task-id new-status (live-child-deps)))
  ([slim task-id new-status deps]
   (if-not (and (string? new-status) (kp/done? new-status))
     slim
     (let [children (try (children/open-children task-id deps)
                         (catch Throwable t
                           (log/debug "open-children lookup failed (non-fatal):" (ex-message t))
                           nil))]
       (cond-> slim
         (seq children)
         (assoc :open_children children
                :hint (str "The card moved to done. " (count children)
                           " linked card(s) are still open: close or re-parent them,"
                           " or move this card back (new_status=inreview).")))))))

(m/=> with-open-children [:function
                          [:=> [:cat :map [:maybe :string] [:maybe :string]] :map]
                          [:=> [:cat :map [:maybe :string] [:maybe :string] :map] :map]])

(defn claim-params
  "The claim half of a kanban update payload: {:owner :steal-claim?}. The
   owner is the request's session agent id (a coordinator speaks as
   `coordinator:<session>`); `steal_claim` true takes a card a live foreign
   owner holds. See hive-mcp.tools.kanban.claim."
  [params]
  {:owner        (or (when (triple/enabled?)
                      (when-let [id (ctx/current-verified-caller-id)]
                        (or (get-in (ctx/current-identity) [:claims :agent-id]) id)))
                    (swallow/attempt (ctx/current-session-agent-id params)))
   :steal-claim? (contains? #{true "true"} (:steal_claim params))})

(m/=> claim-params [:=> [:cat [:maybe :map]] [:map [:owner [:maybe :string]] [:steal-claim? :boolean]]])

(defn- move*
  "Soft-transition a kanban task to a new status via the event bus.
   On success, return a slim view derived from the committed effect
   payload instead of doing an immediate backend read. Some vector
   backends are read-after-write eventual here, so reading the entry
   back can echo the old status even though the write succeeded.
   A move to done also lists the card's open KG children.

   `reset_context` is the optional boolean flag the move records on the
   card (`pred/coerce-flag` accepts a boolean or its string spelling; any
   other value is refused as :kanban/invalid-reset-context). Both spellings
   are read (see `reset-context-param`)."
  [{:keys [task_id new_status status id directory sha] :as params}]
  (let [task-id    (or task_id id)
        new-status (or new_status status)
        result (kanban-events/dispatch-move!
                (merge {:task-id task-id :new-status new-status :directory directory :sha sha
                        :reset-context (reset-context-param params)}
                       (claim-params params)))]
    (if (r/ok? result)
      (let [{:keys [content tags]} (get-in result [:ok :kanban/facade-update :payload])
            claim (:claim content)]
        (when (:owner claim)
          (presence-hooks/claim-title! (:owner claim) (:title content)))
        (mcp-json (with-open-children (kt/task->slim {:id task-id :content content :tags tags})
                    task-id new-status)))
      (mcp-error (or (:message result) (str "Move failed: " (:error result)))))))

(defn- edit*
  "Edit a kanban task's title/description/priority/phase-agents via the event
   bus, and with a status given move it in the SAME commit (`dispatch-update!`):
   the store takes the whole update or none of it (kanban 20261020212530-132e3ea7).
   Like `move*`, the slim view is derived from the committed effect payload
   rather than a read-back, because some vector backends are eventual here.
   A move to done also lists the card's open KG children.

   `phase_agents` is the per-phase agent profile map the card declares;
   `reset_context` the optional boolean flag a move records on the card."
  [{:keys [task_id id new_status status title description append_description priority directory agent_id
           add_tags remove_tags] :as params}]
  (let [task-id    (or task_id id)
        new-status (or new_status status)
        tag-deltas? (or (seq add_tags) (seq remove_tags))
        payload {:task-id task-id :title title :description description
                 :append-description append_description :priority priority
                 :requires (:requires params) :establishes (:establishes params)
                 ;; passed as given: dispatch coerces a tag string to [tag]
                 ;; and refuses a bad shape or a reserved tag
                 :add-tags add_tags :remove-tags remove_tags
                 :agent-id (or agent_id (swallow/attempt (ctx/current-agent-id)))
                 :phase-agents (phase-agents-param params)
                 :_caller_id (or (:_caller_id params) (swallow/attempt (ctx/current-caller-id)))
                 :steal-claim? (contains? #{true "true"} (:steal_claim params))
                 :directory directory}
        result (if new-status
                 (kanban-update/dispatch-update! (merge (assoc payload :new-status new-status
                                                               :sha (:sha params)
                                                               :reset-context (reset-context-param params))
                                                        (claim-params params)))
                 (kanban-events/dispatch-edit! payload))]
    (if (r/ok? result)
      (let [{:keys [content tags]} (get-in result [:ok :kanban/facade-update :payload])
            claim (:claim content)]
        (when (:owner claim)
          (presence-hooks/claim-title! (:owner claim) (:title content)))
        (mcp-json (with-open-children (cond-> (kt/task->slim {:id task-id :content content :tags tags})
                                        tag-deltas? (assoc :tags tags))
                    task-id new-status)))
      (mcp-error (or (:message result) (str "Edit failed: " (:error result)))))))

(defn- update*
  "Route a `kanban update` call to a status move, a content edit, or both.

   `new_status`/`status` moves; `title`/`description`/`priority`/`phase_agents`
   edit. When both are given `edit*` sends them as ONE commit, so the returned
   slim view carries both changes or the call fails with nothing applied.
   `append_description` extends the existing description without replacing it.
   `add_tags`/`remove_tags` ride the same commit as the move and the edit, so
   closing a card with a verdict tag is one call (RUN-LEDGER-3).
   `reset_context` rides the move: the flag the card records on it. Both
   spellings of phase_agents / reset_context are read (`phase-agents-param`,
   `reset-context-param`).
   `requires`/`establishes` (an array; empty clears it) edit the card triple
   in the same commit; they are refused while the guards are off."
  [{:keys [new_status status title description append_description priority add_tags remove_tags]
    :as params}]
  (let [given? (fn [v] (and (string? v) (not (str/blank? v))))
        move?  (some given? [new_status status])
        edit?  (or (some given? [title description append_description priority])
                   (some? (phase-agents-param params))
                   (seq add_tags) (seq remove_tags)
                   (contains? params :requires) (contains? params :establishes))]
    (cond
      edit?  (edit* (cond-> params (not move?) (dissoc :new_status :status)))
      :else  (move* params))))

(defn- retag*
  "Retag a kanban entry: scope-move (project_id) + optional ±tags.
   Tags-only mutation — preserves entry id, content, KG edges, qdrant point.
   Routes via the event bus so audit + tracking stay uniform."
  [{:keys [task_id id project_id new_project_id add_tags remove_tags directory]}]
  (let [task-id (or task_id id)
        new-pid (or new_project_id project_id)
        result  (kanban-events/dispatch-retag!
                 {:task-id        task-id
                  :new-project-id new-pid
                  :add-tags       add_tags
                  :remove-tags    remove_tags
                  :directory      directory})]
    (if (r/ok? result)
      (let [{:keys [tags]} (get-in result [:ok :kanban/facade-update :payload])
            entry          (kanban-facade/get-entry-by-id task-id)]
        (mcp-json (kt/task->slim
                   (assoc entry :id task-id :tags tags)
                   true)))
      (mcp-error (or (:message result)
                     (str "Retag failed: " (:error result)))))))

(defn- delete!
  "Hard-delete a kanban entry. Records :kanban-delete temporal mutation
   with previous-value for audit before removal.

   Delete routes via kanban-facade so the entry leaves whichever
   slot(s) the toggle currently writes to — :kanban-only post-cutover,
   both during dual-read soak."
  [entry task-id]
  (let [content    (:content entry)
        old-status (kt/content-val content :status nil)
        title      (kt/content-val content :title nil)
        project-id (kt/extract-project-id-from-tags entry)]
    (temporal/record-mutation-silent!
     {:entry-id       task-id
      :op             :kanban-delete
      :data           {:deleted true :previous-status old-status}
      :previous-value (select-keys entry [:content :tags :duration])
      :project-id     project-id})
    (track-movement! {:task-id task-id :title title
                      :from old-status :to "deleted"
                      :project-id project-id})
    (kanban-facade/delete-entry! task-id)
    (mcp-json {:deleted true :id task-id :previous-status old-status})))

(defn- delete*
  "Delete a kanban card. With the card-triple guards on, a card that open
   cards require is refused, naming them: deleting it would lock them. The
   dependents scan runs only once the card is known to exist, and fails
   CLOSED: a scan that errored or truncated refuses the delete (F5)."
  [{:keys [task_id id]}]
  (let [task-id (or task_id id)]
    (if-let [entry (kanban-facade/get-entry-by-id task-id)]
      (cond
        (not (kp/kanban-task-type? (:content entry))) (mcp-error (str "Entry is not a kanban task: " task-id))
        :else
        (let [scan (when (triple/enabled?)
                     ((requiring-resolve 'hive-mcp.tools.kanban.requires-check/open-dependents) task-id))]
          (cond
            (#{:scan-failed :truncated} (:error scan))
            (mcp-error (str "Card " task-id " could not be checked for dependent cards ("
                            (name (:error scan)) "): nothing was deleted, retry"))

            (seq (:ids scan))
            (mcp-error (str "Card " task-id " is required by open cards " (vec (:ids scan))
                            ": edit their requires (kanban update requires=[...]) before deleting it"))

            :else (delete! entry task-id))))
      (mcp-error (str "Task not found: " task-id)))))

;; ============================================================
;; Get — unified by-id retrieval across BOTH backends
;;
;; Kanban entries live in the dedicated :kanban slot (qdrant) while
;; `memory get` only reads the :default slot. That split is why agents
;; hit dead ends: a task id is unreachable from `memory get` and the
;; kanban tool previously had no `get` verb at all. This resolves an id
;; from either store, surfaces the full kanban fields + a compact KG
;; edge summary, and on a total miss falls back to a semantic memory
;; search to suggest near-matches.
;; ============================================================

(defn- try-get
  "Best-effort store read; nil on any failure (unregistered slot, transport
   blip, missing entry). Keeps the cross-store probe non-throwing."
  [thunk]
  (swallow/attempt (thunk)))

(defn- fetch-entry-any-store
  "Resolve a single entry by id across the kanban store and the default
   memory store (separate backends). Returns [entry store-label] or
   [nil nil]. Probes, in order: kanban-facade (mode-aware), the :default
   slot, then the :kanban slot explicitly — covering :default mode where a
   task was written to the dedicated slot, and vice versa."
  [id]
  (or (when-let [e (try-get #(kanban-facade/get-entry-by-id id))]
        [e (if (kp/kanban-entry? e) "kanban" "default")])
      (when-let [e (try-get #(proto/get-entry (proto/get-store) id))]
        [e "default"])
      (when (kanban-facade/registered? :kanban)
        (when-let [e (try-get #(proto/get-entry (proto/get-store :kanban) id))]
          [e "kanban"]))
      [nil nil]))

(defn- kg-summary
  "Compact KG-edge summary for an id: outgoing/incoming as
   {:from :to :relation}. Non-fatal — returns {} on any failure."
  [id]
  (try
    (let [edge->m (fn [e] {:from     (:kg-edge/from e)
                           :to       (:kg-edge/to e)
                           :relation (some-> (:kg-edge/relation e) name)})
          out (kg-edges/get-edges-from id)
          in  (kg-edges/get-edges-to id)]
      (cond-> {}
        (seq out) (assoc :kg_outgoing (mapv edge->m out))
        (seq in)  (assoc :kg_incoming (mapv edge->m in))))
    (catch Throwable _ {})))

(defn- search-suggestions
  "Run a semantic memory search to surface near-matches when a direct get
   misses in both stores. Parses the search tool's JSON envelope back to
   data. Non-fatal — nil on any failure or blank query."
  [q directory]
  (when (and (string? q) (not (str/blank? q)))
    (swallow/attempt (let [res (mem-search/handle-search-semantic
                 {:query q :limit 5 :directory directory})
            txt (:text res)]
        (when txt (json/read-str txt :key-fn keyword))))))

(def compact-verbosity
  "The `verbosity` value that asks `kanban get` for one copy of each field."
  "compact")

(defn compact-view
  "Pure: kanban `entry` (id `task-id`) as `kanban get verbosity=compact`
   answers it: one copy of each field. {:id :title :status :priority :tags
   :description :claim :project} plus :kg_outgoing [{:to :relation}] and
   :kg_incoming [{:from :relation}] from `kg` (the `kg-summary` map), and
   :description_revisions when the card keeps earlier descriptions. It keeps
   the card's :context (a plan step card's step context) when the card has
   one, and :created (the card's, else the entry's) and :updated (the
   entry's) when known, as strings. The default `kanban get` shape repeats
   title, status, priority and description at the top level and inside
   :content; this drops :content and the store envelope (content-hash,
   access counts, expiry)."
  [task-id entry kg]
  (let [content (kt/entry-content entry)
        claim   (claim/claim-of content)
        context (kt/content-val content :context nil)
        created (or (kt/content-val content :created nil) (:created entry))
        updated (:updated entry)
        revs    (count (kt/description-history content))
        out     (mapv #(select-keys % [:to :relation]) (:kg_outgoing kg))
        in      (mapv #(select-keys % [:from :relation]) (:kg_incoming kg))]
    (cond-> {:id          task-id
             :title       (kt/content-val content :title nil)
             :status      (kt/content-val content :status nil)
             :priority    (kt/content-val content :priority nil)
             :tags        (vec (or (:tags entry) []))
             :description (kt/content-val content :description nil)}
      (some? created)                               (assoc :created (str created))
      (some? updated)                               (assoc :updated (str updated))
      (some? context)                               (assoc :context context)
      claim                                         (assoc :claim claim)
      (kt/extract-project-id-from-tags entry)       (assoc :project (kt/extract-project-id-from-tags entry))
      (seq out)                                     (assoc :kg_outgoing out)
      (seq in)                                      (assoc :kg_incoming in)
      (pos? revs)                                   (assoc :description_revisions revs)
      (seq (attachments/attachments-of content))    (assoc :attachments (attachments/listing (attachments/attachments-of content))))))

(m/=> compact-view [:=> [:cat :any [:maybe :map] [:maybe :map]] :map])

(defn compact?
  "True iff a `kanban get` asks for the compact view (`verbosity` compact,
   any case, as a string or keyword). Any other value, including one that is
   neither a string nor a keyword (true, 1), is false: the full shape."
  [{:keys [verbosity]}]
  (boolean (and (or (string? verbosity) (keyword? verbosity))
                (= compact-verbosity (str/lower-case (str/trim (name verbosity)))))))

(m/=> compact? [:=> [:cat [:maybe :map]] :boolean])

(defn- get*
  "Unified get-by-id across the kanban store and the default memory store.
   Accepts :task_id (or :id). Returns the full entry envelope with kanban
   fields (title/description/status/priority) surfaced, a `:store` marker
   (\"kanban\"|\"default\"), `:is_kanban`, and a compact KG-edge summary.

   On a miss in both backends, falls back to a semantic memory search over
   :query (or the id) and returns the candidates under :suggestions — so a
   stale or mistyped id still points the caller somewhere useful."
  [{:keys [task_id id query] :as params}]
  (let [target  (or task_id id)
        eff-dir (ctx/resolve-caller-directory params)]
    (if (or (nil? target) (and (string? target) (str/blank? target)))
      (mcp-error "kanban get requires :task_id (or :id)")
      (let [[entry store-label] (fetch-entry-any-store target)]
        (cond
          (and entry (compact? params) (kp/kanban-entry? entry))
          (mcp-json (compact-view target entry (kg-summary target)))

          entry
          (let [revs (count (kt/description-history (kt/entry-content entry)))
                atts (attachments/attachments-of (kt/entry-content entry))]
            (mcp-json (cond-> (-> (fmt/entry->json-alist entry)
                                  (assoc :store store-label
                                         :is_kanban (kp/kanban-entry? entry))
                                  (merge (kg-summary target)))
                        (seq atts) (assoc :attachments (attachments/listing atts))
                        (pos? revs) (assoc :description_revisions revs
                                           :description_history_hint
                                           (str revs " earlier description(s) kept; kanban history task_id="
                                                target " lists them, kanban restore task_id=" target
                                                " rev=<n> brings one back.")))))

          :else
          (let [suggestions (search-suggestions (or query target) eff-dir)]
            (mcp-json (cond-> {:error          "Entry not found by id"
                               :id             target
                               :searched_stores ["kanban" "default"]
                               :hint           "id missed in both the kanban store and the default memory store (separate backends); semantic-search candidates below"}
                        (seq suggestions) (assoc :suggestions suggestions)))))))))

;; ============================================================
;; Description history — read and restore
;;
;; `kanban update description=` used to replace the text with no copy kept
;; (tool-friction 20261109131421-47d2a184: 24 cards overwritten, 5 lost).
;; edit-transition now keeps each replaced text under :description-history;
;; these two verbs read it back and restore a revision.
;; ============================================================

(defn history-view
  "Pure: the description history of kanban `entry` as
   {:id :title :description :revisions [{:rev n :description :replaced-at :agent}]}.
   Revisions are numbered from 1, oldest first."
  [task-id entry]
  (let [content (kt/entry-content entry)]
    {:id          task-id
     :title       (kt/content-val content :title nil)
     :description (kt/content-val content :description nil)
     :revisions   (vec (map-indexed (fn [i rev] (assoc rev :rev (inc i)))
                                    (kt/description-history content)))}))

(defn revision-description
  "Pure: the description text of revision `rev` (1-based, as `history-view`
   numbers it, given as an integer or a numeric string) of kanban `entry`.
   Returns {:ok text} or {:error message}."
  [entry rev]
  (let [n    (cond (integer? rev) rev
                   (string? rev)  (parse-long (str/trim rev))
                   :else          nil)
        revs (kt/description-history (kt/entry-content entry))]
    (cond
      (nil? n)
      {:error "kanban restore requires rev: the revision number from kanban history"}

      (not (<= 1 n (count revs)))
      {:error (str "No revision " rev "; this card has " (count revs) " (rev 1.." (count revs) ")")}

      :else
      {:ok (:description (nth revs (dec n)))})))

(defn- fetch-kanban-entry
  "The kanban entry for `task-id`, or an mcp-error response as {:error resp}."
  [task-id]
  (if (or (nil? task-id) (and (string? task-id) (str/blank? task-id)))
    {:error (mcp-error "requires :task_id (or :id)")}
    (let [[entry _] (fetch-entry-any-store task-id)]
      (cond
        (nil? entry)                      {:error (mcp-error (str "Task not found: " task-id))}
        (not (kp/kanban-entry? entry))    {:error (mcp-error (str "Entry is not a kanban task: " task-id))}
        :else                             {:entry entry}))))

(defn- history*
  [{:keys [task_id id]}]
  (let [task-id (or task_id id)
        {:keys [entry error]} (fetch-kanban-entry task-id)]
    (or error (mcp-json (history-view task-id entry)))))

(defn- restore*
  "Put revision `rev` back as the description. Goes through the normal edit
   path, so the description being replaced is itself pushed onto the history
   and a restore can be undone."
  [{:keys [task_id id rev] :as params}]
  (let [task-id (or task_id id)
        {:keys [entry error]} (fetch-kanban-entry task-id)]
    (or error
        (let [{text :ok msg :error} (revision-description entry rev)]
          (if msg
            (mcp-error msg)
            (edit* (-> params
                       (select-keys [:directory :agent_id])
                       (assoc :task_id task-id :description text))))))))

;; ============================================================
;; Public Handlers
;; ============================================================

(defn handle-mem-kanban-create [params]
  (safe-call :kanban/create-failed #(create* params)))

(defn handle-mem-kanban-list-slim
  "List kanban tasks. HCR: include_descendants=true aggregates child projects."
  [params]
  (safe-call :kanban/list-failed #(with-store (list-slim* params))))

(defn short-task-id?
  "True when `s` is the bare 8-hex suffix of a kanban id (the part after the
   timestamp and dash)."
  [s]
  (and (string? s) (boolean (re-matches #"[0-9a-f]{8}" s))))

(defn expand-short-task-id
  "Pure given `list-ids` (a thunk answering every kanban id). When the params'
   :task_id (or :id) is a bare 8-hex suffix, resolve it to the full id: a unique
   match rewrites the id in `params`; several matches refuse, listing them. No
   match, or a full id, leaves the params untouched so the normal not-found path
   answers. Returns {:params p} or {:error mcp-error-response}."
  [{:keys [task_id id] :as params} list-ids]
  (let [k      (cond (some? task_id) :task_id (some? id) :id)
        given  (get params k)]
    (if-not (short-task-id? given)
      {:params params}
      (let [suffix  (str "-" given)
            matches (->> (list-ids)
                         (filter #(and (string? %) (str/ends-with? % suffix)))
                         distinct sort vec)]
        (case (count matches)
          0 {:params params}
          1 {:params (assoc params k (first matches))}
          {:error (mcp-error (str "Ambiguous task id suffix " given ": "
                                  (str/join ", " matches)
                                  ". Use the full id."))})))))

(defn- kanban-ids
  "Every kanban entry id the facade can list; nil-safe on backend failure."
  []
  (try (mapv :id (kanban-facade/query-entries :type "note" :tags ["kanban"]
                                              :limit 10000 :include-content? false))
       (catch Throwable t
         (log/debug "short task id lookup failed (non-fatal):" (ex-message t))
         [])))

(defn handle-mem-kanban-move
  "Update a task via the kanban event bus: status move, content edit, or both.
   Moving to `done` is a SOFT transition: status retagged, entry preserved,
   KG edges intact. Use `handle-mem-kanban-delete` for hard removal.

   `title`/`description`/`priority` edit the entry's content in place. A
   priority edit rewrites the `priority-*` tag too, so `list :priority` and
   `get` cannot disagree."
  [params]
  (safe-call :kanban/move-failed
             #(with-store
                (let [{:keys [params error]} (expand-short-task-id params kanban-ids)]
                  (or error (update* params))))))

(defn handle-mem-kanban-retag
  "Retag a kanban entry: scope-move (project_id) + optional ±tags.
   Preserves entry id + KG edges (tags-only mutation, no re-embed)."
  [params]
  (safe-call :kanban/retag-failed #(with-store (retag* params))))

(defn handle-mem-kanban-delete
  "Hard-delete a kanban task by task_id. Records :kanban-delete temporal
   mutation with previous-value snapshot for audit."
  [params]
  (safe-call :kanban/delete-failed #(with-store (delete* params))))

(defn handle-mem-kanban-stats [params]
  (safe-call :kanban/stats-failed #(with-store (stats* params))))

(defn handle-mem-kanban-diff
  "Read-only verdict diff of two runs: tags_a vs tags_b, every status, keyed
   by scenario:<x> + persona:<p>, each key classed flipped | same | only-a |
   only-b | unverdicted (RUN-LEDGER-5)."
  [params]
  (safe-call :kanban/diff-failed #(with-store (query/diff* params))))

(defn handle-mem-kanban-get
  "Get a single task/entry by id, unified across the kanban store and the
   default memory store (separate backends). Surfaces full kanban fields +
   KG-edge summary; on miss, returns semantic-search suggestions."
  [params]
  (safe-call :kanban/get-failed #(with-store (get* params))))

(defn handle-mem-kanban-history
  "List a task's earlier descriptions (each replaced by `update description=`),
   numbered from 1, oldest first, with when and by whom each was replaced."
  [params]
  (safe-call :kanban/history-failed #(with-store (history* params))))

(defn handle-mem-kanban-restore
  "Restore revision `rev` from `kanban history` as the task's description.
   The replaced text joins the history, so a restore can itself be undone."
  [params]
  (safe-call :kanban/restore-failed #(with-store (restore* params))))

(defn- release*
  [{:keys [task_id id expected_owner]}]
  (let [task-id (or task_id id)
        res     (handover/dispatch-release! {:task-id task-id :expected-owner expected_owner})]
    (if (r/ok? res)
      (mcp-json {:id task-id :released (not (contains? (:ok res) :kanban/already-free))})
      (mcp-error (or (:message res) (str "Release failed: " (:error res)))))))

(defn- transfer*
  [{:keys [task_id id expected_owner new_owner]}]
  (let [task-id (or task_id id)
        res     (handover/dispatch-transfer! {:task-id task-id :expected-owner expected_owner
                                              :new-owner new_owner})]
    (if (r/ok? res)
      (mcp-json {:id    task-id
                 :claim (claim/claim-of (get-in res [:ok :kanban/facade-update :payload :content]))})
      (mcp-error (or (:message res) (str "Transfer failed: " (:error res)))))))

(defn handle-mem-kanban-release
  "Clear a task's claim if `expected_owner` holds it; the status stays.
   Another holder refuses the call and is named. {:released false} says the
   card had no claim."
  [params]
  (safe-call :kanban/release-failed #(with-store (release* params))))

(defn handle-mem-kanban-transfer
  "Hand a task's claim from `expected_owner` to `new_owner` in one commit;
   the status stays. Another holder, or none, refuses the call and is named."
  [params]
  (safe-call :kanban/transfer-failed #(with-store (transfer* params))))

(m/=> handle-mem-kanban-release [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-transfer [:=> [:cat [:maybe :map]] core/McpResponse])

(defn- attach*
  [params]
  (let [{:keys [ok error]} (attachments/attach!
                            (attachments/live-store-fn)
                            (assoc params
                                   :directory (ctx/resolve-caller-directory params)
                                   :agent_id (or (:agent_id params) (swallow/attempt (ctx/current-agent-id)))))]
    (if error (mcp-error error) (mcp-json ok))))

(defn- attachments*
  [{:keys [task_id id]}]
  (let [task-id (or task_id id)
        {:keys [entry error]} (fetch-kanban-entry task-id)]
    (or error
        (mcp-json {:task_id task-id
                   :attachments (attachments/listing
                                 (attachments/attachments-of (kt/entry-content entry)))}))))

(defn- detach*
  [{:keys [task_id id] :as params}]
  (let [task-id (or task_id id)
        {:keys [entry error]} (fetch-kanban-entry task-id)]
    (or error
        (let [{:keys [ok error]} (attachments/detach!
                                  (attachments/attachments-of (kt/entry-content entry))
                                  (assoc params :task_id task-id))]
          (if error (mcp-error error) (mcp-json ok))))))

(defn handle-mem-kanban-attach
  "Attach an image to a task: the file at `path` is copied into the hive-owned
   kanban-images artifact lane (sha256-named) and its record (path, caption,
   role context|evidence, sha256) is added to the card. Bytes never enter the
   card."
  [params]
  (safe-call :kanban/attach-failed #(with-store (attach* params))))

(defn handle-mem-kanban-attachments
  "List a task's attachments: path, caption, role and sha256 of each."
  [params]
  (safe-call :kanban/attachments-failed #(with-store (attachments* params))))

(defn handle-mem-kanban-detach
  "Drop an attachment record from a task by sha256 (or an 8+ char prefix).
   The owned file stays for `memory artifact reap` to report."
  [params]
  (safe-call :kanban/detach-failed #(with-store (detach* params))))

(m/=> handle-mem-kanban-attach [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-attachments [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-detach [:=> [:cat [:maybe :map]] core/McpResponse])

(defn handle-mem-kanban-quick
  [{:keys [title directory agent_id]}]
  (handle-mem-kanban-create {:title title :directory directory :agent_id agent_id}))

;; ============================================================
;; Contracts
;; ============================================================

;; Permissive in: :description is passed through as given (any value wins
;; over :content); only a non-blank string :content is read as a body.
(m/=> create-description [:=> [:cat [:maybe :map]] :any])

;; Every handler is a safe-call boundary: params in, one MCP text response
;; out (mcp-json payload or mcp-error), never a throw.
(m/=> handle-mem-kanban-create [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-list-slim [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-move [:=> [:cat [:maybe :map]] core/McpResponse])

;; An 8-hex suffix test: any value in, a strict boolean out.
(m/=> short-task-id? [:=> [:cat :any] :boolean])

;; Resolves a bare id suffix against the ids `list-ids` answers: either the
;; (possibly rewritten) params under :params, or the refusal under :error.
(m/=> expand-short-task-id [:=> [:cat :map ifn?] [:map-of :keyword :any]])

(m/=> handle-mem-kanban-retag [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-delete [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-stats [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-diff [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-get [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-quick [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-history [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-mem-kanban-restore [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> history-view [:=> [:cat :any [:maybe :map]] :map])

(m/=> revision-description [:=> [:cat [:maybe :map] :any] [:or [:map [:ok :any]] [:map [:error :string]]]])

(def tools
  "REMOVED: Flat mem-kanban tools no longer exposed. Use consolidated `kanban` tool."
  [])

(def ^:private query-kanban-entries #'hive-mcp.tools.memory-kanban.query/query-kanban-entries)

(def ^:private resolve-project-ids-with-descendants #'hive-mcp.tools.memory-kanban.query/resolve-project-ids-with-descendants)

(def ^:private resolve-visible-project-ids #'hive-mcp.tools.memory-kanban.query/resolve-visible-project-ids)

(def ^:private effective-dir #'hive-mcp.tools.memory-kanban.query/effective-dir)

(defn- stats*
  "Call-through to the query ns (resolved per call, so a reload takes effect)."
  [params]
  (query/stats* params))

(def ^:private filter-kanban-by-tags #'hive-mcp.tools.memory-kanban.query/filter-kanban-by-tags)

(defn- list-slim*
  "Call-through to the query ns (resolved per call, so a reload takes effect)."
  [params]
  (query/list-slim* params))
