(ns hive-mcp.tools.kanban.update
  "A `kanban update` that moves the status AND edits the content, as ONE
   commit.

   Run as a move and then an edit, the two halves were two store writes:
   the store could take one and refuse the other, so a refused description
   left a moved status behind, or the reverse, while the call answered with
   the old status (kanban 20261020212530-132e3ea7). Here the move and the
   edit are computed over one coeffect read and committed as one
   `:kanban/facade-update`, under the same per-id lock and write-outcome
   check as every other kanban verb (`events/dispatch-committed!`)."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive.events.cofx :as cofx]
            [hive.events.fx :as fx]
            [hive.events.router :as router]
            [hive-mcp.memory.temporal :as temporal]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.fx-builders :as fxb]
            [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.kanban.transitions :as kt]
            [hive-mcp.tools.kanban.schema :as ks]
            [malli.core :as m]
            [hive-mcp.tools.kanban.phase-agents :as pa]
            [hive-mcp.tools.kanban.triple-decl :as decl]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn update-fx
  "Pure handler: the effect map of a move to `new-status` plus an edit of
   title/description/priority/phase-agents, with ONE `:kanban/facade-update`
   carrying the moved status and tags and the edited content.

   The edit is applied to the moved entry. A move into `done` hands the
   completion hooks the entry as finally written. The edit's audit record
   rides `:kanban/edit-temporal-record`, beside the move's
   `:kanban/temporal-record`; a triple edit's old and new values ride it too
   (`decl/merge-triple-audit`). A move into doing whose claim is refused, a
   move the card-triple guard refuses (`events/move-fx`), or a triple edit
   that can never be met or weakens establishes by the claimant on a
   doing/review card (`:kanban/declaration`) answers that refusal alone:
   neither half is written. `:sha` names the commit a move into done is
   judged on. `:reset-context` is the optional flag the MOVE records on the
   card (`kt/transition`); `:clear-reset-context?` (set by a USER move that
   carries no flag, see `events/dispatch-move!`) clears an earlier stamp.
   Returns nil for a missing or non-kanban entry."
  [{:keys [:kanban/entry :kanban/declaration] :as coeffects}
   [_ {:keys [task-id new-status title description append-description priority agent-id owner steal-claim?
              add-tags remove-tags sha reset-context clear-reset-context? phase-agents] :as payload}]]
  (when-let [move (events/move-fx coeffects [:kanban/move {:task-id task-id :new-status new-status
                                                           :owner owner :steal-claim? steal-claim?
                                                           :sha sha :reset-context reset-context
                                                           :clear-reset-context? clear-reset-context?}])]
    (cond
      (or (:kanban/claim-refused move) (:kanban/triple-refused move)) move
      declaration {:kanban/triple-refused declaration}
      :else
      (let [{moved-content :content moved-tags :tags}
            (get-in move [:kanban/facade-update :payload])
            moved  (assoc entry :content moved-content :tags moved-tags)
            {:keys [new-content new-tags audit]}
            (kt/edit-plan moved
                          {:title              title
                           :description        description
                           :append-description append-description
                           :priority           priority
                           :agent-id           agent-id
                           :phase-agents       phase-agents}
                          {:add-tags add-tags :remove-tags remove-tags})
            old-content (kt/entry-content moved)
            new-content (decl/with-triple-edit new-content payload)
            audit'      (decl/merge-triple-audit audit old-content new-content)
            tags   (or new-tags moved-tags)
            final  (assoc moved :content new-content :tags tags)]
        (-> move
            (fxb/with-facade-update task-id {:content new-content :tags tags})
            (cond->
              (:kanban/notify-done move)      (assoc-in [:kanban/notify-done :entry] final)
              (:kanban/archive-external move) (assoc-in [:kanban/archive-external :entry] final))
            (fxb/with-temporal-record :kanban/edit-temporal-record task-id :kanban-edit
                                      audit' (kt/extract-project-id-from-tags moved)))))))

(defn register!
  "Register the `:kanban/update` event and the edit-audit effect, after the
   kanban events and effects they build on. Key-addressed, so idempotent and
   reload-safe. Returns true."
  []
  (events/init!)
  (fx/reg-fx :kanban/edit-temporal-record temporal/record-mutation-silent!)
  (router/reg-event-fx
   :kanban/update
   [(cofx/inject-cofx :kanban/entry)
    (cofx/inject-cofx :kanban/project-id)
    (cofx/inject-cofx :kanban/claim-ctx)
    (cofx/inject-cofx :kanban/triple-ctx)
    (cofx/inject-cofx :kanban/declaration)]
   update-fx)
  true)

(defn- request-error
  "The Result error for an update request that cannot be dispatched, or nil."
  [{:keys [task-id new-status title description append-description priority add-tags remove-tags
           phase-agents reset-context] :as req}]
  (let [given? (fn [v] (or (and (string? v) (not (str/blank? v)))
                           (and (sequential? v) (boolean (seq v)))))]
    (cond
      (not (given? (some-> task-id str)))
      (r/err :kanban/invalid-task-id {:message "Update requires :task-id" :given task-id})

      (not (pred/valid-status? new-status))
      (r/err :kanban/invalid-status
             {:message (str "Invalid status: " new-status ". Valid: todo, doing, review, done")
              :given   new-status})

      (= :invalid reset-context)
      (events/invalid-reset-context-error reset-context)

      (events/triple-off-error req)
      (events/triple-off-error req)

      (and (some? phase-agents) (not (pa/valid? phase-agents)))
      (events/invalid-phase-agents-error phase-agents)

      (not (or (some given? [title description append-description priority add-tags remove-tags])
               (some? phase-agents)
               (decl/triple-edit req)))
      (r/err :kanban/nothing-to-edit
             {:message "Update requires at least one of :title, :description, :append-description, :priority, :add-tags, :remove-tags, :phase-agents"
              :task-id task-id})

      (and (given? priority) (not (#{"high" "medium" "low"} priority)))
      (r/err :kanban/invalid-priority
             {:message "Priority must be one of high, medium, low" :given priority}))))

(defn dispatch-update!
  "Move and edit a kanban task in ONE commit. `event-payload` is the union of
   `events/dispatch-move!`'s and `events/dispatch-edit!`'s: :task-id,
   :new-status, and at least one of :title :description :append-description
   :priority :phase-agents (plus :directory). Both land or neither does.
   :reset-context is the optional move flag: `pred/coerce-flag` turns a
   boolean or its \"true\"/\"false\" spelling into the flag, and the move
   records it on the card (`kt/transition`).

   Returns (r/ok effect-map), or the Result error of an invalid request, a
   missing or non-kanban entry (:kanban/invalid-task), or a store refusal
   (:kanban/write-rejected, :kanban/write-failed)."
  [event-payload]
  (register!)
  (let [add-tags    (pred/coerce-tags (:add-tags event-payload))
        remove-tags (pred/coerce-tags (:remove-tags event-payload))
        flag        (pred/coerce-flag (:reset-context event-payload))
        normalized  (-> event-payload
                        (update :new-status pred/normalize-status)
                        (assoc :reset-context flag
                               ;; an update IS a user move: no flag clears an
                               ;; earlier stamp (see kt/compute-new-content)
                               :clear-reset-context? (and (nil? flag)
                                                          (not (:internal? event-payload)))
                               :add-tags add-tags :remove-tags remove-tags))
        reserved    (when-not (some #{:invalid} [add-tags remove-tags])
                      (pred/reserved-tags (concat add-tags remove-tags)))]
    (or (when (some #{:invalid} [add-tags remove-tags])
          (events/invalid-tags-error (select-keys event-payload [:add-tags :remove-tags])))
        (when (seq reserved) (events/reserved-tag-error reserved))
        (when (= :invalid flag)
          (events/invalid-reset-context-error (:reset-context event-payload)))
        (request-error normalized)
        (events/after-commit (events/dispatch-committed! [:kanban/update normalized] (:task-id normalized))
                             (:task-id normalized) (contains? (decl/triple-edit normalized) :requires)))))

(m/=> update-fx [:=> [:cat ks/Coeffects ks/Event] [:maybe ks/FxMap]])
(m/=> register! [:=> [:cat] [:= true]])
(m/=> dispatch-update! [:=> [:cat ks/DispatchPayload] ks/Result])
