(ns hive-mcp.tools.kanban.events
  "Event-driven kanban transitions.

   Pure handler computes the effect map. Effect interpreters
   (`hive-mcp.tools.kanban.effects`) perform IO. Soft-delete is the only
   commit semantic — `done` retags the entry, never deletes it.

   Public entry point: `dispatch-move!`."
  (:require [hive-dsl.result :as r]
            [hive.events.cofx :as cofx]
            [hive.events.router :as router]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.coeffects :as kcofx]
            [hive-mcp.tools.kanban.effects :as keffects]
            [hive-mcp.tools.kanban.fx-builders :as fxb]
            [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.kanban.transitions :as kt]
            [hive-mcp.tools.kanban.triple :as triple]
            [clojure.string :as str]
            [hive-mcp.vectordb.kanban-facade :as kanban-facade]
            [hive-mcp.tools.kanban.schema :as ks]
            [malli.core :as m]
            [hive-mcp.tools.kanban.phase-agents :as pa]
            [hive-mcp.tools.kanban.triple-decl :as decl]
            [hive-mcp.tools.kanban.triple-attest :as attest]
            [hive-mcp.tools.kanban.holders :as holders]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn move-fx
  "Pure handler. Given coeffects (entry + project-id) and an event, return
   the effect map describing the soft transition.

   Returns `nil` when the entry is missing or not a kanban task — the
   public dispatch wraps this in a Result for the MCP boundary.

   Effect map invariants:
     * `:kanban/facade-update` is ALWAYS present (the soft commit), except
       for a refused claim or a refused card-triple guard, below
     * a move whose target equals the current status is NOT a transition: it
       still commits, but emits no temporal record, no movement, no hooks
     * `:kanban/notify-done`, `:kanban/archive-external` and
       `:kanban/card-done` ONLY for a transition INTO `done`; card-done
       carries {:task-id :project-id} (hive-spi.kanban/CardDone) and is
       published on hive-spi.kanban/card-done-subject
     * both carry the POST-transition entry: the archive is a record of the
       COMPLETED task, so it must not be handed the coeffect snapshot whose
       tags and content still say `todo`
     * No effect deletes from the store
     * a move into `doing` is a CLAIM by `:owner` (hive-mcp.tools.kanban.claim):
       a card held by a live foreign owner answers ONLY `:kanban/claim-refused`,
       and nothing is written, unless `:steal-claim?` is true. A move to todo
       or done clears the claim.
     * the card-triple guard (`triple/refusal` over the `:kanban/triple-ctx`
       coeffect; off unless switched on): a move into doing with unmet
       requires, or into done without evidence for every check the card
       establishes, answers ONLY `:kanban/triple-refused` and nothing is
       written. A guarded move into done pins the evidence sha as :closed-sha.
     * `:reset-context` (kanban update reset_context) is recorded on the card
       content by `kt/transition` — card DATA, consumed by a spawner another
       card owns. `:clear-reset-context?` is the USER-move signal: only an
       explicit status move with no flag clears an earlier stamp; every
       internal move (a requires withdrawal, the port's transition!) leaves
       it standing.
     * with the guards on, the agent taking the card (the owner named and the
       verified caller, `attest/claimants`) joins the card's permanent
       `:holders` list, so a released or renamed claim stays held."
  [{:keys [:kanban/entry :kanban/project-id :kanban/claim-ctx :kanban/triple-ctx]}
   [id {:keys [task-id new-status owner steal-claim? reset-context clear-reset-context?] :as payload}]]
  (when (and entry (pred/kanban-entry? entry))
    (let [reset-ctx (cond
                      (some? reset-context) reset-context
                      (true? clear-reset-context?) :clear
                      :else nil)
          {:keys [old-status new-status new-content new-tags title]}
          (kt/transition entry new-status project-id reset-ctx)
          verdict   (when (claim/claims-on? new-status)
                      (claim/decide (merge claim-ctx
                                           {:claim  (claim/claim-of (:content entry))
                                            :owner  owner
                                            :steal? (true? steal-claim?)})))
          refused   (when-not (claim/refused? verdict)
                      (triple/refusal {:task-id task-id :path :move :new-status new-status
                                       :verdict verdict :ctx triple-ctx}))]
      (cond
        (claim/refused? verdict)
        {:kanban/claim-refused (assoc verdict :task-id task-id)}

        refused
        {:kanban/triple-refused refused}

        :else
        (let [new-content (cond-> (claim/apply-claim new-content new-status verdict
                                                     (claim/owner-key owner) (kt/kanban-timestamp))
                            (triple/enabled?)
                            (holders/with-holders (attest/claimants [id payload]))
                            (pred/done? new-status) (triple/close-content (or triple-ctx triple/off-ctx)))
              moved?      (not= (pred/normalize-status old-status) new-status)
              done?       (and moved? (pred/done? new-status))
              moved-entry (assoc entry :tags new-tags :content new-content)]
          (cond-> {:kanban/facade-update {:task-id task-id
                                          :payload {:content new-content
                                                    :tags    new-tags}}}
            moved? (assoc :kanban/track-movement {:task-id task-id :title title
                                                  :from old-status :to new-status
                                                  :project-id project-id}
                          :kanban/temporal-record {:entry-id   task-id
                                                   :op         (if done? :kanban-done :kanban-move)
                                                   :data       {:old-status old-status
                                                                :new-status new-status}
                                                   :project-id project-id})
            done?  (assoc :kanban/notify-done      {:entry moved-entry :task-id task-id}
                          :kanban/archive-external {:entry moved-entry :task-id task-id}
                          :kanban/card-done        {:task-id task-id :project-id project-id})))))))

(defn claim-fx
  "Pure handler of `:kanban/claim`: record `:owner`'s claim on the card
   without moving its status (the `agent spawn` kanban_task_id path). A card
   held by a live foreign owner answers only `:kanban/claim-refused` unless
   `:steal-claim?`. A done card is never claimed. A claim that writes a
   holder on a card whose requires are not met answers only
   `:kanban/triple-refused` when the card-triple guards are on
   (`triple/claim-gated?`). With the guards on, the agent taking the card
   (`attest/claimants`) joins the card's `:holders`. Returns nil for a
   missing or non-kanban entry."
  [{:keys [:kanban/entry :kanban/claim-ctx :kanban/triple-ctx]}
   [id {:keys [task-id owner steal-claim?] :as payload}]]
  (when (and entry (pred/kanban-entry? entry))
    (let [content (or (:content entry) {})
          verdict (if (pred/done? (kt/current-status entry))
                    :skip
                    (claim/decide (merge claim-ctx
                                         {:claim  (claim/claim-of content)
                                          :owner  owner
                                          :steal? (true? steal-claim?)})))
          refused (when-not (claim/refused? verdict)
                    (triple/refusal {:task-id task-id :path :claim :verdict verdict
                                     :ctx triple-ctx}))]
      (cond
        (claim/refused? verdict)
        {:kanban/claim-refused (assoc verdict :task-id task-id)}

        refused
        {:kanban/triple-refused refused}

        :else
        {:kanban/facade-update
         {:task-id task-id
          :payload {:content (cond-> (claim/apply-claim content nil verdict
                                                        (claim/owner-key owner)
                                                        (kt/kanban-timestamp))
                                 (triple/enabled?)
                                 (holders/with-holders (attest/claimants [id payload])))}}}))))

(defn requires-check-fx
  "Pure handler of `:kanban/requires-check`: a held card or a card in doing
   whose requirements are no longer met (a requirement withdrawn, a required
   card reopened) takes `triple/withdrawal-step`: the claim is stripped and
   the card moves to todo in the same commit. Answers only
   `:kanban/requires-held` (nothing to write) when the guards are off or the
   requirements still hold, nil for a missing or non-kanban entry."
  [{:keys [:kanban/entry :kanban/triple-ctx] :as coeffects} [_ {:keys [task-id]}]]
  (when (and entry (pred/kanban-entry? entry))
    (let [step (when (:enabled? triple-ctx)
                 (triple/withdrawal-step (kt/entry-content entry)
                                         (boolean (:requires-met triple-ctx))))]
      (if step
        (move-fx (assoc coeffects :kanban/triple-ctx triple/off-ctx)
                 [:kanban/move {:task-id task-id :new-status (:new-status step)}])
        {:kanban/requires-held {:task-id     task-id
                                :guarded?    (boolean (:enabled? triple-ctx))
                                :requires-met (boolean (or (not (:enabled? triple-ctx))
                                                           (:requires-met triple-ctx)))}}))))

(defn retag-fx
  "Pure handler. Given coeffects (entry) and an event, return the effect map
   describing a retag. Tags-only mutation — preserves entry id, content,
   KG edges. Returns nil for missing/non-kanban entries.

   Effect map invariants:
     * `:kanban/facade-update` carries {:tags new-tags :project-id new-pid}
       — no content edit. The :project-id field MUST move with the scope
       tag: stores (qdrant/milvus) filter project queries on the payload
       field, not on tags, so a tags-only retag leaves the entry invisible
       on its new board (lived 2026-06-10, funeraria-db EPIC).
     * `:kanban/temporal-record` op = `:kanban-retag` for audit
     * `:kanban/track-movement` records old→new scope as a movement, and is
       emitted ONLY when the scope actually changed — a ±tags edit with no
       project move is not a movement.
     * No completion hooks, no delete effect"
  [{:keys [:kanban/entry]} [_ {:keys [task-id new-project-id add-tags remove-tags]}]]
  (when (and entry (pred/kanban-entry? entry))
    (let [{:keys [old-project-id new-project-id old-tags new-tags title]}
          (kt/retag-transition entry new-project-id
                               {:add-tags add-tags :remove-tags remove-tags})
          moved? (not= old-project-id new-project-id)]
      (cond-> {:kanban/temporal-record {:entry-id   task-id
                                        :op         :kanban-retag
                                        :data       {:old-project-id old-project-id
                                                     :new-project-id new-project-id
                                                     :old-tags       old-tags
                                                     :new-tags       new-tags}
                                        :project-id new-project-id}
               :kanban/facade-update   {:task-id task-id
                                        :payload {:tags       new-tags
                                                  :project-id new-project-id}}}
        moved? (assoc :kanban/track-movement {:task-id    task-id
                                              :title      title
                                              :from       (str "scope:" old-project-id)
                                              :to         (str "scope:" new-project-id)
                                              :project-id new-project-id})))))

(defn edit-fx
  "Pure handler. Given coeffects (entry) and an event, return the effect map
   describing a content edit — title, description, priority, phase-agents.
   Status, scope and KG edges are untouched. Returns nil for missing/non-kanban
   entries.

   Effect map invariants:
     * `:kanban/facade-update` is ALWAYS present (the soft commit), and
       carries `:tags` ONLY when the priority moved — see
       `kt/edit-transition` for why the tag must travel with the content.
     * `:kanban/temporal-record` op = `:kanban-edit`, emitted only when a
       field actually changed, or a triple edit moved :requires/:establishes
       (`decl/triple-audit` rides it, old and new values), so a no-op edit
       leaves no audit noise.
     * `:add-tags` / `:remove-tags` apply to the (priority-moved) tags in the
       SAME commit, so a verdict tag rides the update that sets it
       (RUN-LEDGER-3). Scope is untouched: a scope move stays `retag`.
     * `:phase-agents` is carried only when it is a valid value; the boundary
       (`dispatch-edit!` / `dispatch-update!`) refuses an invalid one.
     * with the card-triple guards on, :requires / :establishes edits and the
       writer of added evidence tags land in the same commit
       (`decl/with-triple-edit`); a triple that can never be met, or a
       claimant weakening its own establishes on a doing/review card, answers
       only `:kanban/triple-refused` (`:kanban/declaration` coeffect)
     * No completion hooks, no movement tracking, no delete effect"
  [{:keys [:kanban/entry :kanban/declaration]} [_ {:keys [task-id title description append-description priority agent-id
                                                         add-tags remove-tags phase-agents] :as payload}]]
  (when (and entry (pred/kanban-entry? entry))
    (if declaration
      {:kanban/triple-refused declaration}
      (let [{:keys [new-content new-tags audit]}
            (kt/edit-plan entry
                          {:title              title
                           :description        description
                           :append-description append-description
                           :priority           priority
                           :agent-id           agent-id
                           :phase-agents       phase-agents}
                          {:add-tags add-tags :remove-tags remove-tags})
            old-content (kt/entry-content entry)
            new-content (decl/with-triple-edit new-content payload)
            audit'      (decl/merge-triple-audit audit old-content new-content)]
        (-> {}
            (fxb/with-facade-update task-id (fxb/edit-payload new-content new-tags))
            (fxb/with-temporal-record task-id :kanban-edit audit'
                                      (kt/extract-project-id-from-tags entry)))))))

(defn- result-from-fx
  "Lift a possibly-empty effect map into a Result.

   A pure handler answers nil for a missing or non-kanban entry, and the
   router hands that back as an EMPTY `:effects` map, not nil. Every valid
   move/edit/retag emits at least `:kanban/facade-update`, so an empty map
   means there was nothing to update: `:kanban/invalid-task`, never an ok
   that the boundary would render as a success-shaped row of nulls
   (card 20260916162147-173c1d52). The error names the param that carried
   the id, so a caller that sent it under another key can see which one
   was read. A refused claim or card-triple guard wrote nothing and is an
   error naming why; the refusal's structured reasons (:unmet :missing :basis
   :self-attested :problems :rule :path) ride the Result (N2)."
  [fx-map task-id]
  (cond
    (:kanban/claim-refused fx-map)
    (let [v (:kanban/claim-refused fx-map)]
      (r/err :kanban/claim-refused
             {:message (claim/refusal-message task-id v)
              :task-id task-id
              :holder  (:holder v)
              :since   (:since v)}))

    (:kanban/triple-refused fx-map)
    (let [v (:kanban/triple-refused fx-map)]
      (r/err :kanban/triple-refused
             (merge {:message (:message v) :task-id task-id}
                    (select-keys v [:rule :path :unmet :missing :basis
                                    :self-attested :unverified-writers :problems]))))

    (:kanban/handover-refused fx-map)
    (r/err :kanban/handover-refused (:kanban/handover-refused fx-map))

    (seq fx-map)
    (r/ok fx-map)

    :else
    (r/err :kanban/invalid-task
           {:message (str "Entry not found or not a kanban task (param task_id): " task-id)
            :task-id task-id
            :param   :task_id})))

(defonce ^:private entry-locks
  ;; One monitor per task id. Every kanban verb is a read-modify-write of the
  ;; whole content map or tag vector (coeffect read, then facade commit), so
  ;; two verbs on one id running at once both read the same entry and the
  ;; later commit erases the earlier one's field.
  (atom {}))

(defn- entry-lock
  "The monitor that serializes kanban writes on `task-id`."
  [task-id]
  (let [k (str task-id)]
    (or (get @entry-locks k)
        (get (swap! entry-locks (fn [m] (if (contains? m k) m (assoc m k (Object.))))) k))))

(defn- commit-under-lock!
  "Dispatch `event` under the per-id lock of `task-id` and lift the outcome
   into a Result (see `dispatch-committed!`)."
  [event task-id]
  (locking (entry-lock task-id)
    (let [outcome (atom nil)
          ctx     (binding [keffects/*write-outcome* outcome]
                    (router/dispatch-sync event))
          res     (result-from-fx (:effects ctx) task-id)
          answer  @outcome]
      (cond
        (not (r/ok? res)) res

        ;; A RequiresHeld or AlreadyFree map is a no-op, not a write: nothing
        ;; had to be committed, so no outcome is expected (F4: never a false
        ;; :kanban/write-failed, never a spurious WARN).
        (some (:ok res) [:kanban/requires-held :kanban/already-free]) res

        (nil? answer)
        (r/err :kanban/write-failed
               {:message (str "The kanban commit for " task-id
                              " did not complete (the store write threw; see the log)")
                :task-id task-id})

        (kanban-facade/write-rejected? (:result answer))
        (let [result (:result answer)]
          (r/err :kanban/write-rejected
                 {:message (str "Store refused the kanban write for " task-id
                                (when (map? result)
                                  (str ": " (or (:message result) (:detail result)
                                                (:error result)))))
                  :task-id task-id
                  :store-answer result}))

        :else res))))

(defn after-commit
  "`res` after the Q2 withdrawal triggers of a committed write on `task-id`
   ran (hive-mcp.tools.kanban.requires-check, resolved at call time because
   it dispatches through this namespace)."
  [res task-id requires-edited?]
  ((requiring-resolve 'hive-mcp.tools.kanban.requires-check/after-commit!) res task-id requires-edited?)
  res)

(defn dispatch-committed!
  "Dispatch `event` under the per-id lock of `task-id` and lift the outcome
   into a Result. The effect map alone is not proof of a write: the fx runner
   drops the commit's answer and swallows its exceptions, so `facade-update!`
   publishes the answer through `keffects/*write-outcome*`. A store refusal
   (nil or a hive-spi failure map, see `kanban-facade/write-rejected?`) is
   `:kanban/write-rejected`, and a commit that never answered (it threw) is
   `:kanban/write-failed`, instead of an ok the caller reads as success.
   Public so an event registered outside this namespace
   (hive-mcp.tools.kanban.update) commits under the same lock and outcome.

   A committed result whose effect map carries `:kanban/card-done` is
   published (`keffects/publish-card-done!`) here, after the lock is
   released, and only for an ok result: a refused or throwing commit ends no
   card."
  [event task-id]
  (let [res (commit-under-lock! event task-id)]
    (when (r/ok? res)
      (some-> (:ok res) :kanban/card-done keffects/publish-card-done!))
    res))

(defn register-all!
  "Idempotent registration of cofx, fx, and event handlers."
  []
  (kcofx/register-all!)
  (keffects/register-all!)
  (claim/register!)
  (triple/register!)
  (router/reg-event-fx
   :kanban/move
   [(cofx/inject-cofx :kanban/entry)
    (cofx/inject-cofx :kanban/project-id)
    (cofx/inject-cofx :kanban/claim-ctx)
    (cofx/inject-cofx :kanban/triple-ctx)]
   move-fx)
  (router/reg-event-fx
   :kanban/claim
   [(cofx/inject-cofx :kanban/entry)
    (cofx/inject-cofx :kanban/claim-ctx)
    (cofx/inject-cofx :kanban/triple-ctx)]
   claim-fx)
  ((requiring-resolve 'hive.events.fx/reg-fx) :kanban/requires-held (fn [_] nil))
  (router/reg-event-fx
   :kanban/requires-check
   [(cofx/inject-cofx :kanban/entry)
    (cofx/inject-cofx :kanban/project-id)
    (cofx/inject-cofx :kanban/triple-ctx)]
   requires-check-fx)
  (router/reg-event-fx
   :kanban/retag
   [(cofx/inject-cofx :kanban/entry)]
   retag-fx)
  (decl/register!)
  (router/reg-event-fx
   :kanban/edit
   [(cofx/inject-cofx :kanban/entry)
    (cofx/inject-cofx :kanban/declaration)]
   edit-fx))

(defonce ^:private initialized? (atom false))

(defn init!
  "Register everything, every time. Returns true.

   Every registration `register-all!` performs is KEY-ADDRESSED (`reg-cofx`,
   `reg-fx`, `reg-event-fx`), so re-running REPLACES rather than accumulates.
   Gating the body pinned the closures compiled at load time, and a reload
   could not rewire them. The flag survives only to record that registration
   has happened at least once. Kanban 20260916134011-1246379c."
  []
  (register-all!)
  (reset! initialized? true)
  true)

(declare invalid-phase-agents-error invalid-reset-context-error reset-context-clear?)

(defn dispatch-move!
  "Public boundary entry point. Synchronously dispatch a move event and
   return a Result wrapping the effect map (post-commit it can be used
   for status reporting). Side effects are executed before this returns.

   `event-payload` shape: {:task-id .. :new-status .. :directory ..
   :reset-context ..} — :reset-context is the optional boolean flag the move
   records on the card. A PUBLIC move is a user move: with no flag it CLEARS
   an earlier stamp (`:clear-reset-context?`, see `kt/compute-new-content`);
   an internal transition goes through `move-fx` and leaves the stamp alone.
   `:internal?` true marks a caller that is not a user move."
  [event-payload]
  (init!)
  (let [normalized (-> event-payload
                       (update :new-status pred/normalize-status)
                       (update :reset-context pred/coerce-flag)
                       (update :clear-reset-context?
                               (fn [_] (reset-context-clear? event-payload
                                                             (:reset-context event-payload)))))
        rc (:reset-context normalized)]
    (cond
      (not (pred/valid-status? (:new-status normalized)))
      (r/err :kanban/invalid-status
             {:message (str "Invalid status: " (:new-status normalized)
                            ". Valid: todo, doing, review, done")
              :given   (:new-status normalized)})

      (some #{:invalid} [rc])
      (invalid-reset-context-error (:reset-context event-payload))

      :else
      ;; Router runs the interceptor chain and `fx/do-fx` on the resulting
      ;; effects map, then returns the final context. We surface that
      ;; effects map to the caller as a Result.
      (after-commit (dispatch-committed! [:kanban/move normalized] (:task-id normalized))
                    (:task-id normalized) false))))

(defn dispatch-claim!
  "Public boundary entry point: record `owner`'s claim on `task-id` without
   a status move. `event-payload` {:task-id :owner :steal-claim?}.

   Returns (r/ok effect-map), (r/err :kanban/claim-refused {:holder :since
   :message}) when a live foreign owner holds the card, or the usual
   :kanban/invalid-task / write errors."
  [{:keys [task-id] :as event-payload}]
  (init!)
  (if (str/blank? (str task-id))
    (r/err :kanban/invalid-task-id {:message "Claim requires :task-id" :given task-id})
    (dispatch-committed! [:kanban/claim event-payload] task-id)))

(defn dispatch-requires-check!
  "Public boundary entry point: re-derive `task-id`'s requirements and, when
   the card is held or in doing and they no longer hold, take
   `triple/withdrawal-step` (strip the claim, move to todo) in one commit.
   `event-payload` {:task-id :directory}. Returns (r/ok effect-map); the map
   is `{:kanban/requires-held ..}` when nothing had to change."
  [{:keys [task-id] :as event-payload}]
  (init!)
  (if (str/blank? (str task-id))
    (r/err :kanban/invalid-task-id {:message "Requires check needs :task-id" :given task-id})
    (dispatch-committed! [:kanban/requires-check event-payload] task-id)))

(defn dispatch-retag!
  "Public boundary entry point. Synchronously dispatch a `:kanban/retag` event
   and return a Result wrapping the effect map. Effects run before this returns.

   `event-payload` shape:
     {:task-id ..             — required
      :new-project-id ..      — optional, target scope; omit for a tags-only edit
      :add-tags    [..]       — optional extra tags
      :remove-tags [..]       — optional tag drops
      :directory   ..}        — optional, threaded for cofx context

   At least one mutation must be requested: a scope move, or a ±tags delta.

   Returns:
     (r/ok effect-map)                       on success
     (r/err :kanban/invalid-task-id ...)     when task-id missing/blank
     (r/err :kanban/retag-noop ...)          when neither scope nor tags change
     (r/err :kanban/invalid-task ...)        when entry missing or non-kanban"
  [{:keys [task-id new-project-id add-tags remove-tags] :as event-payload}]
  (init!)
  (cond
    (or (nil? task-id)
        (and (string? task-id) (clojure.string/blank? task-id)))
    (r/err :kanban/invalid-task-id
           {:message "Retag requires :task-id"
            :given   task-id})

    (and (clojure.string/blank? (str new-project-id))
         (empty? add-tags)
         (empty? remove-tags))
    (r/err :kanban/retag-noop
           {:message "Retag requires :new-project-id (scope move) or :add-tags/:remove-tags (tag edit)"
            :given   {:new-project-id new-project-id
                      :add-tags       add-tags
                      :remove-tags    remove-tags}})

    (and (triple/enabled?) (some triple/evidence-tag? (concat add-tags remove-tags)))
    (r/err :kanban/evidence-retag-refused
           {:message "Use kanban update to add or remove evidence tags with their writer records."
            :task-id task-id})

    :else
    (dispatch-committed! [:kanban/retag event-payload] task-id)))

(defn reserved-tag-error
  "The Result error refusing the reserved `tags` (`pred/reserved-tags`) a
   tag delta on update/edit asked to add or remove."
  [tags]
  (r/err :kanban/reserved-tag
         {:message (str "add_tags/remove_tags cannot add or remove reserved tags " (pr-str (vec tags))
                        ": status moves with new_status, priority with priority, scope with "
                        "retag new_project_id, and the kanban tag is never removed")
          :tags    (vec tags)}))

(defn invalid-tags-error
  "The Result error for a tag delta that is neither a tag string nor a
   collection of tag strings (`pred/coerce-tags` answered :invalid)."
  [given]
  (r/err :kanban/invalid-tags
         {:message "add_tags/remove_tags take a tag string or an array of tag strings"
          :given   given}))

(defn invalid-phase-agents-error
  "The Result error refusing a `:phase-agents` value that is not a valid
   phase-agents map (hive-mcp.tools.kanban.phase-agents/PhaseAgents), with
   malli's explain under :explain."
  [given]
  (r/err :kanban/invalid-phase-agents
        {:message (str ":phase-agents must be a map of phase keyword -> inline profile "
                       "{:provider :model :effort :presets :role} or {:profile/ref x}; given "
                       (pr-str given))
         :given   given
         :explain (pa/explain given)}))

(defn reset-context-clear?
  "True when a move must CLEAR an earlier :reset-context stamp: a USER move
   (not `:internal?`) whose request carried no `:reset-context` flag. An
   internal transition (a requires withdrawal, the port's transition!, a
   workflow step) leaves the stamp standing, so the flag a user move wrote
   is never lost to bookkeeping the user did not ask for."
  [payload flag]
  (boolean (and (not (:internal? payload)) (nil? flag))))

(defn invalid-reset-context-error
  "The Result error refusing a `:reset-context` value that is not a boolean
   (or its \"true\"/\"false\" string spelling)."
  [given]
  (r/err :kanban/invalid-reset-context
        {:message (str "reset_context must be true or false; given " (pr-str given))
         :given   given}))

(defn triple-off-error
  "The Result error of an edit naming :requires or :establishes while the
   card-triple guards are off (nothing is written, as before the guards), or nil."
  [payload]
  (when (and (decl/triple-edit payload) (not (triple/enabled?)))
    (r/err :kanban/triple-off
           {:message (str "requires/establishes are edited only while the card-triple guards are on"
                          " ([:services :kanban :card-triple-guards]); nothing was written")
            :given   (decl/triple-edit payload)})))

(defn dispatch-edit!
  "Public boundary entry point. Synchronously dispatch a `:kanban/edit` event
   and return a Result wrapping the effect map. Effects run before this returns.

   `event-payload` shape:
     {:task-id ..     — required
      :title ..       — optional, non-blank string to replace the title
      :description .. — optional, non-blank string to replace the description
      :append-description .. — optional, non-blank text to append to description
      :priority ..    — optional, one of high|medium|low
      :phase-agents .. — optional, per-phase agent profiles (validated)
      :directory ..}  — optional, threaded for cofx context

   A field that is absent, nil, or blank leaves the current value standing;
   at least one of the editable fields must be present.

   Returns:
     (r/ok effect-map)                      on success
     (r/err :kanban/invalid-task-id ...)    when task-id missing/blank
     (r/err :kanban/nothing-to-edit ...)    when no editable field was given
     (r/err :kanban/invalid-priority ...)   when priority is outside the enum
     (r/err :kanban/invalid-phase-agents ..) when phase-agents is not a valid map
     (r/err :kanban/invalid-task ...)       when entry missing or non-kanban"
  [{:keys [task-id title description append-description priority] :as raw-payload}]
  (init!)
  (let [add-tags      (pred/coerce-tags (:add-tags raw-payload))
        remove-tags   (pred/coerce-tags (:remove-tags raw-payload))
        event-payload (assoc raw-payload :add-tags add-tags :remove-tags remove-tags)
        reserved      (when-not (some #{:invalid} [add-tags remove-tags])
                        (pred/reserved-tags (concat add-tags remove-tags)))
        pa-given?     (contains? raw-payload :phase-agents)
        pa-value      (:phase-agents raw-payload)
        triple-off    (triple-off-error raw-payload)
        given?     (fn [v] (or (and (string? v) (not (clojure.string/blank? v)))
                               (and (sequential? v) (boolean (seq v)))))
        priorities #{"high" "medium" "low"}]
    (cond
      (or (nil? task-id)
          (and (string? task-id) (clojure.string/blank? task-id)))
      (r/err :kanban/invalid-task-id
             {:message "Edit requires :task-id"
              :given   task-id})

      (some #{:invalid} [add-tags remove-tags])
      (invalid-tags-error (select-keys raw-payload [:add-tags :remove-tags]))

      (seq reserved)
      (reserved-tag-error reserved)

      triple-off
      triple-off

      (and pa-given? (some? pa-value) (not (pa/valid? pa-value)))
      (invalid-phase-agents-error pa-value)

      (not (or (some given? [title description append-description priority add-tags remove-tags])
               (some? pa-value)
               (decl/triple-edit raw-payload)))
      (r/err :kanban/nothing-to-edit
             {:message "Edit requires at least one of :title, :description, :append-description, :priority, :add-tags, :remove-tags, :phase-agents"
              :task-id task-id})

      (and (given? priority) (not (priorities priority)))
      (r/err :kanban/invalid-priority
             {:message "Priority must be one of high, medium, low"
              :given   priority})

      :else
      (after-commit (dispatch-committed! [:kanban/edit event-payload] task-id)
                    task-id (contains? (decl/triple-edit raw-payload) :requires)))))

(m/=> dispatch-committed! [:=> [:cat ks/Event :any] ks/Result])

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> move-fx [:=> [:cat ks/Coeffects ks/Event] [:maybe ks/FxMap]])
(m/=> claim-fx [:=> [:cat ks/Coeffects ks/Event] [:maybe ks/FxMap]])
(m/=> dispatch-claim! [:=> [:cat ks/DispatchPayload] ks/Result])
(m/=> requires-check-fx [:=> [:cat ks/Coeffects ks/Event] [:maybe ks/FxMap]])
(m/=> dispatch-requires-check! [:=> [:cat ks/DispatchPayload] ks/Result])
(m/=> retag-fx [:=> [:cat ks/Coeffects ks/Event] [:maybe ks/FxMap]])
(m/=> edit-fx [:=> [:cat ks/Coeffects ks/Event] [:maybe ks/FxMap]])
(m/=> register-all! [:=> [:cat] ks/HandlerRegistry])
(m/=> init! [:=> [:cat] [:= true]])
(m/=> dispatch-move! [:=> [:cat ks/DispatchPayload] ks/Result])
(m/=> dispatch-retag! [:=> [:cat ks/DispatchPayload] ks/Result])
(m/=> reserved-tag-error [:=> [:cat [:sequential :string]] :map])
(m/=> invalid-tags-error [:=> [:cat :any] :map])
(m/=> invalid-phase-agents-error [:=> [:cat :any] :map])
(m/=> invalid-reset-context-error [:=> [:cat :any] :map])
(m/=> reset-context-clear? [:=> [:cat :any :any] :boolean])
(m/=> triple-off-error [:=> [:cat [:maybe :map]] [:maybe :map]])
(m/=> after-commit [:=> [:cat ks/Result :any :boolean] ks/Result])
(m/=> dispatch-edit! [:=> [:cat ks/DispatchPayload] ks/Result])