(ns hive-mcp.tools.kanban.effects
  "Effect interpreters for kanban events.

   Each `reg-fx` wraps a single side-effecting helper. Effect handlers are
   the only place where mutation, IO, or external bridges occur.

   Effect map shape (handler return value):

     {:kanban/track-movement     {:task-id .. :title .. :from .. :to .. :project-id ..}
      :kanban/temporal-record    {:entry-id .. :op .. :data .. :project-id ..}
      :kanban/facade-update      {:task-id .. :payload {:content .. :tags ..}}
      :kanban/notify-done        {:entry .. :task-id ..}   ; only for done transitions
      :kanban/archive-external   {:entry .. :task-id ..}   ; only for done transitions
      :kanban/card-done          {:task-id .. :project-id ..}} ; only for done transitions;
                                                               ; published after the commit

   Soft-delete invariant: there is no `:kanban/facade-delete` effect."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive.events.fx :as fx]
            [hive-mcp.crystal.hooks :as crystal-hooks]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.memory.temporal :as temporal]
            [hive-mcp.protocols.event-backbone :as eb]
            [hive-spi.kanban :as spi-kanban]
            [hive-mcp.swarm.datascript :as ds]
            [taoensso.timbre :as log]
            [hive-mcp.vectordb.kanban-facade :as kanban-facade]
            [hive-mcp.session.current :as session]
            [hive-mcp.tools.kanban.schema :as ks]
            [malli.core :as m]
            [hive-mcp.extensions.record-hooks :as record-hooks]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- track-movement!
  "Record a kanban status transition in DataScript for wrap harvest.
   Non-fatal — movement tracking failure must not block kanban ops.

   The row carries the id of the session that wrote it. Without it the row is
   owned by nobody: a scoped wrap will not harvest it and will not clear it,
   which is the whole point of the ownership rules. Kanban 20260915164015-7e057e5b."
  [{:keys [task-id title from to project-id]}]
  (try
    (ds/register-kanban-movement!
     {:task-id task-id :title title :from from :to to :project-id project-id
      :session-id (rescue nil (session/session-id {:project-id project-id}))})
    (catch Exception e
      (log/debug "track-movement! failed (non-fatal):" (.getMessage e)))))

(defn archive-task-data
  "Pure: kanban entry -> :da/archive! payload (no clock, no session)."
  [entry task-id]
  (let [content (:content entry)
        tags (or (:tags entry) [])
        scope (some (fn [tag]
                      (when (and (string? tag)
                                 (str/starts-with? tag "scope:project:"))
                        (subs tag (count "scope:project:"))))
                    tags)]
    {:id task-id
     :title (or (get content :title)
                (get content :description)
                (str task-id))
     :description (or (get content :description) (:description entry))
     :priority (or (get content :priority) (:priority entry))
     :scope scope
     :agent-id (get content :agent-id)
     :files (get content :files)
     :created-at (get content :created)
     :started-at (get content :started)
     :context (get content :context)
     :tags (filterv #(not (and (string? %) (str/starts-with? % "scope:"))) tags)}))

(defn- archive-external!
  "Archive task data via extension registry. Non-blocking, non-fatal.
   Delegates to `:da/archive!` extension if available; otherwise no-op.
   The payload first passes the :archive/record record hooks
   (hive-mcp.extensions.record-hooks); one a hook drops is not archived, and
   a hook that throws archives nothing."
  [{:keys [entry task-id]}]
  (try
    (when-let [archive-fn (ext/get-extension :da/archive!)]
      (if-let [payload (record-hooks/apply-hooks
                        :archive/record
                        (assoc (archive-task-data entry task-id)
                               :completed-at (java.util.Date.)
                               :session-id (rescue nil
                                                   (when-let [sid (requiring-resolve
                                                                   'hive-mcp.crystal.core/session-id)]
                                                     (sid)))))]
        (do (archive-fn payload)
            (log/info "Archived done task via extension:" task-id))
        (log/info "Done task not archived (a record hook dropped it):" task-id)))
    (catch Exception e
      (log/debug "Done-archive extension not available (non-fatal):"
                 (.getMessage e)))))

(defn- notify-done!
  "Fire the crystal hook for a completed task. Non-fatal."
  [{:keys [entry task-id]}]
  (when-let [task-data (crystal-hooks/extract-task-from-kanban-entry entry)]
    (log/info "Crystal hook for completed kanban task:" task-id
              "project-id:" (:project-id task-data))
    (try (crystal-hooks/on-kanban-done task-data)
         (catch Exception e
           (log/warn "Crystal hook failed (non-fatal):" (.getMessage e))))))

(defn card-done-payload
  "Pure: the hive-spi.kanban/CardDone payload of a `:kanban/card-done` effect
   value, or nil when it names no task. A keyword or symbol project id is
   named by its name; any other non-string project id is left out (nil)."
  [{:keys [task-id project-id]}]
  (when (and (string? task-id) (not (str/blank? task-id)))
    {:task-id    task-id
     :project-id (cond (string? project-id) project-id
                       (ident? project-id)  (name project-id))}))

(defn publish-card-done!
  "Publish hive.v1.kanban.card-done on the event backbone, so a component
   that closes a card's worktrees hears the card end without requiring
   hive-mcp. Called by the dispatch (hive-mcp.tools.kanban.events
   dispatch-committed!) only AFTER the store accepted the commit, outside the
   per-card lock: the fx runner runs every effect of a map independently, so
   an effect could not tell a refused or throwing commit from a good one. A
   notification, never a commit: a backbone that is down or throws leaves
   the move as it is. The Noop backbone drops it. Returns nil."
  [effect]
  (when-let [payload (card-done-payload effect)]
    (try
      (eb/publish! (eb/get-backbone) spi-kanban/card-done-subject payload)
      (catch Exception e
        (log/warn "card-done publish failed (non-fatal):" (:task-id payload) (.getMessage e)))))
  nil)

(defn- temporal-record!
  "Record a temporal mutation for audit. Non-fatal."
  [m]
  (temporal/record-mutation-silent! m))

(def ^:dynamic *write-outcome*
  "Bound by the dispatch entry points (hive-mcp.tools.kanban.events) to an
   atom that `facade-update!` resets to the store's answer. The fx runner
   discards an effect's return value, so this is how a refused commit
   reaches the caller instead of being reported as success. Unbound: the
   answer is only returned, as before."
  nil)

(defn- facade-update!
  "Apply a soft-mutation to the underlying memory store.
   Routes via kanban-facade so the write lands in the configured slot
   (`:default` legacy / `:kanban` post-cutover / both during dual-read).
   This is the COMMIT — preserves entry id, content, KG edges.
   The store's answer is published to `*write-outcome*` when bound."
  [{:keys [task-id payload]}]
  (let [result (kanban-facade/update-entry! task-id payload)]
    (when-let [outcome *write-outcome*]
      (reset! outcome {:result result}))
    result))

(defn register-all!
  "Idempotent registration of every kanban effect interpreter.
   Safe to call from init or test setup."
  []
  (fx/reg-fx :kanban/track-movement   track-movement!)
  (fx/reg-fx :kanban/archive-external archive-external!)
  (fx/reg-fx :kanban/notify-done      notify-done!)
  ;; declared by the pure handler, published by the dispatch after the
  ;; commit (publish-card-done!); the fx runner must do nothing with it
  (fx/reg-fx :kanban/card-done        (fn [_] nil))
  (fx/reg-fx :kanban/temporal-record  temporal-record!)
  (fx/reg-fx :kanban/facade-update    facade-update!))

(m/=> archive-task-data [:=> [:cat ks/MaybeEntry :any] ks/ArchiveData])
(m/=> register-all! [:=> [:cat] ks/HandlerRegistry])
(m/=> publish-card-done! [:=> [:cat :any] :nil])
(m/=> card-done-payload [:=> [:cat [:maybe [:map [:task-id {:optional true} [:maybe :string]]
                                                 [:project-id {:optional true} :any]]]]
                         [:maybe spi-kanban/CardDone]])
