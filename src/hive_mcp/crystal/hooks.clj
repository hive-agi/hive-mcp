(ns hive-mcp.crystal.hooks
  "Event hooks for progressive crystallization — thin boundary layer.

   Delegates harvest to crystal.harvest.collect, synthesis to crystal.synthesis.
   Keeps only: event handlers and hook registration.

   All error handling uses hive-mcp.dns.result DSL.

   DDD: Boundary layer for crystal/wrap events."
  (:require [hive-mcp.crystal.core :as crystal]
            [hive-mcp.crystal.recall :as recall]
            [hive-mcp.crystal.synthesis :as synthesis]
            [hive-mcp.crystal.harvest.collect :as collect]
            [hive-mcp.crystal.persist :as persist]   ;; on-kanban-done
            [hive-mcp.channel.core :as channel]   ;; on-kanban-done, on-session-end
            [hive-mcp.hooks.core :as hooks]       ;; register-hooks!
            [hive-mcp.swarm.datascript :as ds]    ;; on-kanban-done
            [hive-mcp.context.request :as ctx]      ;; on-session-end
            [hive-mcp.dns.result :as result]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-mcp.session.current :as session]
            [malli.core :as m]
            [hive-mcp.extensions.record-hooks :as record-hooks]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Kanban DONE Hook
;; =============================================================================

(defn- shown-title
  "The title of task `id` as the :kanban/history record hooks let it be
   shown outside the memory store (log lines, the channel broadcast): the
   hooked row's :title, nil when a hook drops the row or throws."
  [id title project-id]
  (try
    (:title (record-hooks/apply-hooks :kanban/history
                                      {:task-id id :title title :project-id project-id}))
    (catch Exception e
      (log/warn "Kanban DONE hook: history hook refused the title of" id ":" (ex-message e))
      nil)))

(defn on-kanban-done
  "Hook called when a kanban task moves to DONE.

   Writes the progress note through `mem-proto/add-entry!` (via
   crystal.persist). Returns {:success true :progress-note-id id :task task}
   or {:success false :error msg :task task}.

   The completed-task row is stamped with the writing session's id, so a
   scoped wrap harvests and clears its own rows and leaves a concurrent
   session's alone. Kanban 20260915164015-7e057e5b.

   The title leaves the memory store (log lines, the task-completed
   broadcast) only as the :kanban/history record hooks show it; a dropped
   row is announced without one."
  [{:keys [id title project-id _context _priority _started] :as task}]
  (let [shown (shown-title id title project-id)]
    (log/info "Kanban DONE hook triggered for task:" id shown "project-id:" project-id)
    (result/rescue nil
                   (do (ds/register-completed-task!
                        id {:title title
                            :project-id project-id
                            :session-id (result/rescue nil (session/session-id {:project-id project-id}))})
                       (log/debug "Registered completed task in DataScript:" id "project-id:" project-id)))
    (let [progress-note (crystal/task-to-progress-note
                         (assoc task :completed-at (.toString (java.time.Instant/now))))
          {:keys [results error]} (persist/persist-wraps!
                                   [{:pid project-id :entry progress-note}])
          {note-id :id ok? :success? note-error :error} (first results)]
      (if ok?
        (do
          (log/info "Created progress note for completed task:" id)
          (when (channel/server-connected?)
            (channel/broadcast! (cond-> {:type "task-completed"
                                         :task-id id
                                         :progress-note-id note-id}
                                  shown (assoc :title shown))))
          {:success true :progress-note-id note-id :task task})
        (let [msg (or note-error error "progress-note persist returned no id")]
          (log/error "Failed to create progress note:" msg)
          {:success false :error msg :task task})))))

(m/=> on-kanban-done [:=> [:cat [:map [:id {:optional true} :any] [:title {:optional true} :any] [:project-id {:optional true} [:maybe :string]]]] [:or [:map [:success [:= true]] [:progress-note-id :any] [:task :map]] [:map [:success [:= false]] [:error :any] [:task :map]]]])

(defn extract-task-from-kanban-entry
  "Extract task data from a kanban memory entry."
  [entry]
  (let [content (:content entry)
        project-id (some (fn [tag]
                           (when (and (string? tag) (str/starts-with? tag "scope:project:"))
                             (subs tag (count "scope:project:"))))
                         (:tags entry))]
    (if (map? content)
      (cond-> {:id (:id entry)
               :title (:title content)
               :context (:context content)
               :priority (or (:priority content) "medium")
               :started (:started content)
               :status (:status content)}
        project-id (assoc :project-id project-id))
      (cond-> {:id (:id entry)
               :title (str content)
               :context nil
               :priority "medium"
               :started nil
               :status "done"}
        project-id (assoc :project-id project-id)))))

(m/=> extract-task-from-kanban-entry [:=> [:cat [:maybe [:map [:id {:optional true} :any] [:content {:optional true} :any] [:tags {:optional true} [:maybe [:sequential :any]]]]]] [:map [:id :any] [:title :any] [:context :any] [:priority :any] [:started :any] [:status :any] [:project-id {:optional true} :string]]])

;; =============================================================================
;; Memory Access Hook
;; =============================================================================

(defn on-memory-accessed
  "Hook called when memory entries are accessed."
  [{:keys [entry-ids source session project] :as _params}]
  (let [current-session (or session (crystal/session-id))]
    (doseq [entry-id entry-ids]
      (let [event (recall/create-recall-event
                   {:source source
                    :session current-session
                    :project project
                    :explicit? (not (contains? #{"catchup" "wrap"} source))})]
        (recall/buffer-recall! entry-id event)))
    {:tracked (count entry-ids)
     :source source}))

(m/=> on-memory-accessed [:=> [:cat [:map [:entry-ids {:optional true} [:maybe [:sequential :any]]] [:source {:optional true} :any] [:session {:optional true} [:maybe :string]] [:project {:optional true} :any]]] [:map [:tracked [:int {:min 0}]] [:source :any]]])

;; =============================================================================
;; Auto-Wrap Session-End Handler
;; =============================================================================

(defn clear-harvested!
  "Retract exactly the session-registry rows this wrap consumed.

   `harvest-all` reports what it actually read as :harvested-task-ids and
   :harvested-movement-ids, and the 1-arity clears retract only those. The
   0-arity clears are the reset button -- they retract every row in the store
   regardless of owner, and calling them at the end of a wrap is what let the
   first session to finish destroy everyone else's unharvested records.

   Refuses to clear anything when the harvest was UNSCOPED (no session-ref):
   an unscoped harvest read rows it does not own, so clearing what it read
   would delete another session's rows by a different route.
   Kanban 20260915164015-7e057e5b."
  [session-ref harvested]
  (if-not (:session/id session-ref)
    (do (log/debug "clear-harvested!: unscoped harvest, clearing nothing")
        {:tasks 0 :movements 0 :skipped :unscoped})
    (let [task-ids (vec (:harvested-task-ids harvested))
          mv-ids   (vec (:harvested-movement-ids harvested))
          tasks    (result/rescue 0 (ds/clear-completed-tasks! task-ids))
          mvs      (result/rescue 0 (ds/clear-kanban-movements! mv-ids))]
      (log/info "clear-harvested!: retracted" tasks "tasks and" mvs
                "movements for session" (:session/id session-ref))
      {:tasks tasks :movements mvs})))

(m/=> clear-harvested! [:=> [:cat [:maybe :map] [:maybe [:map [:harvested-task-ids {:optional true} [:maybe [:sequential :any]]] [:harvested-movement-ids {:optional true} [:maybe [:sequential :any]]]]]] [:or [:map [:tasks [:= 0]] [:movements [:= 0]] [:skipped [:= :unscoped]]] [:map [:tasks :int] [:movements :int]]]])

(defn- on-session-end
  "Handler for session-end event.

   It fires only when the process ends (JVM shutdown, or the halt of the hooks
   system), so it names no :lineage and takes what every session of the project
   left behind.

   This is the LIVE wrap path. It resolves the SessionRef this process runs as
   and hands it to the harvest, so the wrap reads only the rows it owns; then it
   clears EXACTLY the ids it harvested, and only once a summary of them is
   stored: without one everything it took goes back. Before that pairing, the first wrap on a
   box harvested the whole store and cleared the whole store, destroying every
   concurrent session's unharvested records. Kanban 20260915164015-7e057e5b."
  [event-ctx]
  (log/info "Auto-wrap triggered on session-end:" (:reason event-ctx "shutdown"))
  (let [r (result/try-effect* :crystal/session-end-failed
            (let [dir (or (:directory event-ctx) (ctx/current-directory))
                  agent-id (or (:agent-id event-ctx) (ctx/current-agent-id))
                  ref (result/rescue nil (session/session-ref {:project-id (:project-id event-ctx)}))
                  harvested (collect/harvest-all {:directory dir
                                                  :agent-id agent-id
                                                  :session-ref ref})
                  result (try (synthesis/synthesize harvested)
                              (catch Throwable t
                                (collect/give-back! harvested)
                                (throw t)))]
              (if (:summary-id result)
                (clear-harvested! ref harvested)
                (collect/give-back! harvested))
              (when (channel/server-connected?)
                (channel/broadcast! {:type "session-ended"
                                     :wrap-completed true
                                     :session (:session result)
                                     :project-id (:project-id result)
                                     :stats (:stats result)}))
              (log/info "Auto-wrap completed:" (:summary-id result) "project:" (:project-id result))
              {:success true
               :summary-id (:summary-id result)
               :project-id (:project-id result)
               :stats (:stats result)}))]
    (if (result/ok? r)
      (:ok r)
      {:success false :error (:message r)})))

;; =============================================================================
;; Hook Registration
;; =============================================================================

(defonce ^:private hooks-registered? (atom false))

(defn register-hooks!
  "Register crystal hooks with the event system."
  [registry]
  (when-not @hooks-registered?
    (log/info "Registering crystal hooks")
    (hooks/register-hook registry :session-end on-session-end)
    (log/info "Registered auto-wrap handler for :session-end")
    (when (channel/server-connected?)
      (result/rescue nil
                     (log/debug "Channel hooks registered")))
    (reset! hooks-registered? true)
    {:registered true}))

(m/=> register-hooks! [:=> [:cat :any] [:maybe [:map [:registered [:= true]]]]])

(comment
  ;; When a kanban task completes
  (on-kanban-done {:id "task-123"
                   :title "Implement crystal module"
                   :context "Part of progressive crystallization feature"
                   :priority "high"
                   :started "2026-01-04T10:00:00"})

  ;; Harvest session data for wrap
  (harvest-all)

  ;; Crystallize the session
  (crystallize-session (harvest-all)))
