(ns hive-mcp.crystal.harvest.collect
  "Harvest collection — gathers session data from all sources in parallel.

   Provides harvest-all which orchestrates 8 sources (progress, tasks, commits,
   recalls, hivemind, kanban, kg-edges, kanban-movements) and returns a unified
   harvested map.

   Uses JVM-native direct access (Chroma, git subprocess, DataScript) to bypass
   Emacs single-threaded serialization. Legacy Emacs-based fallbacks kept for
   on-kanban-done compatibility.

   Extracted from crystal/hooks.clj (Wave 2) — CPPB Collect layer.

   DDD: Infrastructure service — IO collection from multiple sources."
  (:require [hive-mcp.crystal.core :as crystal]
            [hive-mcp.crystal.recall :as recall]
            [hive-spi.editor.services :as svc]
            [hive-mcp.swarm.datascript :as ds]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.tools.memory.scope :as scope]
            [hive-mcp.vectordb.facade :as facade]
            [hive-mcp.knowledge-graph.edges :as kg-edges]
            [hive-mcp.dns.result :as result]
            [hive-mcp.events.core :as ev]
            [hive-mcp.concurrency.pool :as pool]
            [hive-mcp.channel.piggyback :as piggyback]
            [clojure.data.json :as json]
            [clojure.java.shell :refer [sh]]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-mcp.crystal.harvest.attribution :as attr]
            [hive-mcp.crystal.harvest.partition :as part]
            [hive-mcp.session.current :as session]
            [hive-mcp.project.tree :as tree]
            [hive-mcp.crystal.harvest.git-scopes :as git-scopes]
            [malli.core :as m]
            [hive-mcp.crystal.harvest.by-scope :as bs]
            [malli.util :as mu]
            [hive-mcp.crystal.ownership :as ownership]
            [hive-mcp.crystal.harvest.ledger :as ledger]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- dispatch-safe
  "Dispatch OP through the :vessel :dispatch capability with timeout.
   Returns {:success :result :error :timed-out}."
  [op timeout-ms]
  (let [r (result/try-effect* :elisp/eval-failed
                              (svc/invoke :vessel :dispatch op timeout-ms))]
    (if (result/ok? r)
      (let [v (:ok r)]
        (when (:timed-out v)
          (log/warn "dispatch-safe: timed out"))
        v)
      {:success false :error (:message r)})))

(defn- parse-json-safe
  "Parse JSON string, returning nil on failure."
  [s]
  (result/rescue nil (json/read-str s :key-fn keyword)))

(defn- harvest-error
  "Structured error map for a failed harvest source.

   Shape: {:type :harvest-failed :fn FN-NAME :msg MSG}. Returned under the
   :error key of the harvest result AND carried verbatim as the :context of
   the :system/error telemetry event — one map, one source of truth.
   `harvest-all` aggregates these under :errors."
  [fn-name msg]
  {:type :harvest-failed
   :fn fn-name
   :msg (str msg)})

(defn- emit-harvest-error!
  "Dispatch [:system/error ...] telemetry for ERR, a `harvest-error` map.

   Returns nil. Never throws: a missing :system/error handler or a failing
   effect must not break the harvest it observes."
  [err]
  (result/rescue nil
                 (ev/dispatch [:system/error
                               {:error-type (:type err)
                                :source (str "crystal.harvest.collect/" (:fn err))
                                :message (:msg err)
                                :context err}]))
  nil)

;; =============================================================================
;; Legacy Emacs-based Harvest Functions
;; =============================================================================
;; Kept for fallback and compatibility. Prefer direct-* versions.

(def HarvestOpts
  "Options every harvester accepts. nil means 'use the request context'."
  [:maybe [:map
           [:directory   {:optional true} [:maybe :string]]
           [:agent-id    {:optional true} [:maybe :string]]
           [:session-ref {:optional true} [:maybe :map]]
           [:parent-of   {:optional true} [:maybe [:map-of :string :string]]]
           [:lineage     {:optional true} [:maybe [:set :string]]]
           [:spans       {:optional true} [:maybe ownership/Spans]]
           [:roots       {:optional true} [:maybe [:sequential :string]]]
           [:peek?       {:optional true} [:maybe :boolean]]]])

(def HarvestErr
  "A source failure carried under :error / :errors."
  [:map [:type [:enum :harvest-failed :harvest-timeout :git-failed]] [:fn {:optional true} :string]])

(defn ^:deprecated harvest-session-progress
  "DEPRECATED: Use harvest-all (direct Chroma access). Legacy Emacs roundtrip version."
  ([] (harvest-session-progress nil))
  ([{:keys [directory]}]
   (result/rescue {:notes [] :count 0}
                  (let [dir (or directory (ctx/current-directory))
                        project-id (when dir (scope/get-current-project-id dir))
                        session-tag (crystal/session-tag)
                        op (cond-> {:op :crystal/session-notes}
                             project-id (assoc :project-id project-id))
                        {:keys [success result error]} (dispatch-safe op 12000)]
                    (if success
                      (let [raw-notes (parse-json-safe result)
                            notes (filterv map? (if (sequential? raw-notes) raw-notes []))]
                        {:notes notes
                         :count (count notes)
                         :session session-tag
                         :project-id project-id})
                      (let [err (harvest-error "harvest-session-progress" error)]
                        (log/error "harvest-session-progress: Emacs query failed:" error)
                        (emit-harvest-error! err)
                        {:notes []
                         :count 0
                         :error err}))))))

(m/=> harvest-session-progress
      [:function
       [:=> [:cat] [:map [:notes [:vector :map]] [:count [:int {:min 0}]] [:error {:optional true} HarvestErr]]]
       [:=> [:cat HarvestOpts] [:map [:notes [:vector :map]] [:count [:int {:min 0}]] [:error {:optional true} HarvestErr]]]])

(defn ^:deprecated harvest-completed-tasks
  "DEPRECATED: Use harvest-all (direct DataScript+Chroma access). Legacy Emacs roundtrip version."
  ([] (harvest-completed-tasks nil))
  ([{:keys [directory]}]
   (result/rescue {:tasks [] :count 0 :ds-count 0 :emacs-count 0}
                  (let [dir (or directory (ctx/current-directory))
                        project-id (when dir (scope/get-current-project-id dir))
                        ds-result (result/try-effect*
                                   :harvest/datascript-failed
                                   (->> (ds/get-completed-tasks-this-session
                                         :project-id project-id)
                                        (mapv (fn [t]
                                                {:id (:completed-task/id t)
                                                 :title (:completed-task/title t)
                                                 :completed-at (:completed-task/completed-at t)
                                                 :agent-id (:completed-task/agent-id t)
                                                 :source :datascript}))))
                        ds-ok? (result/ok? ds-result)
                        ds-tasks (if ds-ok? (:ok ds-result) [])
                        op (cond-> {:op :crystal/kanban-notes}
                             project-id (assoc :project-id project-id))
                        {:keys [success result error]} (dispatch-safe op 15000)
                        emacs-tasks (if success
                                      (let [parsed (parse-json-safe result)]
                                        (->> (if (sequential? parsed) parsed [])
                                             (filter map?)
                                             (mapv #(assoc % :source :emacs))))
                                      [])
                        all-tasks (concat ds-tasks emacs-tasks)
                        failures (cond-> []
                                   (not ds-ok?) (conj (str "datascript: " (:message ds-result)))
                                   (not success) (conj (str "emacs: " error)))
                        err (when (seq failures)
                              (harvest-error "harvest-completed-tasks"
                                             (str/join "; " failures)))]
                    (when err
                      (log/error "harvest-completed-tasks: source failed:" (:msg err))
                      (emit-harvest-error! err))
                    (cond-> {:tasks all-tasks
                             :count (count all-tasks)
                             :ds-count (count ds-tasks)
                             :emacs-count (count emacs-tasks)
                             :project-id project-id}
                      err (assoc :error err))))))

(m/=> harvest-completed-tasks
      [:function
       [:=> [:cat] [:map [:tasks [:sequential :map]] [:count [:int {:min 0}]] [:ds-count [:int {:min 0}]] [:emacs-count [:int {:min 0}]] [:error {:optional true} HarvestErr]]]
       [:=> [:cat HarvestOpts] [:map [:tasks [:sequential :map]] [:count [:int {:min 0}]] [:ds-count [:int {:min 0}]] [:emacs-count [:int {:min 0}]] [:error {:optional true} HarvestErr]]]])

(defn ^:deprecated harvest-git-commits
  "DEPRECATED: Use harvest-all (direct JVM subprocess). Legacy Emacs roundtrip version."
  ([] (harvest-git-commits nil))
  ([{:keys [directory agent-id]}]
   (result/rescue {:commits [] :count 0}
                  (let [dir (or directory (ctx/current-directory))
                        effective-agent (or agent-id (ctx/current-agent-id))
                        start (or (crystal/get-session-start effective-agent)
                                  (crystal/get-session-start "_global")
                                  (crystal/get-session-start nil))
                        since (if start (.toString start) "midnight")
                        op (cond-> {:op :crystal/git-commits :since since}
                             dir (assoc :directory dir))
                        {:keys [success result error]} (dispatch-safe op 10000)]
                    (if success
                      (let [commits (when (and result (not (str/blank? result)))
                                      (str/split-lines (str/trim result)))]
                        {:commits (or commits [])
                         :count (count (or commits []))
                         :directory dir})
                      (let [err (harvest-error "harvest-git-commits" error)]
                        (log/error "harvest-git-commits: Emacs command failed:" error)
                        (emit-harvest-error! err)
                        {:commits []
                         :count 0
                         :error err}))))))

(m/=> harvest-git-commits
      [:function
       [:=> [:cat] [:map [:commits [:sequential :string]] [:count [:int {:min 0}]] [:error {:optional true} HarvestErr]]]
       [:=> [:cat HarvestOpts] [:map [:commits [:sequential :string]] [:count [:int {:min 0}]] [:error {:optional true} HarvestErr]]]])

;; =============================================================================
;; Direct Harvest Functions (bypass Emacs — JVM-native)
;; =============================================================================

(defn- tag-id
  "The part of tag T after PREFIX, nil when T does not start with it."
  [t prefix]
  (when (and (string? t) (str/starts-with? t prefix))
    (subs t (count prefix))))

(defn- entry-authors
  "The agents the tags of memory entry ENTRY name as its writer. The
   `agent-session:` tag is who made the request, `agent:` what the caller put
   down, so beside a session an `agent:` counts only when the session is a
   process of that ling (`<slave-id>:<instance>`)."
  [entry]
  (let [ids      (fn [prefix] (keep #(tag-id % prefix) (:tags entry)))
        sessions (ids "agent-session:")]
    (cond->> (ids "agent:")
      (seq sessions) (filter (fn [id] (and (not= ctx/coordinator-role id)
                                           (some #(str/starts-with? % (str id ":")) sessions))))
      :always        (concat sessions))))

(defn authored-by-lineage?
  "True when memory entry ENTRY was written by an agent of LINEAGE
   (`entry-authors`), at a time the agent was LINEAGE's. Pure. The bare
   `coordinator` role is never in a lineage, so the shared `agent:coordinator`
   tag attributes nothing; the per-session `agent-session:coordinator:<hex>` tag
   does. Kanban 20261214102140-0d437abb."
  [entry lineage]
  (boolean (some #(ownership/names? lineage % (:created entry)) (entry-authors entry))))

(m/=> authored-by-lineage? [:=> [:cat [:maybe :map] ownership/Lineage] :boolean])

(defn scope-rows-by-agent
  "Keep the registry rows whose AGENT-KEY value is in LINEAGE at the time under
   AT-KEY. Pure. A nil lineage means the caller asked for no scoping and ROWS
   come back as they are; with a lineage, a row that names no agent cannot be
   attributed to the caller and is dropped.
   Kanban 20261214102140-0d437abb."
  [rows agent-key at-key lineage]
  (if (nil? lineage)
    rows
    (filterv #(ownership/names? lineage (get % agent-key) (get % at-key)) rows)))

(m/=> scope-rows-by-agent [:=> [:cat [:maybe [:sequential [:maybe :map]]] :keyword :keyword [:maybe ownership/Lineage]] [:sequential :any]])

(defn scope-task-harvest
  "Narrow a `harvest-tasks-direct` result to LINEAGE. Pure. A DataScript row is
   the caller's when its :agent-id is in the lineage; a Chroma card note when
   it carries a lineage `agent:`/`agent-session:` tag. nil lineage: unchanged.
   Kanban 20261214102140-0d437abb."
  [h lineage]
  (if (nil? lineage)
    h
    (let [mine (filterv #(if (= :chroma (:source %))
                           (authored-by-lineage? % lineage)
                           (ownership/names? lineage (:agent-id %) (:completed-at %)))
                        (:tasks h))]
      (assoc h :tasks mine :count (count mine)
             :ds-count (count (filter #(= :datascript (:source %)) mine))
             :chroma-count (count (filter #(= :chroma (:source %)) mine))))))

(m/=> scope-task-harvest [:=> [:cat [:maybe :map] [:maybe ownership/Lineage]] [:maybe :map]])

(defn scope-kanban-activity
  "Narrow a `harvest-kanban-activity` result to LINEAGE by :agent-id. Pure."
  [h lineage]
  (if (nil? lineage)
    h
    (let [mine (scope-rows-by-agent (:tasks-completed h) :agent-id :completed-at lineage)]
      (assoc h :tasks-completed mine :completed-count (count mine)))))

(m/=> scope-kanban-activity [:=> [:cat [:maybe :map] [:maybe ownership/Lineage]] [:maybe :map]])

(defn scope-kanban-movements
  "Narrow a `harvest-kanban-movements-direct` result to LINEAGE by the
   movement's :kanban-movement/agent-id, recomputing :count and :transitions.
   Pure. A movement stamped with no agent cannot be attributed and is dropped."
  [h lineage]
  (if (nil? lineage)
    h
    (let [mine (scope-rows-by-agent (:movements h) :kanban-movement/agent-id :kanban-movement/at lineage)]
      (assoc h :movements mine :count (count mine)
             :transitions (frequencies
                           (map #(str (or (:kanban-movement/from %) "nil") "->" (:kanban-movement/to %))
                                mine))))))

(m/=> scope-kanban-movements [:=> [:cat [:maybe :map] [:maybe ownership/Lineage]] [:maybe :map]])

(defn moved-cards
  "The cards a harvest's kanban movements moved: [{:id :from :to :title}] in
   movement order. Pure. This is what the wrap's `kanban->done` count counts,
   so a reader can check the count against the board.
   Kanban 20261214102140-0d437abb."
  [kanban-movements]
  (mapv (fn [mv] {:id (:kanban-movement/task-id mv)
                  :from (:kanban-movement/from mv)
                  :to (:kanban-movement/to mv)
                  :title (:kanban-movement/title mv)})
        (:movements kanban-movements)))

(m/=> moved-cards [:=> [:cat [:maybe :map]] [:vector :map]])

(defn- harvest-progress-direct
  "Harvest progress notes directly from Chroma (no Emacs roundtrip).

   :lineage, when given, keeps only the notes written by the caller or its
   lings; without it every author's ephemeral notes in the project come back."
  [{:keys [directory lineage]}]
  (result/rescue {:notes [] :count 0}
                 (let [dir (or directory (ctx/current-directory))
                       project-id (when dir (scope/get-current-project-id dir))
                       t0 (System/currentTimeMillis)
                       raw (facade/query-entries :type "note"
                                                 :project-id (or project-id "global")
                                                 :limit 100)
                       notes (->> raw
                                  (filter #(= "ephemeral" (:duration %)))
                                  (filter #(or (nil? lineage) (authored-by-lineage? % lineage)))
                                  (take 50)
                                  vec)
                       ms (- (System/currentTimeMillis) t0)]
                   (log/info "harvest-progress-direct:" (count notes) "notes in" ms "ms"
                             "(from" (count raw) "total entries)")
                   {:notes notes
                    :count (count notes)
                    :project-id project-id})))

(defn- harvest-tasks-direct
  "Harvest completed tasks from DataScript + Chroma (no Emacs roundtrip).

   :session-ref scopes the DataScript read to the rows this wrap OWNS. Without
   it the read is fleet-wide and a wrap reports another session's completions
   as its own. Kanban 20260915164015-7e057e5b.

   Reports :count alongside :tasks. Every sibling harvester reports a count and
   assemble-harvest-result reads (:count tasks) for :summary/:task-count, but
   this one set :count only on its FAILURE fallback -- so a SUCCESSFUL task
   harvest reported nil and a failed one reported 0, which is backwards. The nil
   then threw out of the >= comparison in golden-harvest-rich-keys."
  [{:keys [directory session-ref parent-of]}]
  (result/rescue {:tasks [] :count 0 :ds-count 0 :chroma-count 0}
                 (let [dir (or directory (ctx/current-directory))
                       project-id (when dir (scope/get-current-project-id dir))
                       t0 (System/currentTimeMillis)
                       ds-tasks (result/rescue []
                                               (->> (ds/get-completed-tasks-this-session
                                                     :project-id project-id
                                                     :session-ref session-ref
                                                     :parent-of parent-of)
                                                    (mapv (fn [t]
                                                            {:id (:completed-task/id t)
                                                             :title (:completed-task/title t)
                                                             :completed-at (:completed-task/completed-at t)
                                                             :agent-id (:completed-task/agent-id t)
                                                             :source :datascript}))))
                       chroma-tasks (result/rescue []
                                                   (let [entries (facade/query-entries :type "note"
                                                                                       :tags ["kanban"]
                                                                                       :project-id (or project-id "global")
                                                                                       :limit 50)]
                                                     (->> entries
                                                          (filter map?)
                                                          (mapv #(assoc % :source :chroma)))))
                       all-tasks (concat ds-tasks chroma-tasks)
                       ms (- (System/currentTimeMillis) t0)]
                   (log/info "harvest-tasks-direct:" (count all-tasks) "tasks in" ms "ms"
                             "(ds:" (count ds-tasks) "chroma:" (count chroma-tasks) ")")
                   {:tasks all-tasks
                    :count (count all-tasks)
                    :ds-count (count ds-tasks)
                    :chroma-count (count chroma-tasks)
                    :project-id project-id})))

(defn- git-log-since
  "GitLog reader for `git-scopes/harvest-descendant-commits`: one-line commits
   in DIR since SINCE, or {:error ...} when git fails."
  [since dir]
  (let [{:keys [exit out err]} (sh "git" "log" (str "--since=" since) "--oneline" :dir dir)]
    (if (zero? exit)
      {:commits (if (str/blank? out) [] (str/split-lines (str/trim out)))}
      {:error {:type :git-failed :exit exit :err err}})))

(defn- with-descendant-commits
  "ROOT-RESULT plus the commits of descendant projects of DIR's project that
   live in their own git repositories (HCR, include_descendants semantics).
   A project with no such descendants gets ROOT-RESULT unchanged.
   Kanban 20260516114613-10aeb0be."
  [root-result dir since]
  (result/rescue root-result
                 (let [pid (when dir (scope/get-current-project-id dir))
                       repos (when pid
                               (git-scopes/descendant-repos
                                (:project/git-root (tree/query-project-by-id pid))
                                (keep tree/query-project-by-id
                                      (sort (tree/get-descendant-ids pid)))))]
                   (if (seq repos)
                     (git-scopes/merge-commit-sets
                      root-result
                      (git-scopes/harvest-descendant-commits (partial git-log-since since) repos))
                     root-result))))

(defn- session-start
  "Boundary: when the work of a wrap began: the earliest start recorded for one
   of ROOTS, else that of AGENT-ID, else the server's. A root nothing was
   recorded for answers the server's, so that one is not taken for its own."
  [agent-id roots]
  (let [server (crystal/get-session-start nil)]
    (or (first (sort (remove #{server} (keep crystal/get-session-start roots))))
        (crystal/get-session-start agent-id)
        (crystal/get-session-start "_global")
        server)))

(defn- read-since
  "Pure: how far back the shouts and KG edges of a wrap are read: to START, or
   to where one of the stretches of CLAIM begins, when that is earlier. A ling
   goes on working after its coordinator's wrap, before the coordinator's next
   session start is recorded."
  [^java.time.Instant start claim]
  (let [begins (into (if start [(.toEpochMilli start)] [])
                     (comp (mapcat val) (map first) (filter pos?))
                     (:spans claim))]
    (when (seq begins) (java.time.Instant/ofEpochMilli (apply min begins)))))

(defn- harvest-commits-direct
  "Harvest git commits since START via JVM subprocess (no Emacs roundtrip)."
  [{:keys [directory ^java.time.Instant start]}]
  (result/rescue {:commits [] :count 0}
                 (let [dir (or directory (ctx/current-directory))
                       since (if start (.toString start) "midnight")
                       t0 (System/currentTimeMillis)
                       {:keys [exit out err]} (sh "git" "log"
                                                  (str "--since=" since)
                                                  "--oneline"
                                                  :dir (or dir "."))
                       ms (- (System/currentTimeMillis) t0)]
                   (if (zero? exit)
                     (let [commits (when (and out (not (str/blank? out)))
                                     (str/split-lines (str/trim out)))]
                       (log/info "harvest-commits-direct:" (count (or commits [])) "commits in" ms "ms")
                       (with-descendant-commits
                         {:commits (or commits [])
                          :count (count (or commits []))
                          :directory dir}
                         dir since))
                     (do
                       (log/warn "harvest-commits-direct: git failed exit=" exit "err=" err "in" ms "ms")
                       ;; An umbrella that is not itself a git repository still
                       ;; harvests the repositories of its descendants.
                       (with-descendant-commits
                         {:commits []
                          :count 0
                          :error {:type :git-failed :exit exit :err err}}
                         dir since))))))

(defn- harvest-hivemind-messages
  "Harvest hivemind shouts since SINCE (no Emacs roundtrip).

   :lineage, when given, is the `ownership/Lineage` whose shouts belong to this
   wrap: the caller's and its own lings'. Without it every author in the project
   (and every author's `global` shouts) is returned, which is how a wrap came
   to summarize other sessions' work. Kanban 20261002152638-34671747."
  [{:keys [directory ^java.time.Instant since lineage]}]
  (result/rescue {:messages [] :count 0}
                 (let [dir (or directory (ctx/current-directory))
                       project-id (when dir (scope/get-current-project-id dir))
                       since-ms (if since (.toEpochMilli since) 0)
                       t0 (System/currentTimeMillis)
                       fetched (piggyback/fetch-history :since since-ms
                                                        :limit (if lineage 5000 100)
                                                        :project-id project-id)
                       messages (if lineage
                                  (->> fetched (filter #(ownership/names? lineage (:a %) (:ts %))) (take 100) vec)
                                  fetched)
                       ms (- (System/currentTimeMillis) t0)]
                   (log/info "harvest-hivemind-messages:" (count messages) "shouts in" ms "ms"
                             "since" (or (some-> since .toString) "epoch")
                             "scoped?" (some? lineage))
                   {:messages (vec messages)
                    :count (count messages)
                    :project-id project-id})))

(defn- harvest-kanban-activity
  "Harvest kanban task activity for the session window.

   Scoped by :session-ref the same way harvest-tasks-direct is."
  [{:keys [directory session-ref parent-of]}]
  (result/rescue {:tasks-completed [] :completed-count 0}
                 (let [dir (or directory (ctx/current-directory))
                       project-id (when dir (scope/get-current-project-id dir))
                       t0 (System/currentTimeMillis)
                       completed (result/rescue []
                                   (let [raw (ds/get-completed-tasks-this-session
                                              :project-id project-id
                                              :session-ref session-ref
                                              :parent-of parent-of)]
                                     (->> raw
                                          (mapv (fn [t]
                                                  {:id (or (:completed-task/id t) (:id t))
                                                   :title (or (:completed-task/title t) (:title t))
                                                   :completed-at (or (:completed-task/completed-at t)
                                                                     (:completed-at t))
                                                   :agent-id (or (:completed-task/agent-id t)
                                                                  (:agent-id t))})))))
                       ms (- (System/currentTimeMillis) t0)]
                   (log/info "harvest-kanban-activity:" (count completed)
                             "completed tasks in" ms "ms")
                   {:tasks-completed completed
                    :completed-count (count completed)
                    :project-id project-id})))

(def ^:private harvested-edge-cap
  "The most KG edges one harvest carries, oldest first."
  200)

(defn- session-edges
  "Boundary: the KG edges written in PROJECT-ID since START, only those of
   LINEAGE when there is one. The cap applies after the authors are known, so
   the edges of a busy neighbour cannot crowd out the caller's own."
  [start project-id lineage]
  (let [since (fn [limit]
                (kg-edges/get-edges-since start
                                          :scope project-id
                                          :limit limit
                                          :exclude-relations #{:co-accessed}))]
    (vec (if lineage
           (take harvested-edge-cap (ownership/own-edges (since Integer/MAX_VALUE) lineage))
           (since harvested-edge-cap)))))

(defn- harvest-kg-edges-direct
  "Harvest the KG edges created since SINCE (no Emacs roundtrip), by the agents
   of :lineage when it is given."
  [{:keys [directory since lineage]}]
  (result/rescue {:edges [] :count 0 :by-relation {}}
                 (let [dir (or directory (ctx/current-directory))
                       project-id (when dir (scope/get-current-project-id dir))
                       t0 (System/currentTimeMillis)]
                   (if since
                     (let [edges (session-edges since project-id lineage)
                           by-relation (frequencies (map #(keyword (or (:kg-edge/relation %) "unknown")) edges))
                           ms (- (System/currentTimeMillis) t0)]
                       (log/info "harvest-kg-edges-direct:" (count edges) "edges in" ms "ms"
                                 "by-relation:" by-relation)
                       {:edges edges
                        :count (count edges)
                        :by-relation by-relation
                        :project-id project-id})
                     (do
                       (log/debug "harvest-kg-edges-direct: no session start, skipping")
                       {:edges [] :count 0 :by-relation {}})))))

(defn- harvest-kanban-movements-direct
  "Harvest kanban status transitions from DataScript (session-scoped).

   Scoped by :session-ref the same way harvest-tasks-direct is."
  [{:keys [directory session-ref parent-of]}]
  (result/rescue {:movements [] :count 0 :transitions {}}
                 (let [dir (or directory (ctx/current-directory))
                       project-id (when dir (scope/get-current-project-id dir))
                       t0 (System/currentTimeMillis)
                       movements (result/rescue []
                                   (ds/get-kanban-movements-this-session
                                    :project-id project-id
                                    :session-ref session-ref
                                    :parent-of parent-of))
                       transitions (reduce (fn [acc mv]
                                             (let [k (str (or (:kanban-movement/from mv) "nil")
                                                          "->"
                                                          (:kanban-movement/to mv))]
                                               (update acc k (fnil inc 0))))
                                           {}
                                           movements)
                       ms (- (System/currentTimeMillis) t0)]
                   (log/info "harvest-kanban-movements:" (count movements)
                             "movements in" ms "ms" "transitions:" transitions)
                   {:movements (vec movements)
                    :count (count movements)
                    :transitions transitions
                    :project-id project-id})))

;; =============================================================================
;; Harvest Result Assembly (pure)
;; =============================================================================

(defn scope-recalls
  "Keep the recall-buffer entries read by `lineage` in `project-id`. Pure.
   An event carries its reader as :agent-id, its :timestamp and its project as
   :project; an event that names no reader or no project cannot be attributed
   and is dropped."
  [recalls lineage project-id]
  (into {}
        (keep (fn [[id events]]
                (let [mine (filterv #(and (= project-id (:project %))
                                          (ownership/names? (or lineage #{}) (:agent-id %) (:timestamp %)))
                                    events)]
                  (when (seq mine) [id mine]))))
        recalls))

(m/=> scope-recalls [:=> [:cat [:maybe [:map-of :any [:sequential [:maybe :map]]]] [:maybe ownership/Lineage] [:maybe :string]]
                     [:map-of :any [:vector :map]]])

(defn assemble-harvest-result
  "Pure fn: assembles the final harvest result map from deref'd harvest data.
   No IO — only data transformation.

   Takes a single map of all harvested components and returns the unified
   result map with :progress-notes, :completed-tasks, :git-commits, etc."
  [{:keys [progress tasks commits recalls hivemind kanban kg-edges kanban-mvs
           session-timing memory-ids-created memory-ids-accessed
           dir effective-agent errors session]}]
  {:progress-notes      (:notes progress)
   :completed-tasks     (:tasks tasks)
   :git-commits         (:commits commits)
   :recalls             recalls
   :hivemind-messages   (:messages hivemind)
   :kanban-activity     kanban
   :kg-edges-created    kg-edges
   :kanban-movements    kanban-mvs
   :session-timing      session-timing
   :session-temporal    session-timing
   :memory-ids-created  memory-ids-created
   :memory-ids-accessed memory-ids-accessed
   :session             session
   :directory           dir
   :agent-id            effective-agent
   :summary {:progress-count       (:count progress)
             :task-count           (:count tasks)
             :commit-count         (:count commits)
             :recall-count         (count recalls)
             :hivemind-shout-count (:count hivemind)
             :kanban-completed     (:completed-count kanban)
             :kanban-closed-transitions (count (filter #(= "done" (name (or (:kanban-movement/to %) :unknown))) (:movements kanban-mvs)))
             :kg-edge-count        (:count kg-edges)
             :kanban-movement-count (:count kanban-mvs)
             :created-count        (count memory-ids-created)
             :accessed-count       (count memory-ids-accessed)
             ;; Per-type breakdown of memories created this session (decision,
             ;; convention, …). Feeds the wrap-notify projection so the hivemind
             ;; piggyback reports real counts instead of 0 decisions/0 conventions.
             :created-by-type      (frequencies (keep :type memory-ids-created))}
   :errors (when (seq errors) errors)})

(def HarvestSummary
  "The flat :summary counts of a harvest. Counts read from a source that
   failed without reporting one come through as nil."
  [:map
   [:progress-count [:maybe :int]] [:task-count [:maybe :int]] [:commit-count [:maybe :int]]
   [:recall-count :int] [:hivemind-shout-count [:maybe :int]] [:kanban-completed [:maybe :int]]
   [:kg-edge-count [:maybe :int]] [:kanban-movement-count [:maybe :int]]
   [:created-count :int] [:accessed-count :int]
   [:created-by-type [:map-of :any [:int {:min 1}]]]])

(def HarvestResult
  "The unified flat harvest map (`assemble-harvest-result` / `harvest-all`)."
  [:map
   [:progress-notes [:maybe [:sequential :any]]]
   [:completed-tasks [:maybe [:sequential :any]]]
   [:git-commits [:maybe [:sequential :any]]]
   [:recalls [:maybe [:map-of :any :any]]]
   [:hivemind-messages [:maybe [:sequential :any]]]
   [:kanban-activity [:maybe :map]]
   [:kg-edges-created [:maybe :map]]
   [:kanban-movements [:maybe :map]]
   [:session-temporal [:maybe :map]]
   [:memory-ids-created [:maybe [:sequential :any]]]
   [:memory-ids-accessed [:maybe [:sequential :any]]]
   [:session [:maybe :string]]
   [:summary HarvestSummary]
   [:errors [:maybe [:sequential :map]]]])

(m/=> assemble-harvest-result
      [:=> [:cat [:map
                  [:progress {:optional true} [:maybe [:map [:notes {:optional true} [:maybe [:sequential :any]]] [:count {:optional true} [:maybe :int]]]]]
                  [:tasks {:optional true} [:maybe [:map [:tasks {:optional true} [:maybe [:sequential :any]]] [:count {:optional true} [:maybe :int]]]]]
                  [:commits {:optional true} [:maybe [:map [:commits {:optional true} [:maybe [:sequential :any]]] [:count {:optional true} [:maybe :int]]]]]
                  [:recalls {:optional true} [:maybe [:map-of :any :any]]]
                  [:hivemind {:optional true} [:maybe [:map [:messages {:optional true} [:maybe [:sequential :any]]] [:count {:optional true} [:maybe :int]]]]]
                  [:kanban {:optional true} [:maybe [:map [:completed-count {:optional true} [:maybe :int]]]]]
                  [:kg-edges {:optional true} [:maybe [:map [:count {:optional true} [:maybe :int]]]]]
                  [:kanban-mvs {:optional true} [:maybe [:map [:count {:optional true} [:maybe :int]]]]]
                  [:session-timing {:optional true} [:maybe :map]]
                  [:memory-ids-created {:optional true} [:maybe [:sequential [:maybe :map]]]]
                  [:memory-ids-accessed {:optional true} [:maybe [:sequential :any]]]
                  [:errors {:optional true} [:maybe [:sequential :map]]]
                  [:session {:optional true} [:maybe :string]]]]
       HarvestResult])

;; =============================================================================
;; Harvest Orchestrator
;; =============================================================================

(defn- harvest-failure-fallback
  "The harvest returned when collection itself blows up: every source empty,
   one :harvest-failed error. A function, not a def, so :session is read at the
   moment of failure."
  []
  {:progress-notes []
   :completed-tasks []
   :git-commits []
   :recalls {}
   :hivemind-messages []
   :kanban-activity {:tasks-completed [] :completed-count 0}
   :kg-edges-created {:edges [] :count 0 :by-relation {}}
   :kanban-movements {:movements [] :count 0 :transitions {}}
   :session-temporal {:session-start nil :session-end nil :duration-minutes 0}
   :memory-ids-created []
   :memory-ids-accessed []
   :session (result/rescue "unknown" (crystal/session-id))
   :summary {:progress-count 0
             :task-count 0
             :commit-count 0
             :recall-count 0
             :hivemind-shout-count 0
             :kanban-completed 0
             :kg-edge-count 0
             :kanban-movement-count 0
             :created-count 0
             :accessed-count 0
             :created-by-type {}}
   :errors [{:type :harvest-failed :fn "harvest-all"}]})

(def ^:private harvest-timeout-ms 10000)

(defn- timeout-fallback
  "Pure: the value a source reports when it misses the harvest deadline."
  [base fn-name]
  (assoc base :error {:type :harvest-timeout :fn fn-name}))

(defn- start-harvest-sources!
  "Boundary: start the 8 parallel source reads on the IO pool. Returns a map of
   source key -> future. :writers is the `ownership/Lineage` every row is
   matched against; git commits name no agent and are taken as they are."
  [{:keys [dir project-id scoped writers start since]}]
  {:progress   (pool/with-io (harvest-progress-direct {:directory dir :lineage writers}))
   :tasks      (pool/with-io (scope-task-harvest (harvest-tasks-direct scoped) writers))
   :commits    (pool/with-io (harvest-commits-direct {:directory dir :start start}))
   :recalls    (pool/with-io (let [all (result/rescue {} (recall/get-buffered-recalls))]
                               (if writers
                                 (scope-recalls all writers project-id)
                                 all)))
   :hivemind   (pool/with-io (harvest-hivemind-messages {:directory dir :since since :lineage writers}))
   :kanban     (pool/with-io (scope-kanban-activity (harvest-kanban-activity scoped) writers))
   :kg-edges   (pool/with-io (harvest-kg-edges-direct {:directory dir :since since :lineage writers}))
   :kanban-mvs (pool/with-io (scope-kanban-movements (harvest-kanban-movements-direct scoped) writers))})

(defn- await-harvest-sources
  "Boundary: deref every source future against the harvest deadline. A source
   that misses it reports an empty value carrying a :harvest-timeout error."
  [futures]
  (let [await (fn [k base fn-name]
                (deref (get futures k) harvest-timeout-ms (timeout-fallback base fn-name)))]
    {:progress   (await :progress {:notes [] :count 0} "harvest-session-progress")
     :tasks      (await :tasks {:tasks [] :count 0} "harvest-completed-tasks")
     :commits    (await :commits {:commits [] :count 0} "harvest-git-commits")
     :recalls    (deref (:recalls futures) harvest-timeout-ms {})
     :hivemind   (await :hivemind {:messages [] :count 0} "harvest-hivemind-messages")
     :kanban     (await :kanban {:tasks-completed [] :completed-count 0} "harvest-kanban-activity")
     :kg-edges   (await :kg-edges {:edges [] :count 0 :by-relation {}} "harvest-kg-edges")
     :kanban-mvs (await :kanban-mvs {:movements [] :count 0 :transitions {}} "harvest-kanban-movements")}))

(defn- source-errors
  "Pure: the non-nil :error of each harvested source, in source order."
  [{:keys [progress tasks commits hivemind kanban kg-edges kanban-mvs]}]
  (filterv some? (map :error [progress tasks commits hivemind kanban kg-edges kanban-mvs])))

(defn- harvest-session-timing
  "Boundary: the temporal metadata of a session begun at START, empty when it
   cannot be read."
  [start]
  (result/rescue
   {:session-start nil :session-end nil :duration-minutes 0}
   (crystal/session-timing-metadata start (java.time.Instant/now))))

(defn- flush-created-ids!
  "Boundary: drain the buffered created-memory ids of PROJECT-ID. With a
   LINEAGE only what its agents wrote is taken: another session working in the
   same project keeps its entries for its own wrap."
  [project-id lineage]
  (result/rescue []
                 (if lineage
                   (recall/flush-created-ids! project-id lineage)
                   (recall/flush-created-ids! project-id))))

(defn- waiting-created-ids
  "Boundary: what `flush-created-ids!` would drain, left where it is."
  [project-id lineage]
  (let [entries (recall/get-created-ids)]
    (cond
      lineage    (first (ownership/split-created entries project-id lineage))
      project-id (first (recall/partition-by-project entries project-id))
      :else      entries)))

(defn- harvest-world
  "Boundary: resolve who and where this harvest is for. The swarm world is read
   ONCE for the whole harvest: a coordinator owns a row by walking the parent map
   upward, and paying for it per source would read the store three times.
   With SPANS it takes this wrap's :claim on them, last, so that nothing here
   can fail with the claim taken; with PEEK? it only reads what the claim would
   be. :writers is the `ownership/Lineage` the
   harvested rows are matched against, the finest one there is."
  [{:keys [directory agent-id session-ref parent-of lineage spans roots peek?]}]
  (let [now (System/currentTimeMillis)
        dir (or directory (ctx/current-directory))
        parent-of (or parent-of
                      (when session-ref
                        (result/rescue {} (session/parent-of))))
        effective-agent (or agent-id (ctx/current-agent-id))
        project-id (when dir (scope/get-current-project-id dir))
        start (session-start effective-agent roots)
        claim (when spans ((if peek? ledger/waiting ledger/take!) project-id spans now))]
    {:dir dir
     :effective-agent effective-agent
     :project-id project-id
     :lineage lineage
     :spans spans
     :claim claim
     :writers (or claim lineage)
     :start start
     :since (read-since start claim)
     :scoped {:directory dir :session-ref session-ref :parent-of parent-of}}))

(defn- log-harvest-timing!
  [t0 {:keys [progress tasks commits recalls hivemind kanban kg-edges kanban-mvs]} session-ref]
  (log/info "harvest-all: parallel collection" (- (System/currentTimeMillis) t0) "ms"
            "progress:" (:count progress) "tasks:" (:count tasks)
            "commits:" (:count commits) "recalls:" (count recalls)
            "hivemind:" (:count hivemind)
            "kanban:" (:completed-count kanban)
            "kg-edges:" (:count kg-edges)
            "kanban-mvs:" (:count kanban-mvs)
            "scoped-to:" (:session/id session-ref)))

(defn- finish-harvest
  "Pure: assemble the harvest map from the collected SOURCES and add what this
   harvest consumed (so the wrap clears exactly that and leaves a concurrent
   session's rows alone) and, for a caller-scoped harvest, the scope the
   synthesizer's own shout filter reads."
  [{:keys [dir effective-agent project-id lineage spans]} sources extras session-ref]
  (let [{:keys [tasks kanban-mvs]} sources]
    (cond->
     (assoc
      (assemble-harvest-result
       (merge sources
              extras
              {:dir dir
               :effective-agent effective-agent
               :errors (source-errors sources)}))
      :harvested-task-ids     (vec (distinct (keep :id (:tasks tasks))))
      :harvested-movement-ids (vec (distinct (keep :kanban-movement/id
                                                   (:movements kanban-mvs))))
      :cards-moved            (moved-cards kanban-mvs)
      :session-ref            session-ref)
      (or spans lineage) (assoc :project-id project-id
                                :coordination-agent-ids (vec (sort (if spans (keys spans) lineage)))))))

(defn- put-back!
  "Boundary: undo what a harvest TAKEN: its CREATED memories wait again, and its
   CLAIM is free for the next wrap."
  [{:keys [project-id claim created]}]
  (recall/restore-created-ids! created)
  (when claim (ledger/give-back! project-id claim)))

(defn give-back!
  "Boundary: put back what the harvest HARVESTED took, for a wrap that stored
   nothing. The memories wait in their buffer again and the next wrap counts
   what this one did not. A HARVESTED that took nothing, or that came from
   somewhere else, changes nothing."
  [harvested]
  (some-> harvested meta ::taken put-back!)
  nil)

(m/=> give-back! [:=> [:cat [:maybe :map]] :nil])

(defn give-back-unstored!
  "Boundary: `give-back!` for a wrap that writes one summary per scope and
   STORED those of some: the memories of every other scope wait again. STORED
   holds project ids, and :umbrella for what belongs to none. With nothing
   STORED all goes back."
  [harvested stored]
  (if (empty? stored)
    (give-back! harvested)
    (let [{:keys [project-id created]} (::taken (meta harvested))
          scope-of #(:pid (attr/attribute-memory-id-created project-id %))]
      (recall/restore-created-ids! (into [] (remove (comp stored scope-of)) created)))))

(m/=> give-back-unstored! [:=> [:cat [:maybe :map] [:set [:or [:= :umbrella] :string]]] :nil])

(defn harvest-all
  "Harvest all session data for wrap crystallization.
   Orchestrates 8 sources in parallel with 10s timeout.

   Returns map with :progress-notes, :completed-tasks, :git-commits, :recalls,
   :hivemind-messages, :kanban-activity, :kg-edges-created, :kanban-movements,
   :session-timing, :session-temporal, :memory-ids-created, :memory-ids-accessed,
   :session, :directory, :agent-id, :summary, :errors.

   Opts:
     :directory   -- working directory for project scoping
     :agent-id    -- agent identity for per-agent session timing
     :session-ref -- SessionRef of the wrap running this harvest. With it, the
                     three DataScript reads return only the rows this session
                     OWNS (its own subtree plus what it adopted); without it
                     they stay fleet-wide, which is the pre-2026-09-15
                     behaviour and is what every non-wrap caller still gets.
                     Kanban 20260915164015-7e057e5b.
     :parent-of   -- session-id -> parent session-id, for the ownership walk.
                     Derived from the swarm world when a ref is given and this
                     is absent.
     :lineage     -- the agent ids this harvest speaks for
                     (`crystal.wrap-scope/caller-scope`);
                     without it every author's activity is read.
     :spans       -- those ids with the times they were this session's. With
                     them each row is counted by one wrap only
                     (`crystal.harvest.ledger`).
     :roots       -- the agents among them the wrap was asked for; the harvest
                     reaches back to the earliest session start of these.
     :peek?       -- only show what a wrap would take, and take nothing. A
                     wrap that runs meanwhile misses nothing.

   Without :peek? the created memories and the counted time are TAKEN: a caller
   that then stores nothing hands the harvest to `give-back!`. A harvest that
   fails puts them back itself.

   CPPB: `harvest-world` (collect scope) -> `start-harvest-sources!` /
   `await-harvest-sources` (collect) -> `finish-harvest` (pure assemble)."
  ([] (harvest-all nil))
  ([{:keys [session-ref peek?], :as opts}]
   (result/rescue
    (harvest-failure-fallback)
    (let [{:keys [project-id claim start spans lineage] :as world} (harvest-world opts)
          taken (volatile! {:project-id project-id :claim (when-not peek? claim) :created []})]
      (try
        (let [t0 (System/currentTimeMillis)
              sources (await-harvest-sources (start-harvest-sources! world))
              _ (log-harvest-timing! t0 sources session-ref)
              ;; Whole spans, not the claim: the buffer gives each entry once.
              created ((if peek? waiting-created-ids flush-created-ids!) project-id (or spans lineage))
              _ (when-not peek? (vswap! taken assoc :created created))
              _ (log/info "harvest-all:" (if peek? "saw" "flushed") (count created)
                          "created-ids for project-id" project-id
                          "ids:" (mapv :id created))]
          (vary-meta (finish-harvest world sources
                                     {:session-timing (harvest-session-timing start)
                                      :memory-ids-created created
                                      :memory-ids-accessed (vec (keys (:recalls sources)))
                                      :session (crystal/session-id)}
                                     session-ref)
                     assoc ::taken @taken))
        (catch Throwable t
          (put-back! @taken)
          (throw t)))))))

(m/=> harvest-all
      [:function
       [:=> [:cat] HarvestResult]
       [:=> [:cat HarvestOpts] HarvestResult]])

(defn harvest-all-by-scope
  "Per-scope variant of `harvest-all`. Returns a `HarvestByScope` shape
   (`hive-mcp.crystal.harvest.by-scope/HarvestByScope`) — every datum
   tagged with the project-id it belongs to.

   Pipeline:
     1. `harvest-all` collects flat session data (current legacy path).
     2. `attribution/attribute-harvest` tags each datum with its pid;
        weak-attribution datums (commits, accessed-ids) inherit the
        harvest-context pid.
     3. `partition/partition-harvest-by-scope` distributes attributed
        datums into ScopeSlice buckets per pid + UmbrellaSlice for
        cross-cutting facts.

   Step 4 of the per-scope wrap emission plan
   (memory `20260504173159-46dc47f1`).

   Note: today's harvest sources still pre-filter by single project-id,
   so a single-scope session produces a `HarvestByScope` with one entry
   in `:by-scope` and the harvest-context pid as that entry's key. The
   shape contract is in place for step-5 fan-out; full multi-scope
   collection (dropping per-source filters or running harvest-all once
   per touched pid) lands as a step-4a follow-up after step-12 measures
   the gap on real sessions.

   Opts (forwarded to harvest-all):
     :directory  -- working directory for project scoping
     :agent-id   -- agent identity for per-agent session timing"
  ([] (harvest-all-by-scope nil))
  ([{:keys [directory agent-id] :as opts}]
   (let [legacy     (harvest-all opts)
         dir        (or directory (:directory legacy))
         source-pid (when dir (scope/get-current-project-id dir))
         attribution (attr/attribute-harvest legacy source-pid)
         hbs        (part/partition-harvest-by-scope attribution)]
     (log/info "harvest-all-by-scope:"
               "scopes:" (count (:by-scope hbs))
               "scope-datums:" (part/scope-datum-count hbs)
               "umbrella-datums:" (part/umbrella-datum-count hbs)
               "source-pid:" source-pid)
     (assoc (vary-meta hbs merge (select-keys (meta legacy) [::taken]))
            :directory dir
            :agent-id  (or agent-id (:agent-id legacy))
            :session   (:session legacy)
            ;; Carry the legacy summary alongside HarvestByScope for any
            ;; consumer that still wants flat counts during the migration
            ;; window. Step-5 may drop this once synthesis is fan-out.
            :summary   (:summary legacy)))))

(def HarvestByScopeWithSummary
  "`harvest-all-by-scope` output: a HarvestByScope carrying the legacy flat
   :summary. Merged (not `:and`-ed) so it generates."
  (mu/merge bs/HarvestByScope
            ;; carried verbatim from harvest-all's result, whatever it held
            [:map [:summary [:maybe [:map-of :keyword :any]]]]))

(m/=> harvest-all-by-scope
      [:function
       [:=> [:cat] HarvestByScopeWithSummary]
       [:=> [:cat HarvestOpts] HarvestByScopeWithSummary]])

(malli.core/=> harvest-world [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map] :map])