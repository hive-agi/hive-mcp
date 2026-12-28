(ns hive-mcp.tools.agent.reconcile
  "Reconcile Emacs-side swarm rows against live agents before status merges them.

   Emacs introspection mints `:orphan` rows from process buffers its slave hash
   does not know, under ids like `swarm-<name>-orphan`. Such a row may stand for
   an agent the DataScript registry already holds (a duplicate), one that is
   live but unregistered (it shouted), or nothing alive at all.

   The slave hash also outlives this JVM: a row for a ling this JVM no longer
   runs keeps answering `:working` until Emacs clears it (`swarm/list-lings`).
   A row from it whose registry row was retired (boot reconciliation marks
   every rehydrated in-JVM ling `:zombie`) has no live loop in this JVM: it
   becomes `:orphaned` with a reason and the time of its last event, so it
   can never pass for a `:working` ling.

   Besides dead orphans, a row is HIDDEN for one of two reasons: the END of
   its run is recorded (hive-mcp.channel.heard-ledger), its run did not start
   after it, and its backend no longer holds the ling (`ended-row?`); or it
   is an `:orphaned` row whose run was continued under a later generation
   name (-wgN). Silence, an idle row or a backend that does not know the id
   never hides one by itself. Such a row stays listed and carries the
   mark `:unconfirmed` with its age, after the others (`mark-unconfirmed`).
   Whatever is unknown keeps the row: one ghost too many beats one hidden
   ling."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-mcp.hivemind.state :as hm-state]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.channel.audience :as audience]
            [hive-mcp.await.domain :as await-domain]
            [hive-mcp.await.lineage :as lineage]
            [hive-mcp.await.registry :as await-registry]
            [malli.core :as m]
            [hive-mcp.agent.ling.headless-registry :as headless-registry]
            [hive-mcp.agent.ling.terminal-registry :as terminal-registry]
            [hive-spi.addon.headless :as headless]
            [hive-mcp.channel.heard-ledger :as heard]
            [hive-weave.safe :as weave]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Port
;; =============================================================================

(defprotocol ILivenessEvidence
  (evidence [this agent-id]
    "What is known about `agent-id`: :registered (a registry row exists),
     :heard (the hivemind has seen it shout) or :none."))

(defprotocol IRetirementEvidence
  (retired-row [this agent-id]
    "The registry row of `agent-id` when that row is retired (`:alive?`
     false or a dead status), else nil."))

(defprotocol IRegistryRow
  (registry-row [this agent-id]
    "The registry row whose id is `agent-id`, stale or retired ones included,
     never one that only carries it as a name; nil when there is none."))

(defprotocol IRunEndEvidence
  (run-end [this agent-id]
    "The recorded end of the last run of `agent-id` as {:ended-at ms :how kw},
     or nil when no end of it is recorded (unknown is not ended)."))

(defprotocol ILastSign
  (last-sign-age [this agent-id]
    "Milliseconds since the last sign of life of `agent-id`, or nil when
     unknown."))

(defprotocol IAwaiterEvidence
  (awaiter-live? [this agent-id]
    "True when a live awaiter belongs to `agent-id`."))

(defprotocol ILoopEvidence
  (loop-evidence [this agent-id]
    "What the registered headless backends say of a session of `agent-id`:
     :held (one holds it and its run is not over), :over (one still knows it,
     but its run is over), :none (every backend asked answered that it does
     not know the id), or :unknown when one could not answer or none is
     registered. Only :none lets a silent row carry the `:unconfirmed` mark;
     only :none and :over let a recorded end count (`ended-row?`)."))

(def silence-bound-ms
  "How long a row must show no sign of life before it is marked
   `:unconfirmed`. Only the mark uses it; silence never hides a row."
  (* 30 60 1000))

(def dead-statuses
  "Registry statuses that mean no loop backs the agent."
  #{:zombie :terminated :dead :orphaned})

(defn retired?
  "True when a registry row says nothing is alive behind it."
  [row]
  (boolean (and row (or (false? (:slave/alive? row))
                        (contains? dead-statuses (:slave/status row))))))

(defrecord KnownAgents [registered heard retired rows end-fn loop-fn sign-age-fn awaiter-ids]
  ILivenessEvidence
  (evidence [_ agent-id]
    (cond
      (contains? registered agent-id) :registered
      (contains? heard agent-id)      :heard
      :else                           :none))
  IRetirementEvidence
  (retired-row [_ agent-id]
    (get retired agent-id))
  IRegistryRow
  (registry-row [_ agent-id]
    (get rows agent-id))
  IRunEndEvidence
  (run-end [_ agent-id]
    (when end-fn (rescue nil (end-fn agent-id))))
  ILastSign
  (last-sign-age [_ agent-id]
    (when sign-age-fn
      (rescue nil (sign-age-fn agent-id))))
  IAwaiterEvidence
  (awaiter-live? [_ agent-id]
    (contains? (or awaiter-ids #{}) (str agent-id)))
  ILoopEvidence
  (loop-evidence [_ agent-id]
    (if loop-fn
      (let [answer (rescue :unknown (loop-fn agent-id))]
        (if (contains? #{:held :over :none} answer) answer :unknown))
      :unknown)))

(defn ->known-agents
  "Evidence over two id sets and an optional id -> retired registry row map.
   It knows nothing more until these are set: `:rows` (id -> registry row),
   `:end-fn` (id -> {:ended-at :how}), `:sign-age-fn` (id -> ms since its last
   sign of life, nil when unknown), `:loop-fn` (id -> :held, :over, :none or
   :unknown) and `:awaiter-ids` (the ling ids with a live awaiter)."
  ([registered heard] (->known-agents registered heard {}))
  ([registered heard retired]
   (->KnownAgents (set registered) (set heard) (or retired {}) {} nil nil nil nil)))

;; =============================================================================
;; Promote (pure)
;; =============================================================================

(def ^:private synthetic-prefix "swarm-")
(def ^:private synthetic-suffix "-orphan")

(defn orphan-row?
  "True for a row elisp minted from buffer introspection."
  [row]
  (= :orphan (:slave/status row)))

(defn- strip-synthetic-id
  [id]
  (when (and (string? id)
             (str/starts-with? id synthetic-prefix)
             (str/ends-with? id synthetic-suffix))
    (subs id (count synthetic-prefix) (- (count id) (count synthetic-suffix)))))

(defn phantom-name
  "The agent id an orphan row stands for: its name, else its synthetic id
   with the `swarm-`/`-orphan` wrapping removed."
  [row]
  (or (not-empty (:slave/name row))
      (strip-synthetic-id (:slave/id row))
      (:slave/id row)))

(defn- row-evidence
  [probe row]
  (let [candidates (distinct (remove nil? [(phantom-name row) (:slave/id row)]))]
    (or (some #{:registered} (map #(evidence probe %) candidates))
        (some #{:heard} (map #(evidence probe %) candidates))
        :none)))

(def orphaned-reason
  "Why an elisp row is reported `:orphaned`."
  "restored from previous JVM, no live loop")

(defn- last-event-ms
  [row]
  (some #(when (number? %) %)
        ((juxt :slave/status-changed-at :slave/last-active-at :slave/created-at) row)))

(defn- ->iso
  [v]
  (cond
    (number? v)               (str (java.time.Instant/ofEpochMilli (long v)))
    (instance? java.util.Date v) (str (.toInstant ^java.util.Date v))
    :else                     v))

(defn- own-registry-row
  [probe id]
  (when (satisfies? IRegistryRow probe) (registry-row probe id)))

(defn- probe-retired-row
  "The retired registry row behind `row`, or nil. The registry row with the
   id of `row` decides alone; only without one may a retired row stand for it
   by name."
  [probe row]
  (when (satisfies? IRetirementEvidence probe)
    (if-let [own (own-registry-row probe (:slave/id row))]
      (when (retired? own) own)
      (some #(retired-row probe %)
            (distinct (remove nil? [(:slave/id row) (:slave/name row)]))))))

(defn orphan-ghost
  "`row`, a live-looking elisp row whose registry row `dead` is retired, as
   an `:orphaned` row carrying the reason and its last event time. The
   registry row fills in the cwd and project elisp lost."
  [row dead]
  (let [last-event (or (last-event-ms dead) (:slave/created-at dead))]
    (cond-> (assoc row
                   :slave/status :orphaned
                   :slave/orphan-reason orphaned-reason)
      (nil? (:slave/cwd row))        (assoc :slave/cwd (:slave/cwd dead))
      (nil? (:slave/project-id row)) (assoc :slave/project-id (:slave/project-id dead))
      last-event                     (assoc :slave/last-event-at (->iso last-event)))))

(defn orphaned-row?
  "True for a row reconciled to `:orphaned`."
  [row]
  (= :orphaned (:slave/status row)))

(defn reconcile-row
  "nil when the row duplicates a registered agent; otherwise the row with a
   status that reflects liveness. A non-orphan row whose registry row is
   retired becomes `:orphaned`; other non-orphan rows pass unchanged."
  [probe row]
  (if-not (orphan-row? row)
    (if-let [dead (probe-retired-row probe row)]
      (orphan-ghost row dead)
      row)
    (case (row-evidence probe row)
      :registered nil
      :heard      (assoc row :slave/status :unregistered)
      row)))

;; =============================================================================
;; The end of a run, and the unconfirmed mark
;; =============================================================================

(defn- epoch-ms
  "Epoch milliseconds of a timestamp (a number, a Date or an Instant), else nil."
  [v]
  (cond
    (number? v)                    (long v)
    (instance? java.util.Date v)   (.getTime ^java.util.Date v)
    (instance? java.time.Instant v) (.toEpochMilli ^java.time.Instant v)
    :else                          nil))

(defn- row-start-ms
  "When the row's current run started, from the spawn time a registry row
   carries; nil when unknown."
  [row]
  (some epoch-ms ((juxt :slave/spawned-at :slave/created-at) row)))

(defn- coordinator-id?
  [id]
  (and (some? id) (audience/coordinator-reader? (str id))))

(defn- run-may-go-on?
  "True for a row neither an end nor silence says anything about: a
   coordinator id, a row with a live awaiter, and a row that is parked, in
   the editor or in the registry."
  [probe row]
  (let [id (:slave/id row)]
    (or (coordinator-id? id)
        (and (satisfies? IAwaiterEvidence probe) (awaiter-live? probe id))
        (= :parked (:slave/status row))
        (= :parked (:slave/status (own-registry-row probe id))))))

(defn- may-be-headless?
  "False when the spawn mode of `row` is known and is a terminal mode or no
   registered headless backend: such a ling is not expected to be known to a
   headless backend. The mode is that of its registry row, else its own.
   :headless names no backend and counts as unknown."
  [probe row]
  (let [mode (some-> (or (:ling/spawn-mode (own-registry-row probe (:slave/id row)))
                         (:ling/spawn-mode row))
                     keyword)]
    (or (nil? mode)
        (= :headless mode)
        (and (not (contains? (terminal-registry/registered-terminals) mode))
             (contains? (headless-registry/registered-headless) mode)))))

(defn- let-go?
  "True when the backend of `row` answered that it no longer holds the ling:
   it does not know the id, or the run it knows is over. False while it holds
   the ling, also one told to stop that is still inside a tool call, and false
   when nobody can answer: a throw, a timeout, no backend registered, or a
   spawn mode that names no registered headless backend."
  [probe row]
  (and (satisfies? ILoopEvidence probe)
       (may-be-headless? probe row)
       (contains? #{:none :over} (loop-evidence probe (:slave/id row)))))

(defn ended-row?
  "THE rule by which `agent cleanup` removes a row and `agent status` hides
   one: the END of its run is recorded AND its backend answers that it no
   longer holds the ling (`let-go?`).

   An end alone is only what somebody announced: a killed ling is announced
   ended while it is still inside a tool call, and a refused second dispatch
   is announced as an :error that names no run while the first run goes on. So
   no recorded end, with or without a run id, ends a ling its backend holds or
   cannot answer for.

   The end is a terminal exit (`heard/ending-events`) recorded after the run
   started. The start is the row's own or that of its registry row; with
   neither known the time is not compared, because the ledger drops an end as
   soon as the id is heard again. Never true for a coordinator id, a row with
   a live awaiter, or a parked ling. Whatever is unknown is false. The backend
   is asked last, so only about a row that meets every other condition."
  [probe row]
  (let [id (:slave/id row)]
    (boolean
     (when (and id
                (not (orphan-row? row))
                (not (orphaned-row? row))
                (satisfies? IRunEndEvidence probe)
                (not (run-may-go-on? probe row)))
       (when-let [e (run-end probe id)]
         (let [ended-at (epoch-ms (:ended-at e))
               start    (or (row-start-ms row)
                            (row-start-ms (own-registry-row probe id)))]
           (and (contains? heard/ending-events (:how e))
                (some? ended-at)
                (or (nil? start) (< start ended-at))
                (let-go? probe row))))))))

(defn- continued-under-later-name?
  "True when ID was continued under a later generation of its lineage: an id
   of the same root at a higher generation (-wgN or the older wake suffix) is
   among IDS. A row from a previous JVM whose run was continued this way
   counts as ended; one that can still be resumed stays."
  [ids id]
  (when-let [{:keys [root generation]} (lineage/parse id)]
    (boolean
     (some (fn [other]
             (when-not (= (str other) (str id))
               (when-let [p (lineage/parse other)]
                 (and (= root (:root p)) (> (:generation p) generation)))))
           ids))))

(defn- last-sign-age-of
  [probe id]
  (when (satisfies? ILastSign probe)
    (let [age (last-sign-age probe id)]
      (when (number? age) age))))

(defn- unconfirmed-age
  "Milliseconds since the last sign of life of `row` when it must carry the
   mark `:unconfirmed`, else nil: it has been silent for over
   `silence-bound-ms`, its run is not known to go on (`run-may-go-on?`), it
   `may-be-headless?`, and every headless backend answered that it does not
   know the id. The backends are asked last, so only about a row that meets
   every other condition."
  [probe row]
  (when (and (:slave/id row)
             (not (orphan-row? row))
             (not (orphaned-row? row))
             (satisfies? ILoopEvidence probe)
             (not (run-may-go-on? probe row))
             (may-be-headless? probe row))
    (when-let [age (last-sign-age-of probe (:slave/id row))]
      (when (and (> age silence-bound-ms)
                 (= :none (loop-evidence probe (:slave/id row))))
        age))))

(defn mark-unconfirmed
  "ROWS with the mark: a silent row no headless backend knows
   (`unconfirmed-age`) gets `:slave/unconfirmed? true` and
   `:slave/silence-age-ms`, the ms since its last sign of life. The marked
   rows sort AFTER the others, in their order. Reads `probe` and the headless
   and terminal registries."
  [probe rows]
  (->> rows
       (mapv (fn [row]
               (if-let [age (unconfirmed-age probe row)]
                 (assoc row :slave/unconfirmed? true :slave/silence-age-ms age)
                 row)))
       (sort-by (comp boolean :slave/unconfirmed?))
       vec))

(defn reconcile-split
  "Reconciled elisp rows as {:kept [...] :hidden [...]}. A row is hidden
   when it is a dead orphan, when its run ended (`ended-row?`: a recorded
   end and a backend that let the ling go), or when it is an `:orphaned` row
   from a previous JVM whose run was continued under a later generation name;
   with `:include-stale?` none is hidden. The kept rows carry the mark of
   `mark-unconfirmed`; `:orphaned` rows are otherwise kept, so
   status names them as dead."
  [probe rows {:keys [include-stale?]}]
  (let [reconciled (vec (keep #(reconcile-row probe %) rows))
        ids (into (set (map (comp str :slave/id) reconciled))
                  (when (instance? KnownAgents probe)
                    (map str (:registered probe))))
        hide? (fn [row]
                (and (not include-stale?)
                     (or (orphan-row? row)
                         (ended-row? probe row)
                         (and (orphaned-row? row)
                              (continued-under-later-name? ids (:slave/id row))))))
        by    (group-by (comp boolean hide?) reconciled)]
    {:kept (mark-unconfirmed probe (get by false []))
     :hidden (get by true [])}))

(defn reconcile
  "The elisp rows `reconcile-split` keeps."
  [probe rows opts]
  (:kept (reconcile-split probe rows opts)))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- registry-rows
  "Every registry row, stale ones included, or nil when it cannot be read."
  []
  (rescue nil (vec (queries/get-all-slaves :include-stale? true))))

(defn- by-id-and-name
  "`rows` keyed by id and by name. An id always wins over a name, and the
   name of a live row over that of a retired one."
  [rows]
  (let [by-id (into {} (keep (fn [r] (when-let [id (:slave/id r)] [id r]))) rows)]
    (reduce (fn [m r]
              (let [nm (:slave/name r)]
                (if (or (nil? nm) (contains? m nm)) m (assoc m nm r))))
            by-id
            (sort-by retired? rows))))

(defn- heard-ids
  []
  (rescue #{}
          (when-let [reg (hm-state/current-agent-registry)]
            (set (keys @(:atom reg))))))

(defn- ring-last-seen
  "The newest timestamp the hivemind agent ring holds for `id`, or nil."
  [id]
  (rescue nil
          (when-let [reg (hm-state/current-agent-registry)]
            (when-let [entry (get @(:atom reg) id)]
              (let [msgs (get-in entry [:data :messages])
                    ts   (concat (keep :timestamp msgs)
                                 (keep #(get % "timestamp") msgs)
                                 [(get-in entry [:data :last-seen])
                                  (:last-accessed entry)])]
                (some->> (filter number? ts) seq (apply max)))))))

(defn- live-awaiter-ids
  "The ling ids that own a LIVE awaiter (:pending, :armed or :waking) in the
   process await registry."
  []
  (rescue #{}
          (when-let [reg (await-registry/current-registry)]
            (into #{}
                  (comp (filter await-domain/live?)
                        (keep #(get-in % [:owner :ling-id]))
                        (map str))
                  (await-registry/awaiters reg)))))

(def ^:private backends-bound-ms
  "How long one status call waits for the headless backends: one bound for all
   its rows, not one per row."
  1000)

(def ^:private over-statuses
  "The statuses a headless backend answers for a run that is over. Every other
   one (:running, :idle, :aborting, one a backend adds later) means that
   something still holds the ling."
  (into dead-statuses #{:done :completed :error :killed :exited}))

(defn- session-evidence
  "What one `backend` says of `id`, as `loop-evidence` words it. nil is its
   \"I do not know this id\"; a throw, or an answer without a status, is
   :unknown."
  [backend id]
  (rescue :unknown
          (let [answer (headless/headless-status backend {:id id} nil)
                status (some-> (:slave/status answer) keyword)]
            (cond
              (nil? answer)                     :none
              (nil? status)                     :unknown
              (contains? over-statuses status)  :over
              :else                             :held))))

(defn- held-by-backend-fn
  "id -> what `loop-evidence` answers, over the registered headless backends:
   the one its registry row in `rows` (id -> row) names, every registered one
   otherwise. Of several answers the one that keeps a row wins: :held, then
   :unknown, then :over, then :none. All questions share `backends-bound-ms`,
   counted from the first; a throw, a timeout and a question after the bound
   are :unknown, never :none. nil when no headless backend is registered."
  [rows]
  (when-let [registered (seq (headless-registry/registered-headless))]
    (let [deadline (delay (+ (System/currentTimeMillis) backends-bound-ms))]
      (fn [id]
        (let [own      (some-> (get-in rows [id :ling/spawn-mode]) keyword
                               headless-registry/get-headless-backend)
              backends (if own
                         [own]
                         (keep headless-registry/get-headless-backend registered))
              left     (- @deadline (System/currentTimeMillis))]
          (if (or (empty? backends) (not (pos? left)))
            :unknown
            (let [answer (weave/safe-future-call
                          {:timeout-ms left :name "agent-status/backends"}
                          #(some (set (map (fn [b] (session-evidence b id)) backends))
                                 [:held :unknown :over :none]))]
              (or (:ok answer) :unknown))))))))

(defn- sign-age-fn
  "id -> ms since its last sign of life: the latest of the heard ledger's
   last-heard time, the hivemind ring's last message for it and the last
   activity of its registry row in `rows` (id -> row). An id the ledger never
   heard counts as silent since the ledger began."
  [rows]
  (let [now (System/currentTimeMillis)]
    (fn [id]
      (let [row (get rows id)]
        (- now (apply max (filter number?
                                  [(or (:at (heard/last-heard id)) heard/listening-since)
                                   (ring-last-seen id)
                                   (epoch-ms (:slave/last-active-at row))
                                   (epoch-ms (:slave/status-changed-at row))])))))))

(defn live-evidence
  "Evidence read from the swarm registry (every row, stale included), its
   retired rows, the heard ledger (recorded run ends and last-heard times),
   the hivemind agent registry ring, the live awaiters and the registered
   headless backends. With an unreadable registry nothing is known of
   silence, so no row is marked."
  []
  (let [rows     (registry-rows)
        by-id    (into {} (keep (fn [r] (when-let [id (:slave/id r)] [id r]))) rows)
        by-both  (by-id-and-name rows)]
    (assoc (->known-agents (keys by-both) (heard-ids)
                           (into {} (filter (comp retired? val)) by-both))
           :rows by-id
           :end-fn heard/end-of
           :loop-fn (held-by-backend-fn by-id)
           :sign-age-fn (when rows (sign-age-fn by-id))
           :awaiter-ids (live-awaiter-ids))))

;; =============================================================================
;; Contracts (kept in this namespace: tools.agent is a frozen extraction prefix)
;; =============================================================================

(def AgentRow
  "A swarm row as elisp or the registry reports it. Open: rows carry more."
  [:map
   [:slave/id {:optional true} [:maybe :string]]
   [:slave/name {:optional true} [:maybe :string]]
   [:slave/status {:optional true} [:maybe :keyword]]
   [:slave/cwd {:optional true} [:maybe :string]]
   [:slave/project-id {:optional true} [:maybe :string]]
   [:ling/spawn-mode {:optional true} [:maybe [:or :keyword :string]]]
   [:slave/unconfirmed? {:optional true} [:maybe :boolean]]
   [:slave/silence-age-ms {:optional true} [:maybe :int]]])

(def AgentIds
  "Agent ids as a caller hands them: any collection, nil for none."
  [:maybe [:or [:set :string] [:sequential :string]]])

(def KnownAgentsValue
  "A KnownAgents record (every evidence protocol)."
  [:fn {:gen/schema [:tuple [:set :string] [:set :string] [:map-of :string AgentRow]]
        :gen/fmap (fn [[r h d]] (->KnownAgents r h d {} nil nil nil nil))}
   #(instance? KnownAgents %)])

(def LivenessProbe
  "Anything that answers ILivenessEvidence (the other evidence protocols are
   optional)."
  [:fn {:gen/schema [:tuple [:set :string] [:set :string]]
        :gen/fmap (fn [[r h]] (->KnownAgents r h {} {} nil nil nil nil))}
   #(satisfies? ILivenessEvidence %)])

(def OrphanedRow
  "A row reconciled to `:orphaned`."
  [:map
   [:slave/status [:= :orphaned]]
   [:slave/orphan-reason :string]])

(def SplitRows
  "What `reconcile-split` answers."
  [:map [:kept [:vector AgentRow]] [:hidden [:vector AgentRow]]])

(m/=> reconcile-split
      [:=> [:cat LivenessProbe [:maybe [:sequential AgentRow]]
            [:maybe [:map [:include-stale? {:optional true} :any]]]]
       SplitRows])

(m/=> retired? [:=> [:cat [:maybe :map]] :boolean])

(m/=> ->known-agents
      [:function
       [:=> [:cat AgentIds AgentIds] KnownAgentsValue]
       [:=> [:cat AgentIds AgentIds [:maybe [:map-of :string :map]]] KnownAgentsValue]])

(m/=> orphan-row? [:=> [:cat [:maybe :map]] :boolean])

(m/=> phantom-name [:=> [:cat AgentRow] [:maybe :string]])

(m/=> orphan-ghost [:=> [:cat AgentRow [:maybe :map]] OrphanedRow])

(m/=> orphaned-row? [:=> [:cat [:maybe :map]] :boolean])

(m/=> reconcile-row [:=> [:cat LivenessProbe AgentRow] [:maybe AgentRow]])

(m/=> ended-row? [:=> [:cat LivenessProbe [:maybe AgentRow]] :boolean])

(m/=> mark-unconfirmed
      [:=> [:cat LivenessProbe [:maybe [:sequential AgentRow]]] [:vector AgentRow]])

(m/=> reconcile
      [:=> [:cat LivenessProbe [:maybe [:sequential AgentRow]]
            [:maybe [:map [:include-stale? {:optional true} :any]]]]
       [:vector AgentRow]])

(m/=> live-evidence [:=> [:cat] KnownAgentsValue])
