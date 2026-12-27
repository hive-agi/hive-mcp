(ns hive-mcp.tools.agent.reconcile
  "Reconciles elisp buffer-introspection rows against agent liveness evidence.

   Elisp reports every unregistered `*swarm-<name>*` buffer as a synthetic
   `swarm-<name>-orphan` row. A row survives here only when no evidence says
   the agent is alive: a phantom of a registered agent is dropped, one the
   hivemind has heard from is relabelled `:unregistered`, and the rest keep
   `:orphan` and are hidden unless stale rows are requested.

   Elisp also keeps its own slave hash, which survives a hive JVM restart.
   A row from it whose registry row was retired (boot reconciliation marks
   every rehydrated in-JVM ling `:zombie`) has no live loop in this JVM: it
   becomes `:orphaned` with a reason and the time of its last event, so it
   can never pass for a `:working` ling.

   A row is HIDDEN only when the END of its run is recorded: a terminal exit
   shout (:completed :truncated :error :context-death :aborted, never
   :parked) newer than its last start (hive-mcp.channel.heard-ledger). No
   inference from silence, from an idle row or from the backends hides a
   row. Every other row stays listed; one that has shown no sign of life for
   over 30 minutes, that no registered headless backend knows, and that is
   no coordinator, no row with a live awaiter and no terminal or unknown
   spawn mode, carries the mark `:unconfirmed` and its age, and sorts after
   the others. Whatever is unknown keeps the row: one ghost too many beats
   one hidden ling."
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
    "Whether a registered headless backend holds a session of `agent-id`:
     :held, :none (every backend answered that it does not know the id), or
     :unknown when one could not answer or none is registered. Only :none
     lets a silent row carry the `:unconfirmed` mark."))

(def silence-bound-ms
  "How long a row must show no sign of life before it is marked
   `:unconfirmed`. Only the mark uses it; silence never hides a row."
  (* 30 60 1000))

(def ending-hows
  "The terminal exits that END a run for hiding; a parked run is not ended."
  #{:completed :truncated :error :context-death :aborted})

(def dead-statuses
  "Registry statuses that mean no loop backs the agent."
  #{:zombie :terminated :dead :orphaned})

(defn retired?
  "True when a registry row says nothing is alive behind it."
  [row]
  (boolean (and row (or (false? (:slave/alive? row))
                        (contains? dead-statuses (:slave/status row))))))

(defrecord KnownAgents [registered heard retired ends end-fn loop-fn sign-age-fn awaiter-ids]
  ILivenessEvidence
  (evidence [_ agent-id]
    (cond
      (contains? registered agent-id) :registered
      (contains? heard agent-id)      :heard
      :else                           :none))
  IRetirementEvidence
  (retired-row [_ agent-id]
    (get retired agent-id))
  IRunEndEvidence
  (run-end [_ agent-id]
    (or (when end-fn (rescue nil (end-fn agent-id)))
        (get ends agent-id)))
  ILastSign
  (last-sign-age [_ agent-id]
    (when sign-age-fn
      (rescue nil (sign-age-fn agent-id))))
  IAwaiterEvidence
  (awaiter-live? [_ agent-id]
    (boolean (contains? (or awaiter-ids #{}) (str agent-id))))
  ILoopEvidence
  (loop-evidence [_ agent-id]
    (if loop-fn
      (let [answer (rescue :unknown (loop-fn agent-id))]
        (if (contains? #{:held :none} answer) answer :unknown))
      :unknown)))

(defn ->known-agents
  "Evidence over two id sets and an optional id -> retired registry row map.
   It knows nothing of run ends until `:end-fn` (id -> {:ended-at :how}) is
   set, nor of silence until `:sign-age-fn` (id -> ms since its last sign of
   life, nil when unknown), nor of backends until `:loop-fn` (id -> :held,
   :none or :unknown) is, nor of awaiters until `:awaiter-ids` (a set of
   ling ids with a live awaiter)."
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

(defn- probe-retired-row
  [probe row]
  (when (satisfies? IRetirementEvidence probe)
    (some #(retired-row probe %)
          (distinct (remove nil? [(:slave/id row) (:slave/name row)])))))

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

(defn- probe-awaiter-live?
  [probe id]
  (and (satisfies? IAwaiterEvidence probe) (awaiter-live? probe id)))

(defn- row-headless-mode?
  "True when the row's spawn mode is a registered headless backend and not a
   registered terminal mode. A row whose spawn mode is not a registered
   headless backend never gets the `:unconfirmed` mark (G3)."
  [row]
  (let [mode (some-> (:ling/spawn-mode row) keyword)]
    (boolean
     (and mode
          (not (contains? (terminal-registry/registered-terminals) mode))
          (contains? (headless-registry/registered-headless) mode)))))

(defn ended-row?
  "True when `probe` records the END of `row`'s run: a terminal exit
   (`ending-hows`: completed, truncated, error, context-death, aborted; a
   parked run is not ended) recorded newer than the row's last start. Never
   true for a coordinator id, a row with a live awaiter, or a parked ling.
   Whatever is unknown (no end recorded, no probe for ends, no readable
   end time) is false: only positive evidence hides or removes a row."
  [probe row]
  (let [id (:slave/id row)]
    (boolean
     (when (and id
                (not (orphan-row? row))
                (not (orphaned-row? row))
                (satisfies? IRunEndEvidence probe)
                (not (coordinator-id? id))
                (not (probe-awaiter-live? probe id))
                (not (contains? #{:parked} (:slave/status row))))
       (when-let [e (run-end probe id)]
         (let [ended-at (epoch-ms (:ended-at e))
               start    (row-start-ms row)]
           (and (contains? ending-hows (:how e))
                (some? ended-at)
                (or (nil? start) (< start ended-at)))))))))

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

(defn- unconfirmed?
  "True when `row` stays listed and must carry the mark `:unconfirmed`: it
   has shown no sign of life for over `silence-bound-ms`, no registered
   headless backend knows it, and it is none of: a coordinator id, a row
   with a live awaiter, a row whose spawn mode is not a registered headless
   backend (a terminal mode or an unknown one). A row whose last sign of life
   is unknown is not marked."
  [probe row]
  (let [id (:slave/id row)]
    (boolean
     (when (and id
                (not (orphan-row? row))
                (not (orphaned-row? row))
                (row-headless-mode? row)
                (not (coordinator-id? id))
                (not (probe-awaiter-live? probe id))
                (satisfies? ILoopEvidence probe))
       (let [age (last-sign-age-of probe id)]
         (and (some? age)
              (> age silence-bound-ms)
              (= :none (loop-evidence probe id))))))))

(defn mark-unconfirmed
  "ROWS with the mark: a row `unconfirmed?` gets `:slave/unconfirmed? true`
   and, when its age is known, `:slave/silence-age-ms` (ms since its last
   sign of life); the marked rows sort AFTER the others, in their order.
   Pure given `probe`."
  [probe rows]
  (let [rows (mapv (fn [row]
                     (if (unconfirmed? probe row)
                       (cond-> (assoc row :slave/unconfirmed? true)
                         (last-sign-age-of probe (:slave/id row))
                         (assoc :slave/silence-age-ms (last-sign-age-of probe (:slave/id row))))
                       row))
                   rows)]
    (vec (sort-by #(if (:slave/unconfirmed? %) 1 0) rows))))

(defn reconcile-split
  "Reconciled elisp rows as {:kept [...] :hidden [...]}. A row is hidden
   when it is a dead orphan, when the END of its run is recorded
   (`ended-row?`), or when it is an `:orphaned` row from a previous JVM
   whose run was continued under a later generation name; dead orphans and
   ended rows are listed again with `:include-stale?`. The kept rows carry
   the mark of `mark-unconfirmed`; `:orphaned` rows are otherwise kept, so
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
  "`rows` keyed by id and by name, looking up by ID FIRST (N1): an id entry
   is never replaced by another row's name, and a name already an id of some
   row is never replaced by a row that merely carries it as a name."
  [rows]
  (let [by-id (into {} (keep (fn [r] (when-let [id (:slave/id r)] [id r])) rows))]
    (reduce (fn [m r]
              (if-let [nm (:slave/name r)]
                (if (contains? m nm) m (assoc m nm r))
                m))
            by-id
            rows)))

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

(def ^:private backend-probe-ms
  "How long ONE headless backend is given to answer whether it knows an id,
   when a silent row is considered for the `:unconfirmed` mark."
  500)

(defn- held-by-backend-fn
  "id -> :held / :none / :unknown over the registered headless backends: the
   row's own backend when its spawn mode names one, every registered backend
   otherwise. One bounded call per question; a throw or a timeout is :unknown,
   never :none. nil when no headless backend is registered: nothing can say
   it knows the id, so no row is marked on its silence."
  [rows]
  (let [row-of (by-id-and-name rows)]
    (when-let [registered (seq (headless-registry/registered-headless))]
      (fn [id]
        (let [mode     (:ling/spawn-mode (row-of id))
              backends (or (some->> mode headless-registry/get-headless-backend vector)
                           (keep headless-registry/get-headless-backend registered))]
          (if (empty? backends)
            :unknown
            (let [answers (mapv (fn [b]
                                  (weave/safe-future-call
                                   {:timeout-ms backend-probe-ms :name "agent-status/backend"}
                                   #(headless/headless-status b {:id id} nil)))
                                backends)]
              (cond
                (some #(and (contains? % :ok) (some? (:ok %))) answers) :held
                (every? #(contains? % :ok) answers)                    :none
                :else                                                  :unknown))))))))

(defn- sign-age-fn
  "id -> ms since its last sign of life: the latest of the heard ledger's
   last-heard time, the hivemind ring's last message for it and the row's
   last activity. nil, unknown, for an id none of them holds."
  [rows]
  (let [now (System/currentTimeMillis)
        row-of (by-id-and-name rows)]
    (fn [id]
      (let [row   (row-of id)
            signs (filter number?
                          [(some-> (heard/last-heard id) :at)
                           (ring-last-seen id)
                           (epoch-ms (:slave/last-active-at row))
                           (epoch-ms (:slave/status-changed-at row))])]
        (when (seq signs) (- now (apply max signs)))))))

(defn live-evidence
  "Evidence read from the swarm registry (every row, stale included), its
   retired rows, the heard ledger (recorded run ends and last-heard times),
   the hivemind agent registry ring, the live awaiters and the registered
   headless backends. With an unreadable registry nothing is known of
   silence, so no row is marked."
  []
  (let [rows (registry-rows)]
    (assoc (->known-agents (keys (by-id-and-name rows)) (heard-ids)
                           (by-id-and-name (filter retired? rows)))
           :end-fn heard/end-of
           :loop-fn (held-by-backend-fn rows)
           :sign-age-fn (when rows (sign-age-fn rows))
           :awaiter-ids (live-awaiter-ids))))

;; =============================================================================
;; Contracts (kept in this namespace: tools.agent is a frozen extraction prefix)
;; =============================================================================

(def AgentRow
  "A swarm row as elisp or the registry reports it. Open: rows carry more.
   `:slave/buffer` is there only when the editor sent the field: nil then says
   the ling has no buffer, while a missing key says nothing."
  [:map
   [:slave/id {:optional true} [:maybe :string]]
   [:slave/name {:optional true} [:maybe :string]]
   [:slave/status {:optional true} [:maybe :keyword]]
   [:slave/cwd {:optional true} [:maybe :string]]
   [:slave/project-id {:optional true} [:maybe :string]]
   [:slave/buffer {:optional true} :any]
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
