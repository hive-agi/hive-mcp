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

   That hash also gains a row for any id Emacs hears shout. Such a row, with
   no buffer, no cwd, no registry row, no session in any headless backend and
   no shout in the last 30 minutes, is a ghost and is hidden unless stale rows
   are requested. Whatever cannot be read keeps the row: one ghost too many
   beats one hidden ling."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-mcp.hivemind.state :as hm-state]
            [hive-mcp.swarm.datascript.queries :as queries]
            [malli.core :as m]
            [hive-mcp.agent.ling.headless-registry :as headless-registry]
            [hive-spi.addon.headless :as headless]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(defprotocol ILoopEvidence
  (loop-evidence [this agent-id]
    "Whether a headless backend holds a session of `agent-id`: :held, :none
     (every backend answered that it does not know the id), or :unknown when
     one could not answer or none is registered. Only :none is evidence."))

(defprotocol ISilenceEvidence
  (silent? [this agent-id]
    "True only when the shout ring could be read and holds no shout of
     `agent-id` younger than `silence-bound-ms`."))

(def silence-bound-ms
  "How long an id must not have been heard before it may be judged a ghost. A
   live loop shouts on every turn; the bound leaves room for one long call."
  (* 30 60 1000))

(def dead-statuses
  "Registry statuses that mean no loop backs the agent."
  #{:zombie :terminated :dead :orphaned})

(defn retired?
  "True when a registry row says nothing is alive behind it."
  [row]
  (boolean (and row (or (false? (:slave/alive? row))
                        (contains? dead-statuses (:slave/status row))))))

(defrecord KnownAgents [registered heard retired loop-fn shout-age-fn]
  ILivenessEvidence
  (evidence [_ agent-id]
    (cond
      (contains? registered agent-id) :registered
      (contains? heard agent-id)      :heard
      :else                           :none))
  IRetirementEvidence
  (retired-row [_ agent-id]
    (get retired agent-id))
  ILoopEvidence
  (loop-evidence [_ agent-id]
    (if loop-fn
      (rescue :unknown (if (some? (loop-fn agent-id)) :held :none))
      :unknown))
  ISilenceEvidence
  (silent? [_ agent-id]
    (boolean (when shout-age-fn
               (rescue false
                       (let [age (shout-age-fn agent-id)]
                         (or (nil? age) (> age silence-bound-ms))))))))

(defn ->known-agents
  "Evidence over two id sets and an optional id -> retired registry row map.
   It knows nothing of loops until `:loop-fn` (id -> session status, nil for an
   unknown id) is set, nor of silence until `:shout-age-fn` (id -> ms since its
   last shout, nil for an id the ring does not hold) is."
  ([registered heard] (->known-agents registered heard {}))
  ([registered heard retired]
   (->KnownAgents (set registered) (set heard) (or retired {}) nil nil)))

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

(defn- editor-ghost?
  "True for a row only the editor remembers. Emacs adds a row for any id it
   hears shout and never drops it, so having been heard once proves nothing,
   but having been heard lately does. Each condition must be known: an absent
   `:slave/buffer` (an editor that does not send it), a shout ring that cannot
   be read or a backend that cannot answer keeps the row. The backends are
   asked last, so only about a row that meets every other condition."
  [probe row]
  (and (not (orphan-row? row))
       (not (orphaned-row? row))
       (contains? row :slave/buffer)
       (nil? (:slave/buffer row))
       (nil? (:slave/cwd row))
       (not= :registered (row-evidence probe row))
       (satisfies? ISilenceEvidence probe)
       (silent? probe (:slave/id row))
       (satisfies? ILoopEvidence probe)
       (= :none (loop-evidence probe (:slave/id row)))))

(defn reconcile
  "Reconciled elisp rows. Dead orphans and ghosts only the editor remembers
   are kept only when `include-stale?`; `:orphaned` ghosts are always kept, so
   status names them as dead."
  [probe rows {:keys [include-stale?]}]
  (->> rows
       (keep #(reconcile-row probe %))
       (filter #(or include-stale?
                    (not (or (orphan-row? %) (editor-ghost? probe %)))))
       vec))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- registered-ids
  "Every id and name the registry holds, or nil when it cannot be read."
  []
  (rescue nil
          (into #{} (mapcat (juxt :slave/id :slave/name))
                (queries/get-all-slaves :include-stale? true))))

(defn- retired-rows
  []
  (rescue {}
          (into {}
                (comp (filter retired?)
                      (mapcat (fn [r] (for [k (distinct (remove nil? [(:slave/id r) (:slave/name r)]))]
                                        [k r]))))
                (queries/get-all-slaves :include-stale? true))))

(defn- heard-ids
  []
  (rescue #{} (set (keys @(:atom hm-state/agent-registry)))))

(defn- session-status-fn
  "id -> the status a registered headless backend answers for it, nil when
   every one answers that it does not know the id. nil instead of a function
   when no backend is registered: nothing can answer then."
  []
  (when-let [backends (seq (keep headless-registry/get-headless-backend
                                 (headless-registry/registered-headless)))]
    (fn [id]
      (some #(headless/headless-status % {:id id} nil) backends))))

(defn- ring-age-fn
  "id -> ms since its last shout in the hivemind shout ring, nil when the ring
   does not hold the id. An entry whose last message has no time throws: its
   age is unknown, not old. nil instead of a function when there is no ring."
  []
  (rescue nil
          (when-let [ring (some-> (hm-state/current-agent-registry) :atom deref)]
            (let [now (System/currentTimeMillis)]
              (fn [id]
                (when-let [entry (get ring id)]
                  (- now (:timestamp (last (get-in entry [:data :messages]))))))))))

(defn live-evidence
  "Evidence read from the swarm registry (every row, stale included), its
   retired rows, the hivemind agent registry sixth-sense listens to, the shout
   ring in it, and the sessions the headless backends hold. With an unreadable
   registry the backends are left out: \"no registry row\" is then unknown, and
   no row may be judged a ghost."
  []
  (let [registered (registered-ids)]
    (assoc (->known-agents (disj (or registered #{}) nil) (heard-ids) (retired-rows))
           :loop-fn (when registered (session-status-fn))
           :shout-age-fn (ring-age-fn))))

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
   [:slave/buffer {:optional true} :any]])

(def AgentIds
  "Agent ids as a caller hands them: any collection, nil for none."
  [:maybe [:or [:set :string] [:sequential :string]]])

(def KnownAgentsValue
  "A KnownAgents record (every evidence protocol)."
  [:fn {:gen/schema [:tuple [:set :string] [:set :string] [:map-of :string AgentRow]]
        :gen/fmap (fn [[r h d]] (->KnownAgents r h d nil nil))}
   #(instance? KnownAgents %)])

(def LivenessProbe
  "Anything that answers ILivenessEvidence (the other evidence protocols are
   optional)."
  [:fn {:gen/schema [:tuple [:set :string] [:set :string]]
        :gen/fmap (fn [[r h]] (->KnownAgents r h {} nil nil))}
   #(satisfies? ILivenessEvidence %)])

(def OrphanedRow
  "A row reconciled to `:orphaned`."
  [:map
   [:slave/status [:= :orphaned]]
   [:slave/orphan-reason :string]])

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

(m/=> reconcile
      [:=> [:cat LivenessProbe [:maybe [:sequential AgentRow]]
            [:maybe [:map [:include-stale? {:optional true} :any]]]]
       [:vector AgentRow]])

(m/=> live-evidence [:=> [:cat] KnownAgentsValue])
