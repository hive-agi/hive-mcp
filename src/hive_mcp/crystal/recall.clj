(ns hive-mcp.crystal.recall
  "Recall tracking with context-aware weighting.
   Extension points resolved via extensions registry."
  (:require [clojure.string :as str]
            [hive-dsl.adt :refer [defadt adt-case]]
            [hive-mcp.crystal.core :as crystal]
            [hive-mcp.engine.bounded.lru :as lru]
            [hive-mcp.engine.bounded.protocol :as bp]
            [hive-mcp.extensions.delegate :refer [delegate-or-noop]]
            [hive-mcp.context.request :as ctx]
            [malli.core :as m]
            [hive-mcp.crystal.ownership :as ownership]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Contract schemas
;; =============================================================================

(def RecallEvent
  "One recall event as built by `create-recall-event`."
  [:map [:context :keyword] [:timestamp :string] [:source :any]
   [:session [:maybe :string]] [:agent-id [:maybe :string]]
   [:project {:optional true} :string]])

(def CreatedEntryS
  "A CreatedEntry ADT value, one arm per variant."
  [:multi {:dispatch :adt/variant}
   [:entry/scoped [:map [:adt/variant [:= :entry/scoped]] [:id :string] [:timestamp :string]
                   [:project-id :string] [:type {:optional true} :string]
                   [:agent-id {:optional true} :string]]]
   [:entry/unscoped [:map [:adt/variant [:= :entry/unscoped]] [:id :string] [:timestamp :string]
                     [:type {:optional true} :string]
                     [:agent-id {:optional true} :string]]]])

;; =============================================================================
;; Extension Delegation Helpers
;; =============================================================================

;; =============================================================================
;; Recall Context Detection — delegates to extension
;; =============================================================================

(defn detect-recall-context
  "Delegates to extension if available."
  [context-params]
  (delegate-or-noop :cl/a :explicit-reference [context-params]))

(m/=> detect-recall-context [:=> [:cat [:maybe :map]] :keyword])

;; =============================================================================
;; Recall Event Creation
;; =============================================================================

(defn create-recall-event
  "Create a recall event record. It names its reader (:agent-id, resolved the
   way whoami resolves it) and the reader's :project, so a wrap can keep only
   the reads its own session made. Kanban 20261002152638-34671747."
  [context-params]
  (let [context (detect-recall-context context-params)
        project (or (:project context-params) (ctx/current-project-id))]
    (cond-> {:context context
             :timestamp (.toString (java.time.Instant/now))
             :source (:source context-params)
             :session (or (:session context-params) (crystal/session-id))
             :agent-id (or (:agent-id context-params) (ctx/current-session-agent-id))}
      project (assoc :project project))))

(m/=> create-recall-event [:=> [:cat [:maybe [:map [:source {:optional true} :any] [:session {:optional true} [:maybe :string]] [:project {:optional true} [:maybe :string]] [:agent-id {:optional true} [:maybe :string]]]]] RecallEvent])

(defn batch-recall-events
  "Create recall events for multiple entries queried together."
  [entry-ids context-params]
  (let [event (create-recall-event context-params)]
    (into {} (map (fn [id] [id [event]]) entry-ids))))

(m/=> batch-recall-events [:=> [:cat [:maybe [:sequential :any]] [:maybe :map]] [:map-of :any [:tuple RecallEvent]]])

;; =============================================================================
;; Recall Aggregation — delegates to extension
;; =============================================================================

(defn aggregate-recalls
  "Delegates to extension if available."
  [recalls]
  (delegate-or-noop :cl/c [] [recalls]))

(m/=> aggregate-recalls [:=> [:cat [:maybe [:sequential [:maybe :map]]]] [:sequential :map]])

(defn merge-recall-histories
  "Delegates to extension if available."
  [existing new-recalls]
  (delegate-or-noop :cl/d (vec existing) [existing new-recalls]))

(m/=> merge-recall-histories [:=> [:cat [:maybe [:sequential :any]] [:maybe [:sequential :any]]] [:sequential :any]])

;; =============================================================================
;; Recall Classification — delegates to extension
;; =============================================================================

(defn classify-query-intent
  "Delegates to extension if available."
  [query-type tags caller]
  (delegate-or-noop :cl/b :explicit-reference [query-type tags caller]))

(m/=> classify-query-intent [:=> [:cat :any :any :any] :keyword])

;; =============================================================================
;; Session Boundary Detection
;; =============================================================================

(defn crosses-session-boundary?
  "Check if accessing entry crosses session boundary."
  [current-session entry-tags]
  (when-let [entry-session (crystal/extract-session-from-tags entry-tags)]
    (not= current-session entry-session)))

(m/=> crosses-session-boundary? [:=> [:cat [:maybe :string] [:maybe [:sequential :string]]] [:maybe :boolean]])

(defn crosses-project-boundary?
  "Check if accessing entry crosses project boundary."
  [current-project entry-tags]
  (when-let [entry-project (some #(when (str/starts-with? % "scope:project:")
                                    (subs % 14))
                                 entry-tags)]
    (not= current-project entry-project)))

(m/=> crosses-project-boundary? [:=> [:cat [:maybe :string] [:maybe [:sequential :string]]] [:maybe :boolean]])

;; =============================================================================
;; Recall Tracking State (Optional - for hot-path optimization)
;; =============================================================================

(defonce ^{:private true
           :doc "Bounded per-entry-id buffer for recall events.

   ENGINE-L1.3 — implemented via IBoundedQueue/LruByKey so an unflushed
   buffer cannot grow without bound. Cap defaults:
     :capacity     1000 distinct entry-ids (LRU eviction)
     :per-key-cap    20 events per entry-id (drop-oldest within key)
   Override via system properties (hive.recall-buffer.capacity,
   hive.recall-buffer.per-key-cap) for ops tuning."}
  recall-buffer
  (lru/make-by-key
   {:capacity    (Long/parseLong
                  (or (System/getProperty "hive.recall-buffer.capacity") "1000"))
    :per-key-cap (Long/parseLong
                  (or (System/getProperty "hive.recall-buffer.per-key-cap") "20"))}))

(defn buffer-recall!
  "Buffer a recall event for later persistence. Bounded — both the
   number of entry-ids and the number of events per entry-id are
   capped (see `recall-buffer`)."
  [entry-id event]
  (bp/q-offer-key! recall-buffer entry-id event))

(m/=> buffer-recall! [:=> [:cat :any :any] [:map [:outcome :keyword]]])

(defn flush-recall-buffer!
  "Get and clear buffered recalls. Atomic.
   Returns: map of {entry-id [events]}"
  []
  (bp/q-drain! recall-buffer))

(m/=> flush-recall-buffer! [:=> [:cat] [:map-of :any [:sequential :any]]])

(defn get-buffered-recalls
  "Get buffered recalls without clearing. Returns map of {entry-id [events]}."
  []
  (bp/q-snapshot recall-buffer))

(m/=> get-buffered-recalls [:=> [:cat] [:map-of :any [:sequential :any]]])

(defn recall-buffer-stats
  "Diagnostic snapshot of buffer cap usage. Useful for /health endpoints."
  []
  (bp/q-stats recall-buffer))

(m/=> recall-buffer-stats [:=> [:cat] [:map [:capacity :int] [:size :int] [:keys :int] [:per-key-cap :int]]])

;; =============================================================================
;; CreatedEntry ADT — Sum type for session-tracked memory entries
;; =============================================================================

(defadt CreatedEntry
  "Session-tracked memory entry. Scoped or unscoped. `:type` is the memory
   type (\"decision\", \"convention\", …) when known — wrap synthesis breaks the
   session delta down by type so the hivemind piggyback reports real counts.
   `:agent-id` is the writer when known: a wrap keeps only what its own session
   wrote."
  [:entry/scoped   {:id string? :timestamp string? :project-id string? :type string? :agent-id string?}]
  [:entry/unscoped {:id string? :timestamp string? :type string? :agent-id string?}])

;; =============================================================================
;; Created IDs Tracking (Session-scoped)
;; =============================================================================

(def ^{:private true
       :doc "Hard cap on retained created-id entries (ENGINE-L1.3).
   Beyond this `register-created-id!` drops the oldest entries so a buffer
   that is never drained by a crystal harvest cannot grow without bound.
   Override via system property hive.created-ids-buffer.capacity for ops tuning."}
  created-ids-cap
  (Long/parseLong
   (or (System/getProperty "hive.created-ids-buffer.capacity") "10000")))

(defonce ^{:private true
           :doc "Buffer for tracking memory IDs created during this session.

   Bounded at `created-ids-cap` entries (drop-oldest): `register-created-id!`
   trims the oldest entries past the cap so a buffer that is never drained by
   a crystal harvest cannot grow without bound. A flat cap (vs the per-key
   lru/make-by-key used by `recall-buffer`) is used here because the
   flush-by-project contract retains cross-project scoped entries and folds
   unscoped (`:entry/unscoped`, project-agnostic) entries into every project
   flush — semantics that a per-key drain cannot express without a new
   per-key drain op on `IBoundedQueue`."}
  created-ids-buffer
  (atom []))

(defn- latest-created
  "ENTRIES, or the latest `created-ids-cap` of them. `into []` copies them into a
   fresh vector, so the head that is cut off is released (a subvec would hold
   on to it)."
  [entries]
  (let [over (- (count entries) created-ids-cap)]
    (if (pos? over) (into [] (subvec entries over)) entries)))

(defn register-created-id!
  "Register a created memory entry ID. Constructs CreatedEntry ADT.
   Optional `type` (the memory type string) is threaded onto the entry so
   wrap synthesis can break the session delta down by type. Optional
   `agent-id` names the writer, so a wrap can tell its own entries from those
   of another session in the same project; without it the writer is the
   session of the request in flight, resolved the way `create-recall-event`
   resolves its reader.
   Bounded: retains at most `created-ids-cap` entries, dropping the oldest."
  ([entry-id project-id] (register-created-id! entry-id project-id nil))
  ([entry-id project-id type] (register-created-id! entry-id project-id type nil))
  ([entry-id project-id type agent-id]
   (when entry-id
     (let [author (or agent-id (ctx/current-session-agent-id))
           fields (cond-> {:id entry-id :timestamp (.toString (java.time.Instant/now))}
                    type   (assoc :type type)
                    author (assoc :agent-id author))
           entry  (if project-id
                    (created-entry :entry/scoped (assoc fields :project-id project-id))
                    (created-entry :entry/unscoped fields))]
       (swap! created-ids-buffer #(latest-created (conj % entry)))))))

(m/=> register-created-id! [:function
                            [:=> [:cat [:maybe :string] [:maybe :string]] [:maybe [:vector CreatedEntryS]]]
                            [:=> [:cat [:maybe :string] [:maybe :string] [:maybe :string]] [:maybe [:vector CreatedEntryS]]]
                            [:=> [:cat [:maybe :string] [:maybe :string] [:maybe :string] [:maybe :string]] [:maybe [:vector CreatedEntryS]]]])

(defn get-created-ids
  "Get all created IDs without clearing."
  []
  @created-ids-buffer)

(m/=> get-created-ids [:=> [:cat] [:vector CreatedEntryS]])

;; =============================================================================
;; Pure Partition (Calculation — extracted from Action per Grokking Simplicity)
;; =============================================================================

(defn partition-by-project
  "Partition entries by project-id. Returns [matched retained].
   Unscoped entries are included in matched (they belong to any project)."
  [entries project-id]
  (reduce (fn [[m r] entry]
            (adt-case CreatedEntry entry
                      :entry/scoped   (if (= project-id (:project-id entry))
                                        [(conj m entry) r]
                                        [m (conj r entry)])
                      :entry/unscoped [(conj m entry) r]))
          [[] []]
          entries))

(m/=> partition-by-project [:=> [:cat [:sequential CreatedEntryS] [:maybe :string]] [:tuple [:vector CreatedEntryS] [:vector CreatedEntryS]]])

;; =============================================================================
;; Flush (Action — IO sandwich: read atom → pure partition → write atom)
;; =============================================================================

(defn- drain-created!
  "Take out of the buffer what SPLIT, a fn of the entries answering
   [matched retained], matches, and answer it. One atomic swap: an entry
   registered meanwhile is neither lost nor taken twice."
  [split]
  (first (split (first (swap-vals! created-ids-buffer (comp second split))))))

(defn flush-created-ids!
  "Flush created IDs. 0-arity: all. 1-arity: filtered by project-id, whoever
   wrote them. 2-arity: only those an agent of `lineage` wrote in `project-id`;
   the entries of another session stay for that session's own wrap."
  ([] (drain-created! (fn [entries] [entries []])))
  ([project-id]
   (if (nil? project-id)
     (flush-created-ids!)
     (drain-created! #(partition-by-project % project-id))))
  ([project-id lineage]
   (drain-created! #(ownership/split-created % project-id lineage))))

(m/=> flush-created-ids! [:function
                          [:=> [:cat] [:vector CreatedEntryS]]
                          [:=> [:cat [:maybe :string]] [:vector CreatedEntryS]]
                          [:=> [:cat [:maybe :string] ownership/Lineage] [:vector CreatedEntryS]]])

(defn restore-created-ids!
  "Put ENTRIES, flushed for a wrap that stored nothing, back before what was
   registered meanwhile. One the buffer holds already is not added again."
  [entries]
  (swap! created-ids-buffer
         (fn [buf]
           (let [held (into #{} (map :id) buf)]
             (latest-created (into (into [] (remove (comp held :id)) entries) buf)))))
  nil)

(m/=> restore-created-ids! [:=> [:cat [:sequential CreatedEntryS]] :nil])

(comment
  ;; Example usage
  (detect-recall-context
   {:source "agent"
    :session "2026-01-04"
    :project "hive-mcp"
    :entry-session "2026-01-03"
    :entry-project "hive-mcp"
    :explicit? false})
  ;; => :explicit-reference (noop) or classified context (with extension)

  (aggregate-recalls
   [{:context :explicit-reference}
    {:context :explicit-reference}
    {:context :cross-session}
    {:context :catchup-structural}
    {:context :catchup-structural}
    {:context :catchup-structural}])
  ;; => [] (noop) or [{:context :catchup-structural :count 3} ...] (with extension)

  ;; CreatedEntry ADT examples
  (created-entry :entry/scoped {:id "n-123" :timestamp "2026-01-01T10:00:00Z" :project-id "project-alpha"})
  (created-entry :entry/unscoped {:id "n-456" :timestamp "2026-01-01T10:00:00Z"})

  (partition-by-project
   [(created-entry :entry/scoped {:id "a" :timestamp "t1" :project-id "project-alpha"})
    (created-entry :entry/scoped {:id "b" :timestamp "t2" :project-id "project-beta"})
    (created-entry :entry/unscoped {:id "c" :timestamp "t3"})]
   "project-alpha"))
