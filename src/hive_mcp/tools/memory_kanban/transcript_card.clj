(ns hive-mcp.tools.memory-kanban.transcript-card
  "Which exchanges belong to a kanban card: the card's agents, its runs and
   the time window a coordinator worked it.

   A card names its exchanges three ways (decision 20261206145437-0c3e3067,
   contract A):
     tags   `ling:<agent-id>`, `chat-run:<uuid>`,
            `agent-session:coordinator:<8hex>`
     claim  {:owner <agent or coordinator id> :since <timestamp>}
     runs   chat-point runs whose meta :kanban-task-id is the card
   and a transcript entry may carry :transcript/kanban-task-id.

   `card-selection` and `card-entry?` are pure. Every key they read is
   optional: an old run without :kanban-task-id, an entry without
   :transcript/kanban-task-id, a card without a claim or a closing move all
   still select. Coordinator entries are clipped to the window from the
   claim's since (else the card's :started) to the card's move to review or
   done (open when it never moved there).

   The card is read through a port, (fn [card-id]) -> Result<CardFacts>;
   `default-card-port` reads the kanban store and, when the hive-knowledge
   addon is mounted, its :tl/timeline extension for the move time. Both are
   resolved softly."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-mcp.resilience.swallow :as swallow])
  (:import [java.time Instant OffsetDateTime ZonedDateTime]
           [java.time.format DateTimeFormatter]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Values
;; =============================================================================

(def CardFacts
  "What the transcript selection needs of one card. Times are epoch ms."
  [:map
   [:id :string]
   [:status {:optional true} [:maybe :string]]
   [:tags {:optional true} [:maybe [:sequential :string]]]
   [:claim {:optional true} [:maybe [:map [:owner :string] [:since {:optional true} [:maybe :string]]]]]
   [:started-at {:optional true} [:maybe :int]]
   [:closed-at {:optional true} [:maybe :int]]])

(def RunRow
  "A chat-point run summary as the runs port lists it; :kanban-task-id is
   present only on runs spawned on a card."
  [:map
   [:run-id {:optional true} :any]
   [:agent-id {:optional true} :any]
   [:kanban-task-id {:optional true} :any]])

(def Selection
  "The exchanges of one card."
  [:map
   [:card :string]
   [:agents [:vector :string]]
   [:coordinators [:set :string]]
   [:runs [:vector [:map [:run-id :string] [:agent-id [:maybe :string]] [:via [:vector :keyword]]]]]
   [:window [:map [:from [:maybe :int]] [:to [:maybe :int]]]]])

;; =============================================================================
;; Time
;; =============================================================================

(def ^:private kanban-format
  "How kanban stamps claim.since / started / completed: 2026-12-06T15:39:40-0300."
  (DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ssZ"))

(defn parse-time
  "Epoch ms of a kanban or ISO-8601 timestamp, an inst, or epoch ms. nil when
   absent or unreadable."
  [t]
  (cond
    (nil? t)     nil
    (integer? t) (long t)
    (inst? t)    (inst-ms t)
    (string? t)
    (let [s (str/trim t)]
      (when-not (str/blank? s)
        (or (when (re-matches #"\d{10,}" s) (parse-long s))
            (some (fn [parse] (swallow/attempt-ex (parse s)))
                  [#(.toEpochMilli (.toInstant (ZonedDateTime/parse % kanban-format)))
                   #(.toEpochMilli (Instant/parse %))
                   #(.toEpochMilli (.toInstant (OffsetDateTime/parse %)))]))))
    :else nil))

(m/=> parse-time [:=> [:cat :any] [:maybe :int]])

;; =============================================================================
;; Selection (pure)
;; =============================================================================

(defn- tag-values
  "The values of the tags of `card` that start with `prefix`."
  [card prefix]
  (into []
        (comp (filter string?)
              (filter #(str/starts-with? % prefix))
              (map #(subs % (count prefix)))
              (remove str/blank?))
        (:tags card)))

(defn coordinator-agent
  "The transcript agent id of a coordinator id: `coordinator:<first 8 chars
   of its session token>`, the id an ingested Claude Code session is stored
   under. nil when `id` names no coordinator session."
  [id]
  (when-let [[_ token] (re-find #"^coordinator:([^-:\s]+)" (str id))]
    (str "coordinator:" (subs token 0 (min 8 (count token))))))

(m/=> coordinator-agent [:=> [:cat :any] [:maybe :string]])

(defn coordinator?
  "True when `agent-id` is a coordinator session's transcript agent."
  [agent-id]
  (str/starts-with? (str agent-id) "coordinator:"))

(m/=> coordinator? [:=> [:cat :any] :boolean])

(defn- owner-agent
  "The agent a claim owner names: a coordinator's session agent, else the
   owner itself (a ling)."
  [owner]
  (when-not (str/blank? (str owner))
    (if (str/starts-with? (str owner) "coordinator")
      (coordinator-agent owner)
      (str owner))))

(defn card-selection
  "Pure: the agents, runs and coordinator window of `card` (CardFacts),
   given the chat-point `runs` (RunRow, any order).

   agents   the card's `ling:` tags, its `agent-session:coordinator:` tags
            as `coordinator:<8hex>`, the claim owner, and the agent of every
            selected run. Sorted, distinct.
   runs     the card's `chat-run:` tags and every run whose :kanban-task-id
            is the card, each with :via [:tag :meta].
   window   {:from claim.since or :started-at, :to :closed-at}."
  [card runs]
  (let [id        (str (:id card))
        by-run    (into {} (keep (fn [row] (when-let [rid (some-> (:run-id row) str)] [rid row]))) runs)
        tag-runs  (set (tag-values card "chat-run:"))
        meta-runs (into #{} (keep (fn [row]
                                    (when (and (some? (:kanban-task-id row))
                                               (= id (str (:kanban-task-id row))))
                                      (some-> (:run-id row) str))))
                        runs)
        run-rows  (mapv (fn [rid]
                          {:run-id   rid
                           :agent-id (some-> (get-in by-run [rid :agent-id]) str)
                           :via      (cond-> []
                                       (tag-runs rid)  (conj :tag)
                                       (meta-runs rid) (conj :meta))})
                        (sort (into tag-runs meta-runs)))
        coords    (into #{} (keep #(coordinator-agent (str "coordinator:" %)))
                        (tag-values card "agent-session:coordinator:"))
        owner     (owner-agent (get-in card [:claim :owner]))
        agents    (-> #{}
                      (into (tag-values card "ling:"))
                      (into coords)
                      (cond-> owner (conj owner))
                      (into (keep :agent-id) run-rows))]
    {:card         id
     :agents       (vec (sort agents))
     :coordinators (into #{} (filter coordinator?) agents)
     :runs         run-rows
     :window       {:from (or (parse-time (get-in card [:claim :since])) (:started-at card))
                    :to   (:closed-at card)}}))

(m/=> card-selection [:=> [:cat CardFacts [:maybe [:sequential RunRow]]] Selection])

(defn entry-card
  "The card an entry was recorded on, or nil (old entries carry none)."
  [entry]
  (some-> (or (:transcript/kanban-task-id entry) (:kanban-task-id entry)) str not-empty))

(m/=> entry-card [:=> [:cat [:maybe [:map-of :any :any]]] [:maybe :string]])

(defn- entry-ms [entry]
  (let [t (or (:transcript/timestamp entry) (:timestamp entry))]
    (when (number? t) (long t))))

(defn card-entry?
  "Pure: does `entry` of agent `agent-id` belong to `selection`'s card?
   An entry stamped with a card belongs exactly when it is this card. An
   unstamped entry of a coordinator belongs when its timestamp falls in the
   window (an entry with no timestamp is kept: nothing can clip it). Every
   other unstamped entry of a selected agent belongs."
  [{:keys [card coordinators window]} agent-id entry]
  (if-let [c (entry-card entry)]
    (= c card)
    (if-not (contains? coordinators agent-id)
      true
      (let [t (entry-ms entry)
            {:keys [from to]} window]
        (or (nil? t)
            (and (or (nil? from) (>= t (long from)))
                 (or (nil? to) (<= t (long to)))))))))

(m/=> card-entry? [:=> [:cat Selection :any [:maybe [:map-of :any :any]]] :boolean])

(defn card-entries
  "Pure: the entries of `agent-id` that belong to `selection`'s card."
  [selection agent-id entries]
  (filterv #(card-entry? selection agent-id %) entries))

(m/=> card-entries [:=> [:cat Selection :any [:maybe [:sequential :any]]] [:vector :any]])

;; =============================================================================
;; Kanban read port (boundary)
;; =============================================================================

(def ^:private closing-statuses #{"review" "inreview" "done"})

(defn- content-get [content k]
  (when (map? content) (or (get content k) (get content (name k)))))

(defn closing-move
  "Pure: epoch ms of the card's first move into review or done at or after
   `from` (nil = any), read from timeline `events` ({:at :kind :to}); nil
   when there is none."
  [events from]
  (->> events
       (filter (fn [{:keys [at to]}]
                 (and (integer? at)
                      (closing-statuses (some-> to name))
                      (or (nil? from) (>= (long at) (long from))))))
       (map :at)
       sort
       first))

(m/=> closing-move [:=> [:cat [:maybe [:sequential :map]] [:maybe :int]] [:maybe :int]])

(defn entry->card-facts
  "Pure: CardFacts of kanban store `entry` (id `id`) whose decoded content
   is `content`, with timeline `events` (possibly empty) for the move into
   review or done; the content's :completed stands in when no event names it."
  [id entry content events]
  (let [claim   (content-get content :claim)
        owner   (some-> (content-get claim :owner) str not-empty)
        since   (let [s (content-get claim :since)] (when (string? s) s))
        status  (some-> (content-get content :status) str)
        started (parse-time (content-get content :started))
        from    (or (parse-time since) started)
        closed  (when (closing-statuses status)
                  (or (closing-move events from)
                      (parse-time (content-get content :completed))))]
    (cond-> {:id (str id) :status status :tags (vec (filter string? (:tags entry)))}
      owner   (assoc :claim (cond-> {:owner owner} since (assoc :since since)))
      started (assoc :started-at started)
      closed  (assoc :closed-at closed))))

(m/=> entry->card-facts [:=> [:cat :any [:maybe :map] [:maybe :map] [:maybe [:sequential :map]]] CardFacts])

(defn- soft [sym] (swallow/attempt (requiring-resolve sym)))

(defn- timeline-events
  "Events of the card from hive-knowledge's :tl/timeline extension, or []
   when it is not mounted or refuses."
  [id]
  (or (swallow/attempt
       (when-let [get-ext (soft 'hive-mcp.extensions.registry/get-extension)]
         (when-let [f (get-ext :tl/timeline)]
           (let [t (f {:task_id id})]
             (when-not (:error t) (vec (:events t)))))))
      []))

(defn default-card-port
  "(fn [card-id]) -> Result<CardFacts>, read from the kanban store (the
   facade's get-entry-by-id) and the :tl/timeline extension. Errs
   :transcript/card-not-found for an unknown id and
   :transcript/kanban-unavailable when the kanban store is not loaded."
  []
  (fn [card-id]
    (let [get-entry  (soft 'hive-mcp.vectordb.kanban-facade/get-entry-by-id)
          content-of (soft 'hive-mcp.tools.kanban.transitions/entry-content)]
      (if-not (and get-entry content-of)
        (r/err :transcript/kanban-unavailable {:message "the kanban store is not loaded"})
        (let [res (r/try-effect (get-entry card-id))]
          (cond
            (not (r/ok? res)) res
            (nil? (:ok res))  (r/err :transcript/card-not-found
                                     {:card card-id :message (str "No kanban card " card-id)})
            :else
            (let [entry (:ok res)]
              (r/try-effect
               (entry->card-facts card-id entry (content-of entry) (timeline-events card-id))))))))))

(def CardPort
  "The card port: (fn [card-id]) -> Result<CardFacts>."
  [:fn {:gen/elements [(fn [id] (r/ok {:id (str id) :tags []}))]} ifn?])

(m/=> default-card-port [:=> [:cat] CardPort])
