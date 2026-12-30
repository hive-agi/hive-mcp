(ns hive-mcp.channel.heard-ledger
  "When each agent id was last heard, and the recorded END of its last run.

   `hive-mcp.delivery.fanout/fanout!` records every event here before it
   delivers it, shouts made in this process and shouts that arrive over the
   backbone alike. An id the ledger does not hold is unknown, never dead.

   An END is a terminal exit (`ending-events`) whose :data carries a
   :termination other than :parked, and that is not a :deliberate? shout. It
   is stamped with the time it arrived here. An end that names another run
   (:run-id in :data) than the last start did is the late end of a
   predecessor and changes nothing. Whatever else is heard of an id erases
   its recorded end: a ling that speaks is alive.

   An END is what was announced, not proof that nothing runs: an end that
   names no run may be that of a refused second dispatch. Who removes or hides
   a row on it asks the ling's backend too
   (`hive-mcp.tools.agent.reconcile/ended-row?`)."
  (:require [clojure.string :as str]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def max-ids
  "Ids kept. Past it the id heard longest ago is forgotten."
  4096)

(def ending-events
  "Terminal exit event types that END a run. :parked is not one: a parked run
   is resumed at its chat-point tip."
  #{:completed :truncated :error :context-death :aborted :killed})

(def End
  "The recorded end of a run: when (epoch ms) and how (the terminal event)."
  [:map [:ended-at :int] [:how :keyword]])

(def Heard
  "The last time an id was heard (epoch ms). `:run-id` is the run its last
   start named, absent when it named none. `:end` is the recorded end of its
   last run, absent while none is recorded."
  [:map
   [:at :int]
   [:run-id {:optional true} :string]
   [:end {:optional true} End]])

(def Ledger
  "agent id -> Heard."
  [:map-of :string Heard])

(defn- kw
  "`v` as a keyword (keyword or non-blank string), else nil."
  [v]
  (cond (keyword? v) v
        (and (string? v) (seq v)) (keyword v)
        :else nil))

(defn- event-type
  [{:keys [event-type event_type]}]
  (kw (or event-type event_type)))

(defn- event-datum
  "The value of `k` in the :data of `event`, under a keyword or string key."
  [event k]
  (let [data (:data event)]
    (when (map? data)
      (or (get data k) (get data (name k))))))

(defn- end-of-event
  "How `event` ends the run of its sender, or nil when it does not: a
   terminal exit carries :termination in its :data and is not :deliberate? (a
   ling that shouts \"completed\" mid-run must not end itself)."
  [event]
  (let [etype (event-type event)
        term  (kw (event-datum event :termination))]
    (when (and (contains? ending-events etype)
               (not (:deliberate? event))
               (some? term)
               (not= :parked term))
      etype)))

(defn- heard-after
  "The Heard entry of an id after `event`, heard at `now`, from its entry
   `old` (nil when unknown). Pure."
  [old event now]
  (let [run     (some-> (event-datum event :run-id) str not-empty)
        started (:run-id old)
        how     (end-of-event event)]
    (cond
      (= :started (event-type event))
      (cond-> {:at now} run (assoc :run-id run))

      (and how run started (not= run started))
      old

      :else
      (cond-> {:at now}
        started (assoc :run-id started)
        how     (assoc :end {:ended-at now :how how})))))

(defn- hear
  "`ledger` with the `event` of `id` heard at `now`, holding at most `limit`
   ids. Pure."
  [ledger id event now limit]
  (let [ledger' (update ledger id heard-after event now)]
    (if (> (count ledger') limit)
      (dissoc ledger' (key (apply min-key (comp :at val) ledger')))
      ledger')))

(defonce ^:private ledger (atom {}))

(defonce ^{:doc "When this process began to record (epoch ms). An id it has never heard has
   been silent at least since then."}
  listening-since
  (System/currentTimeMillis))

(defn record!
  "Record that the sender of the delivery `event` was heard (at `now`), and
   the end of its run when `event` is one (ns docstring). An event that names
   no agent is ignored."
  ([event] (record! event (System/currentTimeMillis)))
  ([{:keys [agent-id] :as event} now]
   (let [id (str agent-id)]
     (when-not (str/blank? id)
       (swap! ledger hear id event now max-ids)))
   nil))

(m/=> record! [:function
               [:=> [:cat :map] :nil]
               [:=> [:cat :map :int] :nil]])

(defn last-heard
  "The Heard entry of `id`, nil when the ledger does not hold it."
  [id]
  (get @ledger id))

(m/=> last-heard [:=> [:cat :any] [:maybe Heard]])

(defn end-of
  "The recorded end {:ended-at :how} of the last run of `id`, or nil when no
   end of it is recorded (unknown is not ended)."
  [id]
  (:end (get @ledger id)))

(m/=> end-of [:=> [:cat :any] [:maybe End]])

(defn reset-ledger!
  "Forget every id. For tests."
  []
  (reset! ledger {})
  nil)

(m/=> reset-ledger! [:=> [:cat] :nil])
