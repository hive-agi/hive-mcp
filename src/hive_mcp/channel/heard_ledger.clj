(ns hive-mcp.channel.heard-ledger
  "When each agent id was last heard, and the recorded END of its last run.

   `hive-mcp.delivery.fanout/fanout!` records every event here before it
   delivers it, shouts made in this process and shouts that arrive over the
   backbone alike. An id the ledger does not hold is unknown, never dead.

   A row is hidden only on a recorded END of its run: a terminal exit of that
   id (:completed :truncated :error :context-death :aborted) that is not a
   deliberate mid-run shout and not a :parked end. A later start of the same
   id (:started) clears the end, so an id used again after its end is live
   again. Nothing else clears or records an end: silence is not an end."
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
  #{:completed :truncated :error :context-death :aborted})

(def End
  "The recorded end of a run: when (epoch ms) and how (the terminal event)."
  [:map [:ended-at :int] [:how :keyword]])

(def Heard
  "The last time an id was heard (epoch ms). `:remote?` stays true once the id
   was heard over the backbone: it runs in another process, whose shouts can
   be lost on the way. `:end` is the recorded end of its last run, absent
   while none is recorded."
  [:map
   [:at :int]
   [:remote? :boolean]
   [:end {:optional true} [:maybe End]]])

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

(defn- end-of-event
  "The End `event` records, or nil when it records none. A terminal exit is
   an event of `ending-events` carrying :termination in its :data and not
   marked :deliberate? (a ling that shouts \"completed\" mid-run must not end
   itself). A :parked end is not an end."
  [event]
  (let [etype (event-type event)
        data  (:data event)
        term  (when (map? data) (kw (or (:termination data) (get data "termination"))))]
    (when (and (contains? ending-events etype)
               (not (:deliberate? event))
               (some? term)
               (not= :parked term))
      {:how etype})))

(defn- hear
  "`ledger` with `id` heard at `now`, holding at most `limit` ids. `end` (an
   End or nil) records the end of its run; `clear?` drops any recorded end
   (a new start of the id). Pure."
  [ledger id now remote? end clear? limit]
  (let [old     (get ledger id)
        base    {:at now :remote? (boolean (or remote? (:remote? old)))}
        entry   (cond
                  clear?     base
                  (some? end) (assoc base :end end)
                  (:end old) (assoc base :end (:end old))
                  :else      base)
        ledger' (assoc ledger id entry)]
    (if (> (count ledger') limit)
      (dissoc ledger' (key (apply min-key (comp :at val) ledger')))
      ledger')))

(defonce ^:private ledger (atom {}))

(defn record!
  "Record that the sender of the delivery `event` was heard (at `now`). A
   :started event clears the end recorded for the id; a terminal exit records
   the end of its run. An event that names no agent is ignored."
  ([event] (record! event (System/currentTimeMillis)))
  ([{:keys [agent-id via] :as event} now]
   (let [id (str agent-id)]
     (when-not (str/blank? id)
       (let [etype   (event-type event)
             started? (= :started etype)
             end      (when-let [e (end-of-event event)] (assoc e :ended-at now))]
         (swap! ledger hear id now (= :nats-inbound via) end started? max-ids))))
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
