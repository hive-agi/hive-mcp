(ns hive-mcp.channel.heard-ledger
  "When each agent id was last heard by this process, and over which path.

   `hive-mcp.delivery.fanout/fanout!` records every event here before it
   delivers it, shouts made in this process and shouts that arrive over the
   backbone alike. The hivemind shout ring cannot answer this question: it
   holds local shouts only, drops an id a fixed time after its FIRST shout and
   keeps a hundred ids.

   An id the ledger does not hold is unknown, never silent: it may have been
   heard by an earlier process, or evicted."
  (:require [clojure.string :as str]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def max-ids
  "Ids kept. Past it the id heard longest ago is forgotten."
  4096)

(def Heard
  "The last time an id was heard (epoch ms). `:remote?` stays true once the id
   was heard over the backbone: it runs in another process, whose shouts can
   be lost on the way."
  [:map [:at :int] [:remote? :boolean]])

(def Ledger
  "agent id -> Heard."
  [:map-of :string Heard])

(defn hear
  "`ledger` with `id` heard at `now`, holding at most `limit` ids. Pure."
  [ledger id now remote? limit]
  (let [heard (assoc ledger id {:at      now
                                :remote? (boolean (or remote? (get-in ledger [id :remote?])))})]
    (if (> (count heard) limit)
      (dissoc heard (key (apply min-key (comp :at val) heard)))
      heard)))

(m/=> hear [:=> [:cat Ledger :string :int :any [:int {:min 1}]] Ledger])

(defonce ^:private ledger (atom {}))

(defn record!
  "Record that the sender of the delivery `event` was heard (at `now`). An
   event that names no agent is ignored."
  ([event] (record! event (System/currentTimeMillis)))
  ([{:keys [agent-id via]} now]
   (let [id (str agent-id)]
     (when-not (str/blank? id)
       (swap! ledger hear id now (= :nats-inbound via) max-ids)))
   nil))

(m/=> record! [:function
               [:=> [:cat :map] :nil]
               [:=> [:cat :map :int] :nil]])

(defn last-heard
  "The Heard entry of `id`, nil when the ledger does not hold it."
  [id]
  (get @ledger id))

(m/=> last-heard [:=> [:cat :any] [:maybe Heard]])

(defn reset-ledger!
  "Forget every id. For tests."
  []
  (reset! ledger {})
  nil)

(m/=> reset-ledger! [:=> [:cat] :nil])
