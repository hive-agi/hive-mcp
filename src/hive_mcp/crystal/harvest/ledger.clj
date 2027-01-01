(ns hive-mcp.crystal.harvest.ledger
  "Which stretches of an agent's time a wrap has already counted, per project.

   A wrap resets the session start of the agent it was asked for, and of no
   other. The wrap of a coordinator still reaches back over what its ling did
   before the ling wrapped itself. So a wrap takes its stretch here before it
   reads (`take!`), and no later one counts that stretch again. A wrap that
   stored nothing puts it back (`give-back!`). Created memories need none of
   this: whoever takes them empties their buffer.

   Held in memory, like the spawn journal it is read with: a restart forgets
   both."
  (:require [hive-mcp.crystal.ownership :as ownership]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def Stretch
  "[from until), in epoch ms."
  [:tuple [:int {:min 0}] [:int {:min 0}]])

(def Counted
  "[project-id agent-id] -> the Stretches counted so far, in order and apart."
  [:map-of [:tuple [:maybe :string] :string] [:vector Stretch]])

(def ^:private counted-cap
  "The most agents the ledger holds. Those counted longest ago go first."
  10000)

(defonce ^{:private true :doc "The Counted of this server's life."}
  counted
  (atom {}))

(defn- joined
  "STRETCHES in order, those that touch made one."
  [stretches]
  (reduce (fn [done [from until]]
            (let [[start end] (peek done)]
              (if (and end (<= from end))
                (conj (pop done) [start (max end until)])
                (conj done [from until]))))
          []
          (sort stretches)))

(defn- without
  "What is left of STRETCHES outside TAKEN."
  [stretches taken]
  (reduce (fn [left [start end]]
            (into []
                  (comp (mapcat (fn [[from until]] [[from (min until start)] [(max from end) until]]))
                        (filter (fn [[from until]] (< from until))))
                  left))
          (vec stretches)
          taken))

(defn uncounted
  "What a wrap that begins at NOW may count of SPANS in PROJECT-ID: each agent's
   Spans up to NOW, less what COUNTED holds. An agent with nothing left keeps
   its entry, so the claim still speaks for a named session. Pure."
  [counted project-id spans now]
  (into {}
        (map (fn [[id held]]
               [id (without (joined (keep (fn [[from until]]
                                            (let [end (min now (or until now))]
                                              (when (< from end) [from end])))
                                          held))
                            (get counted [project-id id]))]))
        spans))

(m/=> uncounted [:=> [:cat Counted [:maybe :string] ownership/Spans [:int {:min 0}]]
                 [:map-of :string [:vector Stretch]]])

(defn- bounded
  "COUNTED with at most `counted-cap` agents, the latest counted ones."
  [counted]
  (if (<= (count counted) counted-cap)
    counted
    (into {} (take counted-cap) (sort-by (comp - second peek val) counted))))

(defn- count-in
  "COUNTED with the stretches CLAIMED, agent id -> Stretches, added."
  [counted project-id claimed]
  (bounded (reduce-kv (fn [acc id stretches]
                        (cond-> acc
                          (seq stretches) (update [project-id id] #(joined (into (vec %) stretches)))))
                      counted
                      claimed)))

(defn take!
  "Boundary: the `ownership/Claim` of a wrap of PROJECT-ID that begins at NOW,
   over the agents of SPANS. What it holds is counted from here on: of two wraps
   at the same time only one gets a stretch."
  [project-id spans now]
  (let [[before] (swap-vals! counted #(count-in % project-id (uncounted % project-id spans now)))]
    {:spans (uncounted before project-id spans now) :now now}))

(m/=> take! [:=> [:cat [:maybe :string] ownership/Spans [:int {:min 0}]] ownership/Claim])

(defn waiting
  "Boundary: the claim `take!` would answer, with nothing counted: for a reader
   that only shows what the next wrap will take."
  [project-id spans now]
  {:spans (uncounted @counted project-id spans now) :now now})

(m/=> waiting [:=> [:cat [:maybe :string] ownership/Spans [:int {:min 0}]] ownership/Claim])

(defn give-back!
  "Boundary: put CLAIM, taken by a wrap of PROJECT-ID that stored nothing, back
   for the next one."
  [project-id claim]
  (swap! counted
         (fn [counted]
           (reduce-kv (fn [acc id stretches]
                        (let [k    [project-id id]
                              left (without (get acc k) stretches)]
                          (if (seq left) (assoc acc k left) (dissoc acc k))))
                      counted
                      (:spans claim))))
  nil)

(m/=> give-back! [:=> [:cat [:maybe :string] ownership/Claim] :nil])
