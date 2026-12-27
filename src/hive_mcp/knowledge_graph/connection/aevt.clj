(ns hive-mcp.knowledge-graph.connection.aevt
  "Port: walk attributes' datoms in ENTITY order (the AEVT index) and join
   them on the entity id, streaming.

   `attr-values-by-eid` answers a lazy seq of [eid value] for every datom of
   one attribute, ascending by eid, read straight from the index of the
   store's snapshot. `entity-rows` merge-joins one such seq per attribute
   against a driver attribute, so N entities with K attributes cost K index
   walks instead of N entity reads.

   Dispatch is on the SNAPSHOT's class (see connection.avet):

     datascript.db.* -> datascript.core/datoms :aevt
     datahike.db.*   -> datahike.api/datoms    :aevt

   Any other engine answers nil, and callers keep their per-entity path."
  (:require [hive-mcp.knowledge-graph.connection.avet :as avet]
            [hive-spi.kg.protocol :as spi]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private engine-index
  "Snapshot class namespace -> datoms fn symbol answering :aevt."
  {"datascript.db" 'datascript.core/datoms
   "datahike.db"   'datahike.api/datoms})

(defn snapshot-reader
  "A fn of attr -> lazy seq of [eid value] ascending by eid, all read from ONE
   snapshot of `store`; nil when the store's engine has no AEVT walk."
  [store]
  (let [db     (spi/db-snapshot store)
        fn-sym (get engine-index (avet/engine-of db))]
    (when fn-sym
      (let [datoms (requiring-resolve fn-sym)]
        (fn [attr]
          (map (fn [d] [(:e d) (:v d)]) (datoms db :aevt attr)))))))

(m/=> snapshot-reader [:=> [:cat :any] [:maybe ifn?]])

(defn- advance
  "Drop the pairs of `s` whose eid is below `e`."
  [s e]
  (drop-while #(< (long (first %)) (long e)) s))

(defn merge-join
  "Lazy seq of [eid {attr value}] for every pair of `driver` (ascending by
   eid), each map carrying the driver's attr plus every attr of `others`
   (a map attr -> ascending [eid value] seq) that has a datom on that eid.
   Absent attrs are absent keys, like a pull."
  [driver-attr driver others]
  (letfn [(step [driver others]
            (lazy-seq
             (when-let [[e v] (first driver)]
               (let [others (into {} (map (fn [[a s]] [a (advance s e)])) others)
                     row    (reduce-kv (fn [row a s]
                                         (let [[e2 v2] (first s)]
                                           (if (and e2 (== (long e2) (long e)))
                                             (assoc row a v2)
                                             row)))
                                       {driver-attr v}
                                       others)]
                 (cons [e row] (step (rest driver) others))))))]
    (step driver others)))

(m/=> merge-join [:=> [:cat :keyword [:sequential :any] [:map-of :keyword [:sequential :any]]]
                  [:sequential [:tuple :int :map]]])

(defn entity-rows
  "Lazy seq of [eid {attr value}] for every entity holding `driver-attr`,
   ascending by eid, with each of `attrs` the entity has, all read from one
   snapshot; nil when the store's engine has no AEVT walk."
  [store driver-attr attrs]
  (when-let [read (snapshot-reader store)]
    (merge-join driver-attr
                (read driver-attr)
                (into {} (map (juxt identity read)) (remove #{driver-attr} attrs)))))

(m/=> entity-rows [:=> [:cat :any :keyword [:sequential :keyword]]
                   [:maybe [:sequential [:tuple :int :map]]]])
