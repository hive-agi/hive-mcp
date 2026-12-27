(ns hive-mcp.tools.memory.crud.edge-queue
  "Durable local queue of KG edge intents whose write outran the :kg-edges
   stage budget of a memory add. The entry is already stored; the intent
   names the edges it still owes. A record is keyed by the entry id, so a
   second park for the same entry merges instead of duplicating, and the
   drain skips any edge that already exists, so a retry or a late write
   never doubles an edge.

   Persistence only: the drain takes the edge writer as a port, so this
   namespace needs nothing from the memory write path."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [taoensso.timbre :as log]
            [hive-mcp.tools.memory.crud.deferred :as deferred]
            [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:dynamic *queue-dir*
  (str (System/getProperty "user.home") "/.local/share/hive/pending-kg-edges"))

(defn- path-for [id]
  (io/file *queue-dir*
           (str (apply str (map #(format "%02x" (bit-and 0xff %))
                                (.getBytes (str id) "UTF-8")))
                ".edn")))

(defn lookup
  "The queued record for entry `id`, or nil."
  [id]
  (let [f (path-for id)]
    (when (.exists f)
      (edn/read-string (slurp f)))))

(defn- write-record!
  [{:keys [entry-id] :as record}]
  (let [target (path-for entry-id)
        dir    (.getParentFile target)
        _      (.mkdirs dir)
        temp   (java.io.File/createTempFile "pending-" ".edn" dir)]
    (try
      (spit temp (pr-str record))
      (java.nio.file.Files/move (.toPath temp) (.toPath target)
                                (into-array java.nio.file.CopyOption
                                            [java.nio.file.StandardCopyOption/REPLACE_EXISTING
                                             java.nio.file.StandardCopyOption/ATOMIC_MOVE]))
      entry-id
      (finally (.delete temp)))))

(defn merge-edges
  "Pure: `existing` and `incoming` edge intents, each {:relation :to}, each
   pair once, in first-seen order."
  [existing incoming]
  (vec (distinct (map #(select-keys % [:relation :to]) (concat existing incoming)))))

(defn park!
  "Persist the edges owed to `entry-id`: {:entry-id :edges [{:relation :to}]
   :store-key :project-id :created-by}. Merges with a record already queued
   for the entry. Answers the entry id; throws when persistence fails, so the
   caller never reports 'queued' for something that is not on disk."
  [{:keys [entry-id edges] :as record}]
  (let [prior (lookup entry-id)]
    (write-record! (-> (merge prior record)
                       (assoc :edges (merge-edges (:edges prior) edges)
                              :queued-at (or (:queued-at prior) (str (java.time.Instant/now))))))))

(defn remove!
  "Acknowledge a drained record."
  [id]
  (java.nio.file.Files/deleteIfExists (.toPath (path-for id))))

(defn pending-ids
  "Entry ids with a queued record, by file name (a corrupt record never hides
   the others)."
  []
  (let [dir (io/file *queue-dir*)]
    (if (.isDirectory dir)
      (->> (.listFiles dir)
           (keep #(deferred/id-of-file-name (.getName ^java.io.File %)))
           sort
           vec)
      [])))

(defn- stamp-attempt!
  [id cause]
  (try
    (when-let [rec (lookup id)]
      (write-record! (assoc rec
                            :attempts (inc (or (:attempts rec) 0))
                            :last-error (str cause)
                            :last-attempt-at (str (java.time.Instant/now)))))
    (catch Exception e
      (log/warn "Could not stamp the attempt on KG edge record" id "-" (ex-message e)))))

(defn drain!
  "Run `apply!` (record -> {:done? bool :reason kw}) over every queued record.
   A record is removed only when `apply!` answers :done? true; a failure or a
   not-yet-possible write (e.g. the entry is not indexed yet) leaves it
   queued with its attempt count. Answers {:total :applied :stuck [ids]}."
  [apply!]
  (let [ids     (pending-ids)
        results (mapv (fn [id]
                        (try
                          (let [rec (lookup id)
                                res (when rec (apply! rec))]
                            (cond
                              (nil? rec)       {:id id :status :gone}
                              (:done? res)     (do (remove! id) {:id id :status :applied})
                              :else            (do (stamp-attempt! id (:reason res))
                                                   {:id id :status :stuck})))
                          (catch Exception e
                            (log/warn "KG edge queue: drain failed for" id "-" (ex-message e))
                            (stamp-attempt! id (ex-message e))
                            {:id id :status :stuck})))
                      ids)
        by      (frequencies (map :status results))]
    (cond-> {:total   (count ids)
             :applied (get by :applied 0)}
      (pos? (get by :stuck 0)) (assoc :stuck (vec (keep #(when (= :stuck (:status %)) (:id %)) results))))))

;;; Contracts

(def EdgeIntent [:map [:relation :string] [:to :any]])

(m/=> merge-edges [:=> [:cat [:maybe [:sequential :map]] [:maybe [:sequential :map]]]
                   [:vector :map]])
(m/=> park! [:=> [:cat [:map [:entry-id :string] [:edges [:sequential EdgeIntent]]]] :string])
(m/=> pending-ids [:=> [:cat] [:vector :string]])
(m/=> drain! [:=> [:cat ifn?] [:map [:total :int] [:applied :int]]])
(m/=> lookup [:=> [:cat :any] [:maybe :map]])
(m/=> remove! [:=> [:cat :any] :boolean])
