(ns hive-mcp.tools.migrate.batch
  "Batched store-to-store migration — the DIP port plus its default impl.

   `sync!` and `verify` need nothing but `IMemoryStore`, so the default
   implementation lives here and core migrates with no backend on the
   classpath. A backend that can move entries faster than entry-at-a-time
   registers its own implementation via `set-migrator!`.

   Contract:
     sync!  => {:extracted N :transformed N :loaded-ok N :loaded-fail N
                :loaded-queued N :batches N :dry-run? bool}
     verify => {:checked N :ok N :missing [id ...]}

   A load is read through hive-spi.memory.contract (`load-write-outcome`):
   a refusal map or nil is :loaded-fail, a queue ack is :loaded-queued."
  (:require [hive-spi.memory.ports :as ports]
            [taoensso.timbre :as log]
            [hive-spi.memory.contract :as contract]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Port
;; =============================================================================

(defprotocol IBatchMigrator
  "Move entries between two IMemoryStores in batches."
  (sync! [this opts]
    "Extract via (:source-fn opts), normalize, and upsert into (:target opts).
     Honours :batch-size and :dry-run?. Returns the migration report.")
  (verify [this opts]
    "Round-trip-check (:ids opts) against (:target opts). Returns the report."))

;; =============================================================================
;; Default implementation — pure IMemoryStore, no backend required
;; =============================================================================

(defn- extract
  [{:keys [source-fn]}]
  (assert source-fn "sync! requires :source-fn")
  (source-fn))

(defn- transform
  "Normalize entries to the shape every store accepts."
  [entries]
  (vec
   (for [e entries]
     (-> e
         (update :id   #(or % (str (random-uuid))))
         (update :type #(or % :note))
         (update :tags #(or % []))))))

(defn load-write-outcome
  "Classify the answer R of a target add-entry! as :ok, :queued or :fail.
   A contract-compliant store answers an id string on success, so the answer
   is read through hive-spi.memory.contract rather than for a :success? key:
   a refusal map (failure?) and a nil answer are :fail, a queue ack is
   :queued (accepted for replay, not durable yet), anything else is :ok."
  [r]
  (cond
    (nil? r)              :fail
    (contract/failure? r) :fail
    (contract/queued? r)  :queued
    :else                 :ok))

(defn- load-batch!
  [target batch]
  (reduce (fn [{:keys [ok fail queued] :as acc} entry]
            (try
              (case (load-write-outcome (ports/add-entry! target entry))
                :ok     (assoc acc :ok (inc ok))
                :queued (assoc acc :queued (inc queued))
                :fail   (assoc acc :fail (inc fail)))
              (catch Throwable t
                (log/warn "[migrate/batch] load failed:" (ex-message t))
                (assoc acc :fail (inc fail)))))
          {:ok 0 :fail 0 :queued 0}
          batch))

(defrecord DefaultBatchMigrator []
  IBatchMigrator

  (sync! [_this {:keys [target batch-size dry-run?]
                 :or   {batch-size 500}
                 :as   opts}]
    (assert target "sync! requires :target IMemoryStore")
    (log/info "[migrate/batch] sync! starting — batch-size" batch-size)
    (let [raw         (extract opts)
          extracted   (count raw)
          entries     (transform raw)
          transformed (count entries)]
      (if dry-run?
        {:extracted     extracted
         :transformed   transformed
         :loaded-ok     0
         :loaded-fail   0
         :loaded-queued 0
         :batches       0
         :dry-run?      true}
        (let [batches (partition-all batch-size entries)
              totals  (reduce (fn [acc batch]
                                (let [{:keys [ok fail queued]} (load-batch! target batch)]
                                  (-> acc
                                      (update :loaded-ok     + ok)
                                      (update :loaded-fail   + fail)
                                      (update :loaded-queued + queued)
                                      (update :batches       inc))))
                              {:loaded-ok 0 :loaded-fail 0 :loaded-queued 0 :batches 0}
                              batches)]
          (merge {:extracted   extracted
                  :transformed transformed
                  :dry-run?    false}
                 totals)))))

  (verify [_this {:keys [target ids]}]
    (assert target "verify requires :target")
    (let [results (for [id ids]
                    (try
                      [id (some? (ports/get-entry target id))]
                      (catch Throwable _ [id false])))]
      {:checked (count ids)
       :ok      (count (filter second results))
       :missing (vec (map first (remove second results)))})))

;; =============================================================================
;; Registry
;; =============================================================================

(defonce ^:private migrator
  (atom (->DefaultBatchMigrator)))

(defn current-migrator
  "The registered IBatchMigrator implementation."
  []
  @migrator)

(defn set-migrator!
  "Register M as the IBatchMigrator implementation. Returns M."
  [m]
  (reset! migrator m)
  m)

;; =============================================================================
;; Contracts
;; =============================================================================

(def BatchMigrator
  "An IBatchMigrator implementation. The registry is a defonce, so after a
   reload of this namespace it may still hold a record built against the
   previous protocol interface; the interface is matched by name as well,
   which survives that reload where satisfies? would not."
  [:fn {:gen/elements [(->DefaultBatchMigrator)]}
   #(or (satisfies? IBatchMigrator %)
        (some (fn [^Class c] (= "hive_mcp.tools.migrate.batch.IBatchMigrator" (.getName c)))
              (supers (class %))))])

(m/=> load-write-outcome [:=> [:cat :any] [:enum :ok :queued :fail]])

(m/=> current-migrator [:=> [:cat] BatchMigrator])

(m/=> set-migrator! [:=> [:cat BatchMigrator] BatchMigrator])
