(ns hive-mcp.tools.memory.core
  "Core utilities and macros for memory tool handlers."
  (:require [hive-mcp.tools.core :refer [mcp-error]]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.addons.boot-health :as boot-health]
            [hive-mcp.memory.write-events :as write-events]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defmacro with-store
  "Execute body with memory store validation and error handling.
   Guards on store-set? (DIP: abstracts over any IMemoryStore backend)."
  [& body]
  `(if-not (mem-proto/store-set?)
     (mcp-error (boot-health/with-notice "Memory store not configured"))
     (try
       ~@body
       (catch Exception e#
         (mcp-error (ex-message e#))))))

(defmacro with-chroma
  "DEPRECATED: Use with-store. Kept for backward compatibility."
  [& body]
  `(with-store ~@body))

(defmacro with-entry
  "Execute body with entry lookup, handling not-found case."
  [[entry-sym id-expr] & body]
  `(with-store
     (if-let [~entry-sym (mem-proto/get-entry (mem-proto/get-store) ~id-expr)]
       (do ~@body)
       (mcp-error (str "Entry not found: " ~id-expr)))))

(def ^:private entry-locks
  (vec (repeatedly 256 #(Object.))))

(defn call-with-entry-lock
  "Run `f` (0-arity) while holding the lock of the entry `id`. A tool that
   reads an entry and writes it back runs under it, read included, so two
   writers of one entry never lose each other's change."
  [id f]
  (let [lock (nth entry-locks (mod (hash id) (count entry-locks)))]
    (locking lock
      (f))))

(m/=> call-with-entry-lock [:=> [:cat :any [:=> [:cat] :any]] :any])

(defmacro with-entry-lock
  "`call-with-entry-lock` around BODY."
  [id & body]
  `(call-with-entry-lock ~id (fn [] ~@body)))

(defn announce-update!
  "Announce that the entry `before` now reads as `after`, `fields` being the
   keys written. Tags the write took away are named under :tags-removed, so a
   reader that waits for one of them hears of it."
  [id before after fields]
  (let [removed (vec (remove (set (:tags after)) (:tags before)))]
    (write-events/notify! :updated
                          (cond-> {:id          id
                                   :memory-type (:type after)
                                   :tags        (:tags after)
                                   :project-id  (:project-id after)
                                   :fields      (vec fields)}
                            (seq removed) (assoc :tags-removed removed)))))

(m/=> announce-update! [:=> [:cat :any [:maybe :map] [:maybe :map] [:sequential :keyword]] :nil])
