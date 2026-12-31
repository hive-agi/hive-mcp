(ns hive-mcp.tools.memory.core
  "Core utilities and macros for memory tool handlers."
  (:require [hive-mcp.tools.core :refer [mcp-error]]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.addons.boot-health :as boot-health]
            [hive-mcp.memory.write-events :as write-events]
            [hive-mcp.tools.memory.read-outcome :as read-outcome]
            [hive-spi.memory.contract :as contract]
            [clojure.string :as str]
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
  "Execute body with entry lookup, handling not-found case. When the store
   could not read the entry the answer is an error that says so, and body does
   not run."
  [[entry-sym id-expr] & body]
  `(with-store
     (let [id#    ~id-expr
           read#  (mem-proto/get-entry (mem-proto/get-store) id#)
           cause# (read-outcome/entry-read-failure read#)]
       (cond
         cause#       (mcp-error (read-outcome/read-failure-message id# cause#))
         (nil? read#) (mcp-error (str "Entry not found: " id#))
         :else        (let [~entry-sym read#] ~@body)))))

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

(defn write-refusal
  "The error text when ANSWER, what a store said to a write of the entry ID,
   means that nothing was written; nil when the write landed. WHAT names the
   part that was to change."
  [what id answer]
  (cond
    (nil? answer)
    "Entry not found"

    (contract/failure? answer)
    (str what " of " id " not changed; store said "
         (pr-str (:error answer)) " "
         (or (:message answer) (str/join "; " (:errors answer))))))

(m/=> write-refusal [:=> [:cat :string :any :any] [:maybe :string]])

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
