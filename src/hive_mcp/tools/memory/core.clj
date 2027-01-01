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

(defn- shows-write?
  "True when ENTRY, a fresh read, carries every field of UPDATES. Stores do not
   keep a field as sent: tags compare as sets, a duration reads back as a
   keyword or a string, no expiry equals a blank one, and a store without a
   column for the time of the last access reads none."
  [entry updates]
  (every? (fn [[k v]]
            (let [now (get entry k)]
              (case k
                :tags          (= (set v) (set now))
                :duration      (= (some-> v name) (some-> now name))
                :expires       (= (str v) (str now))
                :last-accessed (or (nil? now) (= v now))
                (= v now))))
          updates))

(defn settled-write
  "ANSWER, what STORE said to a write of UPDATES on the entry ID. When that is
   a failure the entry is read once more, and the answer is that entry if it
   shows every update: a write that timed out can still have landed."
  [store id updates answer]
  (or (when (contract/failure? answer)
        (let [now (try (mem-proto/get-entry store id) (catch Exception _ nil))]
          (when (and (contract/entry? now) (shows-write? now updates))
            now)))
      answer))

(m/=> settled-write [:=> [:cat :any :any :map :any] :any])

(defn write-refusal
  "The error text when ANSWER, what a store said to a write of the entry ID,
   does not confirm the write; nil when it does. The text never claims that
   nothing was written: a store that timed out may still save the change.
   WHAT names the part that was to change."
  [what id answer]
  (cond
    (nil? answer)
    "Entry not found"

    (contract/failure? answer)
    (let [{:keys [error message errors detail]} answer
          reason (or message (:message detail) (not-empty (str/join "; " errors)))]
      (str what " of " id " not confirmed; store said "
           (str/join ": " (remove nil? [(some-> error pr-str) reason]))))))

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
