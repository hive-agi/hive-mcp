(ns hive-mcp.channel.journal-core
  "Shared append-only journal mechanism: the append/read/compact I/O extracted
   from hive-mcp.channel.async-result-journal so wrap receipts reuse the same
   discipline without a 276-line clone.

   DESIGN DELTA 5 of 20261128022332-45c11773: shares the journal mechanism.
   The one seam between policy and I/O is compaction: the domain supplies the
   records to keep; journal-core owns only the write-then-rename dance."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; ---------------------------------------------------------------- path

(defn default-data-dir
  "The hive-mcp on-disk state root, beside async-result and the cartography
   sentinel path."
  []
  (str (System/getProperty "user.home")
       "/.config/hive-mcp/data"))

(m/=> default-data-dir [:=> [:cat] [:string {:min 1}]])

(def ^:dynamic *journal-path*
  "The journal file. Rebound by tests; there is one per coordinator process."
  nil)

(defn journal-path
  [default-subpath]
  (or *journal-path* (str (default-data-dir) "/" default-subpath)))

(m/=> journal-path [:=> [:cat :string] [:string {:min 1}]])

;; ---------------------------------------------------------------- status

(defonce ^:private degraded-by-path
  ;; Keyed by journal path, NOT one process-wide flag: a write failure in one
  ;; journal must not silently degrade a sibling journal still writing fine.
  ;; A single global flag made every `status` report whatever the LAST failing
  ;; append latched, whichever journal it belonged to. Durability that has
  ;; silently stopped working is worse than none, because the promise keeps
  ;; being made.
  (atom {}))

(defn- path-key
  "The identity of a journal for the degraded latch."
  [default-subpath]
  (str (journal-path default-subpath)))

(defn- degraded-reason
  [default-subpath]
  (get @degraded-by-path (path-key default-subpath)))

(defn status
  "What the journal at `default-subpath` is currently able to promise."
  [default-subpath]
  (let [f (io/file (journal-path default-subpath))]
    {:path (str f)
     :exists? (.exists f)
     :size-bytes (if (.exists f) (.length f) 0)
     :degraded (degraded-reason default-subpath)}))

(m/=> status
      [:=> [:cat :string]
       [:map
        [:path :string]
        [:exists? :boolean]
        [:size-bytes [:int {:min 0}]]
        [:degraded [:maybe :string]]]])

;; ---------------------------------------------------------------- write

(defn append!
  "Append one record. Returns true when it reached the file.

   NEVER throws. A journal failure must not break the call it is journalling:
   the write still belongs in the domain, and a caller that loses durability
   is better off than a caller that loses the write outright. The failure is
   logged once and latched into `status`, so it is visible rather than
   merely survived."
  [default-subpath record]
  (try
    (let [f (io/file (journal-path default-subpath))]
      (io/make-parents f)
      (spit f (str (pr-str record) "\n") :append true))
    (when (degraded-reason default-subpath)
      (log/info "journal-core: writes are working again" {:path (journal-path default-subpath)})
      (swap! degraded-by-path dissoc (path-key default-subpath)))
    true
    (catch Throwable t
      (let [k (path-key default-subpath)]
        (when-not (get @degraded-by-path k)
          (log/error t "journal-core: append failed; records are NO LONGER durable"
                     {:path (journal-path default-subpath)}))
        (swap! degraded-by-path assoc k (str (.getName (class t)) ": " (.getMessage t))))
      false)))

(m/=> append! [:=> [:cat :string :map] :boolean])

;; ---------------------------------------------------------------- read

(defn- parse-line
  "One journal line as a record, or nil when it cannot be read."
  [line]
  (try
    (let [r (edn/read-string line)]
      (when (and (map? r) (:op r)) r))
    (catch Throwable _ nil)))

(defn read-records
  "Every readable record in the journal, in order. Never throws.

   A trailing record the process died halfway through writing is dropped
   silently, because that is the normal shape of a journal after the very
   crash it exists to survive. A record dropped anywhere EARLIER is logged:
   mid-file corruption is not expected and means something else is wrong."
  [default-subpath]
  (let [f (io/file (journal-path default-subpath))]
    (if-not (.exists f)
      []
      (try
        (let [lines (->> (slurp f) str/split-lines (remove str/blank?))
              n (count lines)
              parsed (map-indexed (fn [idx line] [idx (parse-line line)]) lines)
              bad-early (seq (for [[idx r] parsed :when (and (nil? r) (< idx (dec n)))] idx))]
          (when bad-early
            (log/warn "journal-core: unreadable record(s) mid-file"
                      {:lines bad-early :total n}))
          (vec (keep second parsed)))
        (catch Throwable t
          (log/error t "journal-core: unreadable; replay will restore nothing")
          [])))))

(m/=> read-records [:=> [:cat :string] [:vector :map]])

;; ---------------------------------------------------------------- compact

(defn compact-impl!
  "Rewrite the journal at `default-subpath` so it carries only `records-to-keep`.
   Written to a sibling and renamed, so a crash mid-compaction leaves either
   the old journal or the new one and never a half-written one.

   Writes NOTHING when `records-to-keep` is empty and no journal already
   exists, so a domain that never writes anything never creates the file.

   Returns the number of records written, or nil when compaction failed."
  [default-subpath records-to-keep]
  (try
    (let [f (io/file (journal-path default-subpath))]
      (if (and (empty? records-to-keep) (not (.exists f)))
        0
        (let [tmp (io/file (str (journal-path default-subpath) ".compacting"))]
          (io/make-parents tmp)
          (spit tmp (str/join (map #(str (pr-str %) "\n") records-to-keep)))
          (.renameTo tmp f)
          (count records-to-keep))))
    (catch Throwable t
      (log/error t "journal-core: compaction failed; the journal keeps growing"
                 {:path (journal-path default-subpath)})
      nil)))

(m/=> compact-impl! [:=> [:cat :string [:sequential :map]] [:maybe [:int {:min 0}]]])

;; ---------------------------------------------------------------- test seams

(def ^:dynamic *read-records*
  "Boundary: read every record from the journal. Rebound by tests to inject
   synthetic records without touching the filesystem."
  nil)

(defn read-records-seamed
  "Delegates to `*read-records*` when bound, else the real `read-records`."
  [default-subpath]
  (if *read-records*
    (*read-records* default-subpath)
    (read-records default-subpath)))

(def ^:dynamic *append!*
  "Boundary: append one record. Rebound by tests to simulate a degraded
   journal without writing to a broken path."
  nil)

(defn append-seamed!
  "Delegates to `*append!*` when bound, else the real `append!`."
  [default-subpath record]
  (if *append!*
    (*append!* default-subpath record)
    (append! default-subpath record)))
