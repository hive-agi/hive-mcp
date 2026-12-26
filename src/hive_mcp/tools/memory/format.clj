(ns hive-mcp.tools.memory.format
  "JSON formatting utilities for memory entries."
  (:require [clojure.data.json :as json]
            [malli.core :as m]
            [hive-mcp.tools.memory.schema :as ms]
            [hive-mcp.resilience.swallow :as swallow]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- kanban-entry?
  "Kanban tag present on entry."
  [entry]
  (boolean (some #(= "kanban" %) (or (:tags entry) []))))

(defn- parse-kanban-content
  "Parse JSON-encoded kanban content into a keywordized map.
   Returns nil when content isn't a JSON string shaped as a kanban task.
   Tolerant: string/symbol task-type, malformed JSON, map passthrough."
  [content]
  (cond
    (and (map? content)
         (let [tt (or (:task-type content) (get content "task-type"))]
           (= "kanban" (some-> tt name))))
    content

    (and (string? content) (seq content) (= \{ (first content)))
    (swallow/attempt-ex (let [parsed (json/read-str content :key-fn keyword)
            tt    (or (:task-type parsed) (get parsed "task-type"))]
        (when (= "kanban" (some-> tt name))
          parsed)))

    :else nil))

(defn- surface-kanban-fields
  "For kanban-wrapped entries, promote :description / :title / :status / :priority
   from the encoded content payload onto the envelope so `memory get` callers
   don't need to parse :content themselves. Existing :content is preserved for
   backward compatibility."
  [entry]
  (if (kanban-entry? entry)
    (if-let [payload (parse-kanban-content (:content entry))]
      (cond-> entry
        (contains? payload :description) (assoc :description (:description payload))
        (contains? payload :title)       (assoc :title       (:title payload))
        (contains? payload :status)      (assoc :status      (:status payload))
        (contains? payload :priority)    (assoc :priority    (:priority payload)))
      entry)
    entry))

(defn entry->json-alist
  "Convert entry map to JSON-serializable format.
   Returns nil when entry is nil (defensive guard against silent {:tags []} output).
   For kanban-wrapped entries, surfaces :description/:title/:status/:priority
   on the envelope."
  [entry]
  (when entry
    (let [base (-> entry
                   (update :tags #(or % []))
                   (dissoc :document)
                   surface-kanban-fields)
          kg-outgoing (:kg-outgoing base)
          kg-incoming (:kg-incoming base)]
      (cond-> (dissoc base :kg-outgoing :kg-incoming)
        (seq kg-outgoing) (assoc :kg_outgoing_ids kg-outgoing)
        (seq kg-incoming) (assoc :kg_incoming_ids kg-incoming)))))

(def ^:private receipt-preview-len 60)

(defn- content-text
  "Content as the text whose length a receipt reports."
  [content]
  (cond
    (nil? content)    ""
    (string? content) content
    (map? content)    (json/write-str content)
    :else             (str content)))

(defn entry->receipt
  "Write receipt for a stored entry: identity, status and the metadata the
   write produced, with a short preview and the content length in place of
   the content itself. Returns nil when entry is nil."
  [entry]
  (when entry
    (let [text (content-text (:content entry))]
      (cond-> {:id      (:id entry)
               :status  "ok"
               :type    (:type entry)
               :tags    (or (:tags entry) [])
               :chars   (count text)
               :preview (if (> (count text) receipt-preview-len)
                          (str (subs text 0 receipt-preview-len) "…")
                          text)}
        (:content-hash entry) (assoc :content-hash (:content-hash entry))
        (:duration entry)     (assoc :duration (:duration entry))
        (:expires entry)      (assoc :expires (:expires entry))
        (:project-id entry)   (assoc :project-id (:project-id entry))))))

(defn- truncate-string
  "Truncate string to max-len, adding ellipsis if truncated."
  [s max-len]
  (if (> (count s) max-len)
    (str (subs s 0 (- max-len 3)) "...")
    s))

(defn- content->preview
  "Extract preview from entry content."
  [content max-len]
  (cond
    (string? content)
    (subs content 0 (min max-len (count content)))

    (map? content)
    (or (:description content)
        (:title content)
        (:name content)
        (subs (json/write-str content) 0 (min max-len (count (json/write-str content)))))

    :else
    (str content)))

(defn entry->metadata
  "Convert entry to metadata-only format (~10x fewer tokens than full entry)."
  ([entry]
   (entry->metadata entry 100))
  ([entry max-preview-len]
   (let [preview (content->preview (:content entry) max-preview-len)]
     {:id (:id entry)
      :type (:type entry)
      :preview (truncate-string (str preview) (- max-preview-len 3))
      :tags (or (:tags entry) [])
      :created (:created entry)})))

(defn entries->json
  "Convert collection of entries to JSON string."
  [entries]
  (json/write-str (mapv entry->json-alist entries)))

(defn entries->metadata-json
  "Convert collection of entries to metadata-only JSON string."
  [entries]
  (json/write-str (mapv entry->metadata entries)))

(m/=> entry->receipt [:=> [:cat ms/MaybeEntry] [:maybe ms/EntryReceipt]])

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> entry->json-alist [:=> [:cat ms/MaybeEntry] [:maybe [:map [:tags any?]]]])

(m/=> entry->metadata
      [:function
       [:=> [:cat [:maybe ms/Entry]] ms/EntryMetadata]
       [:=> [:cat [:maybe ms/Entry] ms/PreviewLen] ms/EntryMetadata]])

(m/=> entries->json [:=> [:cat [:maybe [:sequential ms/MaybeEntry]]] :string])
(m/=> entries->metadata-json [:=> [:cat [:maybe [:sequential ms/MaybeEntry]]] :string])
