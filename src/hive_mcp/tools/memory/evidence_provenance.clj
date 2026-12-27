(ns hive-mcp.tools.memory.evidence-provenance
  "Server-issued provenance for the run spine. The signed record
   (hive-mcp.tools.kanban.evidence-seal) is stored in a tag because the common
   memory store projection preserves tags, not new top-level fields. Ordinary
   agent attribution tags are not authentication."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-mcp.context.request :as request]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.tools.kanban.evidence-seal :as seal]
            [hive-mcp.tools.kanban.triple-attest :as attest]
            [malli.core :as m])
  (:import [java.io PushbackReader StringReader]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private prefix "hive-evidence-writer:v1:")

(defn- evidence-tag? [tag]
  (and (string? tag) (some #(str/starts-with? tag %) ["check:" "sha:" "stamp:"])))

(defn- canonical
  "A decoded JSON value as ordered data, the same whether its keys came back
   as strings or as keywords."
  [x]
  (cond
    (map? x)        [:map (into (sorted-map)
                                (map (fn [[k v]] [(if (keyword? k) (subs (str k) 1) (str k)) (canonical v)]))
                                x)]
    (sequential? x) (into [:list] (map canonical) x)
    :else           x))

(defn- parse-json
  "[value] of text that is exactly one JSON object or array, else nil."
  [text]
  (when (some #(str/starts-with? (str/triml text) %) ["{" "["])
    (swallow/attempt-ex
     (let [reader (PushbackReader. (StringReader. text) 64)
           value  (json/read reader)]
       (when (str/blank? (slurp reader)) [value])))))

(defn- signed-content
  "The content as it is signed: text as it is, a JSON object or array by its
   value, since a store may answer it decoded. nil for anything else."
  [content]
  (cond
    (string? content) (if-let [[v] (parse-json content)] [:json (canonical v)] [:text content])
    (coll? content)   [:json (canonical content)]
    :else             nil))

(defn- binding-data [{:keys [id project-id content tags]}]
  ;; Sign the stored content itself, not caller/import-supplied hash metadata.
  (let [evidence (into (sorted-set) (filter evidence-tag?) tags)
        named?   (fn [p] (some #(and (str/starts-with? % p) (not (str/blank? (subs % (count p)))))
                               evidence))
        content  (signed-content content)]
    (when (and (string? id) (not (str/blank? id)) content (named? "check:") (named? "sha:"))
      [id (or project-id "") content (vec evidence)])))

(defn strip-records
  "Do not accept caller-supplied writer records on new adds or imports."
  [tags]
  (remove #(and (string? %) (str/starts-with? % prefix)) tags))

(m/=> strip-records [:=> [:cat [:maybe [:sequential :any]]] [:sequential :any]])

(defn sign
  "The tag that records writer-record `record` on evidence `entry`, or nil
   when the entry is no evidence. The signature covers the id, project,
   content, every check, sha and stamp tag, and the record with its lineage."
  [entry record]
  (when-let [basis (binding-data entry)]
    (some->> (seal/seal seal/memory-domain basis record) (str prefix))))

(m/=> sign [:=> [:cat [:maybe :map] :map] [:maybe :string]])

(defn mint-tag
  "The record tag of a new evidence entry, written by the verified caller of
   the request in flight. nil when that writer is unattributable."
  [entry]
  (when-let [record (when (binding-data entry)
                      (attest/writer-record (request/current-verified-caller-id)))]
    (sign entry record)))

(m/=> mint-tag [:=> [:cat [:maybe :map]] [:maybe :string]])

(defn verified-writer
  "The writer record of `entry` if its signature and the entry's current id,
   project, content and evidence tags all agree. A missing, second or
   malformed record answers nil."
  [entry]
  (when-let [basis (binding-data entry)]
    (let [[tag & others] (filter #(and (string? %) (str/starts-with? % prefix)) (:tags entry))]
      (when (and tag (empty? others))
        (let [record (seal/unseal seal/memory-domain basis (subs tag (count prefix)))]
          (when (string? (:writer record)) record))))))

(m/=> verified-writer [:=> [:cat [:maybe :map]] [:maybe :map]])
