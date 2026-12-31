(ns hive-mcp.tools.memory.analytics
  "Analytics handlers for memory feedback and usage tracking."
  (:require [hive-mcp.tools.memory.core :refer [settled-write with-entry-lock with-store write-refusal]]
            [hive-mcp.tools.memory.read-outcome :as read-outcome]
            [hive-mcp.tools.memory.scope :as scope]
            [hive-mcp.tools.memory.format :as fmt]
            [hive-mcp.tools.core :as tcore :refer [mcp-error mcp-json]]
            [hive-mcp.memory.temporal :as temporal]
            [hive-mcp.protocols.memory :as mem-proto]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-mcp.vectordb.resilience :refer [with-resilience]]
            [malli.core :as m]
            [hive-mcp.tools.memory.schema :as ms])
  (:import [java.time ZonedDateTime]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- xpoll-tag
  "Create a scope-transfer tag for a project-id."
  [project-id]
  (str "xpoll:project:" project-id))

(defn- has-xpoll-tag?
  "Check if entry already has scope-transfer tag for given project."
  [entry project-id]
  (let [tag (xpoll-tag project-id)]
    (some #(= % tag) (or (:tags entry) []))))

(defn- detect-cross-project-access
  "Return the accessing project-id if cross-project, nil otherwise."
  [entry accessing-project-id]
  (when (and accessing-project-id
             (not (str/blank? accessing-project-id))
             (not= accessing-project-id "global")
             (not= accessing-project-id (:project-id entry)))
    accessing-project-id))

(defn- on-read-entry
  "Answer (f entry) for the entry ID as STORE reads it, or the response that
   says it is absent or could not be read. A failed read is not an entry whose
   counters start at zero."
  [store id f]
  (let [entry (mem-proto/get-entry store id)
        cause (read-outcome/entry-read-failure entry)]
    (cond
      cause        (mcp-error (read-outcome/read-failure-message id cause))
      (nil? entry) (mcp-json {:error "Entry not found"})
      :else        (f entry))))

(defn- count-on-entry!
  "Read the entry ID under its lock, store (PLAN entry) on it and answer
   (RESPOND entry updates updated). A write the store did not confirm is an
   error, and RESPOND, which records the change, does not run."
  [id plan respond]
  (with-store
    (with-entry-lock id
      (with-resilience
        (let [store (mem-proto/get-store)]
          (on-read-entry
           store id
           (fn [entry]
             (let [updates (plan entry)
                   updated (settled-write store id updates
                                          (mem-proto/update-entry! store id updates))]
               (if-let [refused (write-refusal "Counters" id updated)]
                 (mcp-error refused)
                 (respond entry updates updated))))))))))

(defn- access-updates
  "What an access from CROSS-PROJECT-ID, nil for one from the entry's own
   project, changes on ENTRY. The tags are a vector, like those of every other
   update-entry! caller: a joined string reads back as a string, and the next
   access's (vec ...) splits it into characters."
  [entry cross-project-id]
  (cond-> {:access-count  (inc (or (:access-count entry) 0))
           :last-accessed (str (ZonedDateTime/now))}
    (and cross-project-id (not (has-xpoll-tag? entry cross-project-id)))
    (assoc :tags (conj (vec (:tags entry)) (xpoll-tag cross-project-id)))))

(defn handle-log-access
  "Log access to a memory entry, incrementing access-count and updating last-accessed."
  [{:keys [id directory]}]
  (log/info "mcp-memory-log-access:" id "directory:" directory)
  (let [accessing (delay (when directory (scope/get-current-project-id directory)))]
    (count-on-entry!
     id
     #(access-updates % (detect-cross-project-access % @accessing))
     (fn [entry updates updated]
       (let [cross-project-id (detect-cross-project-access entry @accessing)]
         (when (:tags updates)
           (log/info "Scope transfer detected: entry" id
                     "accessed from project" cross-project-id
                     "(origin:" (:project-id entry) ")"))
         ;; Temporal dual-write: record access pattern
         (temporal/record-mutation-silent!
          {:entry-id   id
           :op         :log-access
           :data       {:access-count (:access-count updates)
                        :cross-project cross-project-id}
           :project-id (or (:project-id entry) @accessing)})
         (mcp-json (merge (fmt/entry->json-alist updated)
                          (when cross-project-id
                            {:xpoll {:detected true
                                     :accessing_project cross-project-id
                                     :origin_project (:project-id entry)}}))))))))

(defn- feedback-updates
  "What the verdict FEEDBACK changes on ENTRY."
  [entry feedback]
  (case feedback
    "helpful"   {:helpful-count (inc (or (:helpful-count entry) 0))}
    "unhelpful" {:unhelpful-count (inc (or (:unhelpful-count entry) 0))}
    (throw (ex-info "Invalid feedback type" {:feedback feedback}))))

(defn handle-feedback
  "Submit helpfulness feedback for a memory entry."
  [{:keys [id feedback]}]
  (log/info "mcp-memory-feedback:" id feedback)
  (count-on-entry!
   id
   #(feedback-updates % feedback)
   (fn [entry updates updated]
     ;; Temporal dual-write: record feedback event
     (temporal/record-mutation-silent!
      {:entry-id       id
       :op             :feedback
       :data           {:feedback feedback
                        :new-helpful (:helpful-count updates)
                        :new-unhelpful (:unhelpful-count updates)}
       :previous-value {:helpful-count (or (:helpful-count entry) 0)
                        :unhelpful-count (or (:unhelpful-count entry) 0)}
       :project-id     (:project-id entry)})
     (mcp-json (fmt/entry->json-alist updated)))))

(defn handle-helpfulness-ratio
  "Get helpfulness ratio for a memory entry."
  [{:keys [id]}]
  (log/info "mcp-memory-helpfulness-ratio:" id)
  (with-store
    (with-resilience
      (on-read-entry
       (mem-proto/get-store) id
       (fn [entry]
         (let [helpful (or (:helpful-count entry) 0)
               unhelpful (or (:unhelpful-count entry) 0)
               total (+ helpful unhelpful)
               ratio (when (pos? total) (/ (double helpful) total))]
           (mcp-json {:ratio ratio
                      :helpful helpful
                      :unhelpful unhelpful})))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> handle-log-access [:=> [:cat ms/McpParams] tcore/McpResponse])

(m/=> handle-feedback
      [:=> [:cat (ms/params
                  [:map [:feedback {:optional true}
                         [:any {:gen/schema [:maybe [:enum "helpful" "unhelpful" "bogus"]]}]]])]

       tcore/McpResponse])

(m/=> handle-helpfulness-ratio [:=> [:cat ms/McpParams] tcore/McpResponse])
