(ns hive-mcp.tools.memory.review
  "Human review queue for write-gated memory types.

   A write requesting a gated type (see type-registry :gate) is parked as the
   gate's queue type and tagged pending. This namespace is the ONLY authority
   that resolves such an entry: approve lands the originally requested type,
   reject lands a different one. Both strip the pending residue, so a resolved
   entry never looks queued again.

   Resolution delegates to the ordinary edit path with the gate bypassed, so
   there is exactly one implementation of 'update an entry in place' and the
   entry id — hence every KG edge keyed by it — survives untouched."
  (:require [cheshire.core :as json]
            [hive-mcp.tools.memory.crud.edit :as edit]
            [hive-mcp.tools.memory.crud.query :as query]
            [hive-mcp.tools.memory.core :refer [with-entry]]
            [hive-mcp.tools.core :as tcore :refer [mcp-error mcp-json]]
            [hive-mcp.memory.type-registry :as type-registry]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-mcp.tools.memory.schema :as ms]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:const default-reject-type
  "Type a rejected candidate lands as when the reviewer names none. `:principle`
   because a rejected axiom is nearly always a design heuristic that failed the
   inviolability half of the test, not something to discard."
  "principle")

(defn queue-types
  "Type strings that hold entries awaiting review — every gate's :queue-as."
  []
  (into #{}
        (keep #(some-> (get-in % [:gate :queue-as]) type-registry/sanitize-type))
        (vals (type-registry/registry))))

(def ^:dynamic *queue-types-port*
  "Registry boundary for review listing; bind a gate set in isolated tests.
   Holds the VAR, so a redefinition of queue-types is seen."
  #'queue-types)

(defn group-queues
  "Promote query results into a queue-type keyed map, preserving empty queues.
   Input is a sequence of [queue-type metadata-entries] pairs."
  [results]
  (into (sorted-map) (map (fn [[queue-type entries]] [queue-type (vec entries)])) results))

(def ^:dynamic *query-port*
  "Query boundary for review listing; bind a recording query in tests. Holds
   the VAR, so a reload of the query namespace is seen without rebinding."
  #'query/handle-query)

(defn- verdict-tags
  "Audit tags stamped on a resolved entry. `requested` is the gated type the
   entry originally asked for; nil when the entry carried no marker."
  [verdict requested resolved-type]
  (cond-> [(str "axiom-review:" (name verdict))
           (str "reviewed-as:" resolved-type)]
    requested (conj (str "review-requested:" requested))))

(defn- resolve-entry!
  "Land `entry` on `new-type`, stripping queue residue and stamping the verdict.
   Runs the edit with the write gate bypassed; this is the authority.

   On approve the entry also takes the landed type's registry duration (an
   :axiom is :permanent), passed EXPLICITLY. A candidate parked before the add
   path read the registry carries `long` (90 days), and an approved axiom must
   not expire out of catchup (card 20261102185846-041d31e2). Reject passes no
   duration, so the candidate's own duration is preserved."
  [entry id new-type verdict reason]
  (let [requested (type-registry/requested-type-of (:tags entry))
        tags      (->> (verdict-tags verdict requested new-type)
                       (into (type-registry/strip-queue-tags (:tags entry)))
                       distinct
                       vec)
        duration  (when (= :approve verdict)
                    (type-registry/default-duration new-type))]
    (log/info "memory review:" id (name verdict) "->" new-type
              (when duration (str "duration:" duration))
              (when reason (str "reason:" reason)))
    (binding [type-registry/*gate-bypass?* true]
      ;; Synchronous on this thread, so the binding is in scope for the seam.
      (edit/handle-edit (cond-> {:id     id
                                 :type   new-type
                                 :tags   tags
                                 :reason (or reason
                                             (str "axiom review: " (name verdict)
                                                  " -> " new-type))}
                          duration (assoc :duration duration))))))

(defn- pending-entry?
  "True when `entry` is actually parked awaiting review. Guards against
   resolving an entry that was never queued."
  [entry]
  (contains? (queue-types) (type-registry/sanitize-type (:type entry))))

(defn handle-review
  "Resolve — or list — the human review queues for write-gated types.

   Params:
     :id       — entry to resolve. Omit to LIST every gate's pending queue,
                 grouped by queue type (including empty queues).
     :type     — optional queue type to list alone (ignored on resolve).
     :verdict  — \"approve\" | \"reject\" (required with :id)
     :as       — type a rejected entry lands as (default: principle).
                 Ignored on approve, which lands the requested type.
     :reason   — optional, logged for audit.
     :scope / :directory / :limit — passed through when listing; limit per queue.

   Approve lands the type the entry originally requested (recorded in its
   requested-type tag); if that marker is missing it falls back to `:as`, then
   to axiom. Reject lands `:as`. Both strip the pending tags."
  [{:keys [id verdict as reason type] :as params}]
  (cond
    ;; --- list mode ---
    (or (nil? id) (str/blank? (str id)))
    (let [queues (*queue-types-port*)
          selected (when (some? type) (type-registry/sanitize-type type))]
      (if (and (some? type) (not (contains? queues selected)))
        (mcp-error (str "Unknown review queue type: " (pr-str type)
                        ". Available queues: " (pr-str (vec (sort queues)))))
        (let [opts (merge {:limit 25 :scope "all" :verbosity "metadata"}
                          (select-keys params [:scope :directory :limit :include_descendants]))
              results (for [queue-type (if selected [selected] (sort queues))]
                        (let [response (*query-port* (assoc opts :type queue-type))]
                          [queue-type response]))
              failure (some (fn [[_ response]] (when (:isError response) response)) results)]
          (if failure
            failure
            (mcp-json (group-queues
                       (map (fn [[queue-type response]]
                              [queue-type (json/parse-string (:text response) true)])
                            results)))))))

    (not (#{"approve" "reject"} (some-> verdict str/lower-case str/trim)))
    (mcp-error (str "verdict must be \"approve\" or \"reject\" (got "
                    (pr-str verdict) "). Omit :id to list the pending queue."))

    :else
    (with-entry [entry id]
      (let [v (keyword (str/lower-case (str/trim verdict)))]
        (cond
          (not (pending-entry? entry))
          (mcp-error (str "Entry " id " is not awaiting review (type "
                          (pr-str (:type entry)) "). Only entries parked in a "
                          "review queue " (pr-str (vec (sort (queue-types))))
                          " can be reviewed."))

          (= :approve v)
          (let [requested (or (type-registry/requested-type-of (:tags entry))
                              (some-> as type-registry/sanitize-type)
                              "axiom")]
            (resolve-entry! entry id requested v reason))

          :else
          (let [target (or (some-> as type-registry/sanitize-type)
                           default-reject-type)]
            (if-not (type-registry/valid-type? target)
              (mcp-error (str "Invalid target type for reject: " (pr-str as)))
              (resolve-entry! entry id target v reason))))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> queue-types [:=> [:cat] [:set :string]])

(m/=> group-queues
      [:=> [:cat [:sequential [:tuple :string [:sequential any?]]]] ms/QueueGroups])

(m/=> handle-review
      [:=> [:cat [:map
                  [:id {:optional true} [:any {:gen/schema [:maybe [:enum "e1" "" "nope"]]}]]
                  [:verdict {:optional true} [:any {:gen/schema [:maybe [:enum "approve" "reject" "x"]]}]]
                  [:as {:optional true} [:maybe :string]]
                  [:type {:optional true} [:any {:gen/schema [:maybe [:enum "axiom-candidate" "nope"]]}]]
                  [:reason {:optional true} [:maybe :string]]]]
       ;; A failed *query-port* response is passed through as the port gave it.
       [:or tcore/McpResponse [:map [:isError [:= true]] [:text [:maybe :string]]]]])

