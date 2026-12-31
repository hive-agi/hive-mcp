(ns hive-mcp.crystal.ownership
  "Whose a recorded row is, for a wrap that may only summarize its own work.

   Several sessions work in one project at the same time, so the project alone
   does not say whose a memory or a KG edge is. A wrap passes its LINEAGE (its
   own agent id and those of its lings) and keeps the rows whose author is in
   it. A row of another author is left where it is for that author's own wrap,
   and a row without an author is never guessed into a named session. Pure."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-mcp.context.request :as ctx]
            [malli.core :as m]
            [hive-mcp.channel.lineage :as lineage]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def Spans
  "Agent id -> the `lineage/Span`s in which it was one session's."
  [:map-of :string [:vector lineage/Span]])

(def Claim
  "What one wrap may count: its Spans, all closed by :now, the epoch ms in which
   it began. What is written later is left for the next wrap."
  [:map [:spans Spans] [:now [:int {:min 0}]]])

(def Lineage
  "The agent ids one wrap speaks for: a set, or the Spans of each id, which tell
   the rows of a name that two sessions used apart by when they were written, or
   the Claim one wrap has on them."
  [:or [:set :string] Spans Claim])

(def CreatedRow
  "What ownership reads of a created-memory entry."
  [:map
   [:project-id {:optional true} [:maybe :string]]
   [:agent-id {:optional true} [:maybe :string]]
   [:timestamp {:optional true} :any]])

(def EdgeRow
  "What ownership reads of a KG edge."
  [:map
   [:kg-edge/created-by {:optional true} [:maybe :string]]
   [:kg-edge/created-at {:optional true} :any]])

(def ^:private author-prefixes
  "The labels a writer puts before the agent id in :kg-edge/created-by."
  ["agent:" "plan_to_kanban:"])

(def ^:private anonymous
  "The authors that name no single session: none at all, or the bare role every
   coordinator shares."
  #{nil "" ctx/coordinator-role})

(def ^:private colonless-offset
  "The ISO-8601 variant with an offset like -0300, which kanban cards carry and
   the parsers of java.time refuse."
  (java.time.format.DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ss[.SSS]Z"))

(defn- epoch-ms
  "T in epoch ms, when it is that already, a date, or an ISO-8601 time with an
   offset or a zone; else nil."
  [t]
  (cond
    (int? t)    t
    (inst? t)   (inst-ms t)
    (string? t) (or (rescue nil (inst-ms (.toInstant (java.time.ZonedDateTime/parse t))))
                    (rescue nil (inst-ms (.toInstant (java.time.OffsetDateTime/parse t colonless-offset)))))))

(defn- within?
  "Whether AT, in epoch ms, falls in the Span. A row that does not say when it
   was written counts as written now."
  [at [from until]]
  (if at
    (and (<= from at) (or (nil? until) (< at until)))
    (nil? until)))

(defn- by-agent
  "The ids of LINEAGE: its set, or its map from id to Spans."
  [lineage]
  (if (set? lineage) lineage (:spans lineage lineage)))

(defn names?
  "True when AUTHOR, writing AT the given time, was an agent of LINEAGE. A row
   without an author is nobody's. Under a Claim a row that does not say when it
   was written counts as written just before the wrap began."
  ([lineage author] (names? lineage author nil))
  ([lineage author at]
   (let [ids (by-agent lineage)]
     (if (set? ids)
       (contains? ids author)
       (let [at (or (epoch-ms at) (some-> (:now lineage) dec))]
         (boolean (some (partial within? at) (get ids author))))))))

(m/=> names? [:function
              [:=> [:cat Lineage [:maybe :string]] :boolean]
              [:=> [:cat Lineage [:maybe :string] :any] :boolean]])

(defn owns?
  "True when a row by AUTHOR, written AT the given time, belongs to the wrap of
   LINEAGE (`names?`). An empty lineage is a caller with no identity of its own:
   it owns the anonymous rows, which no named session claims, and no row of a
   named one."
  ([lineage author] (owns? lineage author nil))
  ([lineage author at]
   (if (empty? (by-agent lineage))
     (contains? anonymous author)
     (names? lineage author at))))

(m/=> owns? [:function
             [:=> [:cat Lineage [:maybe :string]] :boolean]
             [:=> [:cat Lineage [:maybe :string] :any] :boolean]])

(defn created-by-lineage?
  "True when ENTRY was written in PROJECT-ID by an agent of LINEAGE."
  [lineage project-id entry]
  (boolean (and project-id
                (= project-id (:project-id entry))
                (owns? lineage (:agent-id entry) (:timestamp entry)))))

(m/=> created-by-lineage? [:=> [:cat Lineage [:maybe :string] CreatedRow] :boolean])

(defn split-created
  "ENTRIES as [mine others]: those `created-by-lineage?`, and the rest, both in
   their recorded order. `others` stays in the buffer for the sessions that own
   it."
  [entries project-id lineage]
  (let [mine? (partial created-by-lineage? lineage project-id)]
    [(filterv mine? entries) (into [] (remove mine?) entries)]))

(m/=> split-created [:=> [:cat [:sequential CreatedRow] [:maybe :string] Lineage]
                     [:tuple [:vector CreatedRow] [:vector CreatedRow]]])

(defn edge-author
  "The agent id behind EDGE's :kg-edge/created-by, or the label itself when it
   names no agent (a system writer such as \"system:batch-recall\"). nil when
   the edge does not say."
  [edge]
  (when-let [label (:kg-edge/created-by edge)]
    (or (some #(when (str/starts-with? label %) (subs label (count %)))
              author-prefixes)
        label)))

(m/=> edge-author [:=> [:cat EdgeRow] [:maybe :string]])

(defn own-edges
  "The EDGES an agent of LINEAGE wrote, in the order given."
  [edges lineage]
  (filterv #(owns? lineage (edge-author %) (:kg-edge/created-at %)) edges))

(m/=> own-edges [:=> [:cat [:sequential EdgeRow] Lineage] [:vector EdgeRow]])
