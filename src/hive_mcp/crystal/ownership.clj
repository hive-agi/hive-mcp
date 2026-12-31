(ns hive-mcp.crystal.ownership
  "Whose a recorded row is, for a wrap that may only summarize its own work.

   Several sessions work in one project at the same time, so the project alone
   does not say whose a memory or a KG edge is. A wrap passes its LINEAGE (its
   own agent id and those of its lings) and keeps the rows whose author is in
   it. A row of another author is left where it is for that author's own wrap,
   and a row without an author is never guessed into a named session. Pure."
  (:require [clojure.string :as str]
            [hive-mcp.context.request :as ctx]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def Lineage
  "The agent ids one wrap speaks for."
  [:set :string])

(def CreatedRow
  "What ownership reads of a created-memory entry."
  [:map
   [:project-id {:optional true} [:maybe :string]]
   [:agent-id {:optional true} [:maybe :string]]])

(def EdgeRow
  "What ownership reads of a KG edge."
  [:map [:kg-edge/created-by {:optional true} [:maybe :string]]])

(def ^:private author-prefixes
  "The labels a writer puts before the agent id in :kg-edge/created-by."
  ["agent:" "plan_to_kanban:"])

(def ^:private anonymous
  "The authors that name no single session: none at all, or the bare role every
   coordinator shares."
  #{nil "" ctx/coordinator-role})

(defn owns?
  "True when a row by AUTHOR belongs to the wrap of LINEAGE. An empty lineage is
   a caller with no identity of its own: it owns the anonymous rows, which no
   named session claims, and no row of a named one."
  [lineage author]
  (contains? (if (empty? lineage) anonymous lineage) author))

(m/=> owns? [:=> [:cat Lineage [:maybe :string]] :boolean])

(defn created-by-lineage?
  "True when ENTRY was written in PROJECT-ID by an agent of LINEAGE."
  [lineage project-id entry]
  (boolean (and project-id
                (= project-id (:project-id entry))
                (owns? lineage (:agent-id entry)))))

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
  (filterv #(owns? lineage (edge-author %)) edges))

(m/=> own-edges [:=> [:cat [:sequential EdgeRow] Lineage] [:vector EdgeRow]])
