(ns hive-mcp.tools.memory.card-boundary
  "Generic memory CRUD is not a kanban card writer while triple guards are on."
  (:require [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.kanban.transitions :as kt]
            [hive-mcp.tools.kanban.triple :as triple]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:dynamic *kanban-create?*
  "Bound only by the validated kanban create pipeline, never from tool args."
  false)

(defn card-entry?
  "Recognize a card by marker or content, including legacy and JSON rows."
  [entry]
  (let [tags (:tags entry)]
    (boolean (or (#{"kanban" :kanban} (:type entry))
                 (and (coll? tags) (some #{"kanban" :kanban} tags))
                 (pred/kanban-entry? {:content (kt/entry-content entry)})))))

(m/=> card-entry? [:=> [:cat :any] :boolean])

(defn refusal
  "Refusal text for a generic write that touches or creates a card."
  [& entries]
  (when (and (triple/enabled?) (some card-entry? entries))
    "Card-triple guards: write kanban cards through kanban create/update/retag, not generic memory tools."))

(m/=> refusal [:=> [:cat [:* :any]] [:maybe :string]])
