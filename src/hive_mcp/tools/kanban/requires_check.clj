(ns hive-mcp.tools.kanban.requires-check
  "Who triggers the Q2 withdrawal (review nit N3, ruling 20261219140226-1a2c6438
   item 7b): a committed write that can make another card's requirement stop
   holding re-checks the cards it touches through
   `events/dispatch-requires-check!`, which strips the claim and moves a held
   or doing card to todo in one commit.

   Triggers, with the guards on only:
     - a card leaves done (reopened): every open card that requires it;
     - a card's own :requires is edited: that card.
   Each re-check is its own commit after the triggering one; a failed
   re-check is logged and never undoes the triggering write."
  (:require [hive-dsl.result :as r]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.kanban.triple-decl :as decl]
            [hive-mcp.vectordb.kanban-facade :as kanban-facade]
            [malli.core :as m]
            [taoensso.timbre :as log]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:dynamic *board*
  "0-arg port: the kanban entries a reopened card's dependents are read from."
  (fn [] (or (swallow/attempt (kanban-facade/query-entries :tags ["kanban"] :limit 5000)) [])))

(defn open-dependents
  "Ids of the open cards on the board that require `task-id`."
  [task-id]
  (decl/dependents task-id (*board*)))

(defn reopened?
  "Did committed effect map `fx` move a card out of done?"
  [fx]
  (let [{:keys [from to]} (:kanban/track-movement fx)]
    (boolean (and from to (pred/done? from) (not (pred/done? to))))))

(defn- recheck! [task-id]
  (let [res (swallow/attempt (events/dispatch-requires-check! {:task-id task-id}))]
    (when-not (r/ok? res)
      (log/warn "requires re-check of" task-id "did not commit:" (:error res) (:message res)))
    {:task-id task-id :error (:error res)}))

(defn after-commit!
  "Run the withdrawal triggers of committed `res` (a dispatch Result) on
   `task-id`; `requires-edited?` when the write edited the card's own
   :requires. Answers the re-checks run. Off, or a refused write: none."
  [res task-id requires-edited?]
  (if (and (triple/enabled?) (r/ok? res))
    (mapv recheck! (concat (when requires-edited? [task-id])
                           (when (reopened? (:ok res)) (open-dependents task-id))))
    []))

(m/=> open-dependents [:=> [:cat :any] [:vector :any]])
(m/=> reopened? [:=> [:cat :any] :boolean])
(m/=> after-commit! [:=> [:cat :any :any :boolean] [:vector :map]])
