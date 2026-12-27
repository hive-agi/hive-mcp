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
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def board-limit
  "How many kanban entries one board scan reads. A scan that returns this many
   is TRUNCATED and its dependents list is not trusted (F5: fail closed)."
  5000)

(defn board-scan
  "The kanban entries one board read answers, or nil when the read failed."
  []
  (swallow/attempt (kanban-facade/query-entries :tags ["kanban"] :limit board-limit)))

(def ^:dynamic *board*
  "0-arg port: the kanban entries a reopened card's dependents are read from.
   nil when the read failed."
  board-scan)

(defn open-dependents
  "{:ids [id ...]} of the open cards on the board that require `task-id`, or
   {:error :scan-failed} when the board read failed and {:error :truncated}
   when it returned `board-limit` entries (the cut may hide a dependent), so a
   caller can fail closed (F5). `entries` is a board read (test seam); nil
   reads the live board."
  ([task-id] (open-dependents task-id (*board*)))
  ([task-id entries]
   (cond
     (nil? entries) {:error :scan-failed}
     (>= (count entries) board-limit) {:error :truncated}
     :else {:ids (decl/dependents task-id entries)})))

(defn reopened?
  "Did committed effect map `fx` move a card out of done?"
  [fx]
  (let [{:keys [from to]} (:kanban/track-movement fx)]
    (boolean (and from to (pred/done? from) (not (pred/done? to))))))

(defn- recheck!
  "Re-check one card's requirements. A RequiresHeld answer is a no-op, not a
   failure (F4): nothing is logged. Answers {:task-id :error}."
  [task-id]
  (let [res (swallow/attempt (events/dispatch-requires-check! {:task-id task-id}))]
    (when-not (r/ok? res)
      (log/warn "requires re-check of" task-id "did not commit:" (:error res) (:message res)))
    {:task-id task-id :error (:error res)}))

(defn after-commit!
  "Run the withdrawal triggers of committed `res` (a dispatch Result) on
   `task-id`; `requires-edited?` when the write edited the card's own
   :requires. Answers the re-checks run. Off, or a refused write: none. A
   dependents scan that fails or truncates is logged and checks nothing (the
   caller that must fail closed is the delete guard, not this)."
  [res task-id requires-edited?]
  (if (and (triple/enabled?) (r/ok? res))
    (let [scan (when (reopened? (:ok res)) (open-dependents task-id))]
      (when (:error scan)
        (log/warn "requires re-check of dependents of" task-id "skipped:" (:error scan)))
      (mapv recheck! (concat (when requires-edited? [task-id]) (:ids scan))))
    []))

(m/=> board-limit [:=> [:cat] :int])
(m/=> board-scan [:=> [:cat] [:maybe [:sequential :map]]])
(m/=> open-dependents [:function
                       [:=> [:cat :any] :map]
                       [:=> [:cat :any [:maybe [:sequential :map]]] :map]])
(m/=> reopened? [:=> [:cat :any] :boolean])
(m/=> after-commit! [:=> [:cat :any :any :boolean] [:vector :map]])
