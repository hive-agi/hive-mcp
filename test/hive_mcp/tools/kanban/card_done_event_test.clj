(ns hive-mcp.tools.kanban.card-done-event-test
  "A move into done publishes hive.v1.kanban.card-done {:task-id :project-id}
   on the event backbone (hive-spi.kanban/card-done-subject), so a worktree
   component (hive-git, card 20261207132400-2f38aa6b) learns that a card ended
   without requiring hive-mcp. Only a TRANSITION into done publishes: a
   done -> done re-commit and any other move do not, and a bus that fails
   never fails the move."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-mcp.protocols.event-backbone :as eb]
            [hive-mcp.protocols.memory :as proto]
            [hive-mcp.tools.kanban.effects :as keffects]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.update :as update]
            [hive-spi.kanban :as spi-kanban]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private tid "20261207000000-c6c6c6c6")

(defn- card [status]
  {:id      tid
   :tags    ["kanban" status "priority-medium" "scope:project:hive"]
   :content {:task-type "kanban" :title "c6" :status status :priority "medium"}})

(defn- move-fx [status new-status]
  (events/move-fx {:kanban/entry (card status) :kanban/project-id "hive"}
                  [:kanban/move {:task-id tid :new-status new-status}]))

;; ---------------------------------------------------------------------------
;; Pure handler: the effect is in the map exactly for a transition into done
;; ---------------------------------------------------------------------------

(deftest a-transition-into-done-carries-the-card-done-effect
  (doseq [from ["todo" "doing" "review"]]
    (let [fx (move-fx from "done")]
      (is (= {:task-id tid :project-id "hive"} (:kanban/card-done fx))
          (str from " -> done names the task and its project"))
      (is (m/validate spi-kanban/CardDone (:kanban/card-done fx))
          "the payload conforms to the contract's CardDone"))))

(deftest no-card-done-effect-without-a-transition-into-done
  (doseq [[from to] [["todo" "doing"] ["doing" "review"] ["review" "todo"]
                     ["done" "todo"] ["done" "done"]]]
    (is (not (contains? (move-fx from to) :kanban/card-done))
        (str from " -> " to " is not a card ending"))))

(deftest the-payload-keeps-a-named-project-id
  ;; review 20261207231541-2fb95b52 N4: a keyword or symbol project id was
  ;; dropped without a word
  (is (= {:task-id tid :project-id "hive"} (keffects/card-done-payload {:task-id tid :project-id :hive})))
  (is (= {:task-id tid :project-id "hive"} (keffects/card-done-payload {:task-id tid :project-id 'hive})))
  (is (= {:task-id tid :project-id "hive"} (keffects/card-done-payload {:task-id tid :project-id "hive"})))
  (is (= {:task-id tid :project-id nil} (keffects/card-done-payload {:task-id tid :project-id 42}))
      "a value that names no project is left out, the event still goes")
  (is (nil? (keffects/card-done-payload {:task-id " " :project-id "hive"})) "no task, no event"))

(deftest update-into-done-keeps-the-card-done-effect
  (let [fx (update/update-fx {:kanban/entry (card "review") :kanban/project-id "hive"}
                             [:kanban/update {:task-id tid :new-status "done"
                                              :description "closing"}])]
    (is (= {:task-id tid :project-id "hive"} (:kanban/card-done fx)))))

;; ---------------------------------------------------------------------------
;; Boundary: the dispatch publishes on the contract's subject
;; ---------------------------------------------------------------------------

(defn- recording-backbone [sent]
  (reify eb/IEventBackbone
    (backbone-id [_] :recording)
    (connected? [_] true)
    (publish! [_ subject payload] (swap! sent conj [subject payload]) nil)
    (subscribe! [_ _ _] nil)
    (unsubscribe! [_ _] nil)))

(def ^:private throwing-backbone
  (reify eb/IEventBackbone
    (backbone-id [_] :boom)
    (connected? [_] true)
    (publish! [_ _ _] (throw (ex-info "bus down" {})))
    (subscribe! [_ _ _] nil)
    (unsubscribe! [_ _] nil)))

(defn- memory-store [entries]
  (reify proto/IMemoryStore
    (connect! [_ _] true) (disconnect! [_] nil) (connected? [_] true)
    (health-check [_] {:healthy? true}) (add-entry! [_ entry] (:id entry))
    (get-entry [_ id] (get @entries id))
    (update-entry! [_ id updates]
      (when (contains? @entries id)
        (swap! entries update id merge updates)
        id))
    (delete-entry! [_ id] (swap! entries dissoc id) true)
    (query-entries [_ _] [])
    (search-similar [_ _ _] []) (supports-semantic-search? [_] false)
    (cleanup-expired! [_] nil) (entries-expiring-soon [_ _ _] [])
    (find-duplicate [_ _ _ _] nil) (store-status [_] {}) (reset-store! [_] nil)))

(defn- with-world*
  "Run (f sent entries) with an in-memory store holding the card at `status`
   and `backbone-fn` (given the `sent` atom) installed as the backbone."
  [status backbone-fn f]
  (let [sent     (atom [])
        entries  (atom {tid (card status)})
        previous (proto/registered-stores)
        had-bb?  (eb/backbone-set?)
        old-bb   (eb/get-backbone)]
    (try
      (proto/register-store! :default (memory-store entries))
      (eb/set-backbone! (backbone-fn sent))
      (f sent entries)
      (finally
        (if had-bb? (eb/set-backbone! old-bb) (eb/clear-backbone!))
        (proto/unregister-store! :default)
        (when-let [old (get previous :default)] (proto/register-store! :default old))))))

(defn- card-done-sends [sent]
  (filterv #(= spi-kanban/card-done-subject (first %)) @sent))

(deftest a-move-to-done-publishes-card-done
  (with-world* "review" recording-backbone
    (fn [sent entries]
      (is (r/ok? (events/dispatch-move! {:task-id tid :new-status "done"})))
      (is (= "done" (get-in @entries [tid :content :status])) "the move committed")
      (let [sends (card-done-sends sent)]
        (is (= 1 (count sends)) "exactly one card-done per ending")
        (is (= "hive.v1.kanban.card-done" (ffirst sends)))
        (is (= tid (:task-id (second (first sends)))))
        (is (= "hive" (:project-id (second (first sends)))))))))

(deftest a-move-elsewhere-publishes-nothing
  (with-world* "todo" recording-backbone
    (fn [sent _]
      (is (r/ok? (events/dispatch-move! {:task-id tid :new-status "inreview"})))
      (is (empty? (card-done-sends sent))))))

(deftest a-done-card-moved-to-done-again-publishes-nothing
  (with-world* "done" recording-backbone
    (fn [sent _]
      (is (r/ok? (events/dispatch-move! {:task-id tid :new-status "done"})))
      (is (empty? (card-done-sends sent)) "done -> done is not a second ending"))))

;; Review 20261207160614-7aadb009 B3: the event follows the COMMIT. A store
;; that refuses the write, or throws, ends no card.

(defn- failing-store [entries update-answer]
  (reify proto/IMemoryStore
    (connect! [_ _] true) (disconnect! [_] nil) (connected? [_] true)
    (health-check [_] {:healthy? true}) (add-entry! [_ entry] (:id entry))
    (get-entry [_ id] (get @entries id))
    (update-entry! [_ _ _] (update-answer))
    (delete-entry! [_ id] (swap! entries dissoc id) true)
    (query-entries [_ _] []) (search-similar [_ _ _] []) (supports-semantic-search? [_] false)
    (cleanup-expired! [_] nil) (entries-expiring-soon [_ _ _] [])
    (find-duplicate [_ _ _ _] nil) (store-status [_] {}) (reset-store! [_] nil)))

(defn- run-failed-move [update-answer]
  (let [sent     (atom [])
        entries  (atom {tid (card "review")})
        previous (proto/registered-stores)
        had-bb?  (eb/backbone-set?)
        old-bb   (eb/get-backbone)]
    (try
      (proto/register-store! :default (failing-store entries update-answer))
      (eb/set-backbone! (recording-backbone sent))
      [(events/dispatch-move! {:task-id tid :new-status "done"}) (card-done-sends sent)]
      (finally
        (if had-bb? (eb/set-backbone! old-bb) (eb/clear-backbone!))
        (proto/unregister-store! :default)
        (when-let [old (get previous :default)] (proto/register-store! :default old))))))

(deftest a-rejected-commit-publishes-no-card-done
  (let [[res sends] (run-failed-move (constantly nil))]
    (is (not (r/ok? res)) "the store refused the commit")
    (is (empty? sends) "no card ended")))

(deftest a-throwing-commit-publishes-no-card-done
  (let [[res sends] (run-failed-move #(throw (ex-info "store down" {})))]
    (is (not (r/ok? res)) "the commit threw")
    (is (empty? sends) "no card ended")))

(deftest the-update-path-publishes-after-its-commit
  (with-world* "review" recording-backbone
    (fn [sent _]
      (is (r/ok? (update/dispatch-update! {:task-id tid :new-status "done"
                                           :description "closing"})))
      (is (= 1 (count (card-done-sends sent)))))))

(deftest a-backbone-that-throws-does-not-fail-the-move
  (with-world* "doing" (constantly throwing-backbone)
    (fn [_ entries]
      (testing "the soft commit is the move; the event is a notification"
        (is (r/ok? (events/dispatch-move! {:task-id tid :new-status "done"})))
        (is (= "done" (get-in @entries [tid :content :status])))))))
