(ns hive-mcp.tools.agent.spawn-successor-claim-test
  "The card of a parked run goes to the successor its wake starts, and to nobody
   else. The wake runs through the real resumer; the spawn it calls is reduced to
   the claim the spawn path makes, and the card is one entry in memory."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.await.ports :as ports]
            [hive-mcp.await.resumers.hive-agent-run :as har]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.tools.kanban.events :as events]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private tid "20261225000000-aaaaaaaa")

(def ^:private card (atom nil))

(defn- held-by! [owner]
  (reset! card {:id tid
                :tags ["kanban" "doing" "scope:project:hive-mcp"]
                :content {:task-type "kanban" :title "x" :status "doing"
                          :claim {:owner owner :since "t0"}}}))

(defn- holder [] (get-in @card [:content :claim :owner]))

(defn- claim!
  "The claim event over `card`; every holder is live and nobody's lineage."
  [payload]
  (let [fx (events/claim-fx {:kanban/entry @card
                             :kanban/claim-ctx {:holder-live? true :same-lineage? false}}
                            [:kanban/claim payload])]
    (if-let [refused (:kanban/claim-refused fx)]
      {:error :kanban/claim-refused :message (str "claimed by " (:holder refused))}
      (do (swap! card assoc :content (get-in fx [:kanban/facade-update :payload :content]))
          {:ok fx}))))

(defn- spawn! [params]
  (if-let [refusal (spawn/kanban-claim-refusal params)]
    {:isError true :text refusal}
    {:type "text" :text "{}"}))

(use-fixtures :each
  (fn [t]
    (with-redefs [events/dispatch-claim! claim!]
      (reset! har/spawn-fn spawn!)
      (try (t) (finally (reset! har/spawn-fn nil))))))

(defn- wake! [ling-id]
  (try ((ports/open-resumer {:kind :hive-agent-run :run-id "run-1" :cwd "/tmp" :ling-id ling-id
                             :parent "coordinator:7" :kanban-task-id tid})
        {:awaiter {:id "a1" :attempt 1} :prompt "go"})
       (catch clojure.lang.ExceptionInfo e {:refused (ex-message e)})))

(deftest the-successor-takes-over-the-card-of-the-run-it-continues
  (held-by! "lander")
  (is (= "lander-wg1" (:spawned (wake! "lander"))))
  (is (= "lander-wg1" (holder)))
  (testing "and the next one after it"
    (is (= "lander-wg2" (:spawned (wake! "lander-wg1"))))
    (is (= "lander-wg2" (holder)))))

(deftest a-wake-does-not-take-the-card-of-a-stranger
  (doseq [stranger ["other" "coordinator:9" "lander-r3" "lander-wg5"]]
    (held-by! stranger)
    (is (:refused (wake! "lander")) stranger)
    (is (= stranger (holder)))))

(deftest a-card-its-parent-holds-stays-with-the-parent
  (held-by! "coordinator:7")
  (is (= "lander-wg1" (:spawned (wake! "lander"))))
  (is (= "coordinator:7" (holder))))

(deftest a-spawn-that-only-carries-the-name-of-a-successor-is-a-stranger
  (held-by! "lander")
  (is (string? (spawn/kanban-claim-refusal {:name "lander-wg1" :parent "coordinator:9"
                                            :kanban_task_id tid})))
  (is (= "lander" (holder))))
