(ns hive-mcp.tools.agent.spawn-successor-claim-test
  "The card of a parked run goes to the successor its wake starts, and to nobody
   else. The wake runs through the real resumer, and the claim and the transfer
   through the real card events over a store in memory; the spawn itself is reduced
   to the claim the spawn path makes."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-mcp.await.ports :as ports]
            [hive-mcp.await.resumers.hive-agent-run :as har]
            [hive-mcp.protocols.memory :as proto]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.handover :as handover]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private tid "the-card")

(def ^:private lead "coordinator:lead")

(def ^:private card (atom nil))

(defn- held-by! [owner]
  (reset! card {:id tid :type "note"
                :tags ["kanban" "doing" "priority-medium" "scope:project:p"]
                :content {:task-type "kanban" :title "x" :status "doing" :priority "medium"
                          :claim {:owner owner :since "t0"}}}))

(defn- holder [] (get-in @card [:content :claim :owner]))

(defn- new-store
  "A store that holds `card` and nothing else. A new one per test, because the
   kanban facade lays its last writes over what the same store answers."
  []
  (reify proto/IMemoryStore
    (connect! [_ _] true) (disconnect! [_] nil) (connected? [_] true)
    (health-check [_] {:healthy? true}) (add-entry! [_ entry] (:id entry))
    (get-entry [_ id] (when (= tid id) @card))
    (update-entry! [_ id updates] (when (= tid id) (swap! card merge updates) id))
    (delete-entry! [_ _] true) (query-entries [_ _] [])
    (search-similar [_ _ _] []) (supports-semantic-search? [_] false)
    (cleanup-expired! [_] nil) (entries-expiring-soon [_ _ _] [])
    (find-duplicate [_ _ _ _] nil) (store-status [_] {}) (reset-store! [_] nil)))

(defn- spawn! [params]
  (if-let [refusal (spawn/kanban-claim-refusal params)]
    {:isError true :text refusal}
    {:type "text" :text "{\"success\":true}"}))

(use-fixtures :each
  (fn [t]
    (let [previous (:default (proto/registered-stores))]
      (proto/register-store! :default (new-store))
      (reset! har/spawn-fn spawn!)
      (try (binding [spawn/*get-slave* (constantly nil) spawn/*ling-parked?* (constantly false)]
             (t))
           (finally
             (reset! har/spawn-fn nil)
             (proto/unregister-store! :default)
             (when previous (proto/register-store! :default previous)))))))

(defn- wake!
  ([ling-id] (wake! ling-id 1))
  ([ling-id attempt]
   (try ((ports/open-resumer {:kind :hive-agent-run :run-id "run-1" :cwd "/tmp" :ling-id ling-id
                              :parent lead :kanban-task-id tid})
         {:awaiter {:id "a1" :attempt attempt} :prompt "go"})
        (catch clojure.lang.ExceptionInfo e {:refused (ex-message e)}))))

(deftest the-successor-takes-over-the-card-of-the-run-it-continues
  (held-by! "lander")
  (is (= "lander-wg1" (:spawned (wake! "lander"))))
  (is (= "lander-wg1" (holder)))
  (testing "and the next one after it"
    (is (= "lander-wg2" (:spawned (wake! "lander-wg1"))))
    (is (= "lander-wg2" (holder)))))

(deftest the-next-attempt-takes-the-card-from-an-attempt-that-failed
  (held-by! "lander")
  (reset! har/spawn-fn (fn [params] (spawn! params) {:isError true :text "no such model"}))
  (is (str/includes? (str (:refused (wake! "lander"))) "no such model"))
  (is (= "lander-wg1" (holder)))
  (reset! har/spawn-fn spawn!)
  (is (= "lander-wg1a2" (:spawned (wake! "lander" 2))))
  (is (= "lander-wg1a2" (holder))))

(deftest a-card-is-not-taken-from-an-earlier-attempt-that-is-at-work
  (testing "its ling runs, though the answer of its spawn was lost"
    (held-by! "lander-wg1")
    (binding [spawn/*get-slave* {"lander-wg1" {:slave/id "lander-wg1" :slave/status :working
                                               :slave/spawned-at 1}}]
      (is (:refused (wake! "lander" 2)))
      (is (= "lander-wg1" (holder)))))
  (testing "its ling waits for a wake of its own"
    (held-by! "lander-wg1")
    (binding [spawn/*ling-parked?* (partial = "lander-wg1")]
      (is (:refused (wake! "lander" 2)))
      (is (= "lander-wg1" (holder))))))

(defn- taken-from-an-attempt-with-row? [row]
  (held-by! "lander-wg1")
  (binding [spawn/*get-slave* {"lander-wg1" (assoc row :slave/id "lander-wg1")}]
    (= "lander-wg1a2" (:spawned (wake! "lander" 2)) (holder))))

(deftest a-card-is-taken-from-an-earlier-attempt-whose-ling-is-over
  (is (taken-from-an-attempt-with-row? {:slave/status :terminated :slave/spawned-at 1})))

(deftest a-card-is-taken-from-an-earlier-attempt-whose-ling-never-started
  (is (taken-from-an-attempt-with-row? {:slave/status :working})))

(deftest the-successor-takes-the-card-of-a-parked-run-whose-row-a-restart-ended
  (held-by! "lander")
  (with-redefs [queries/get-slave {"lander" {:slave/id "lander" :slave/status :terminated}}]
    (is (= "lander-wg1" (:spawned (wake! "lander")))))
  (is (= "lander-wg1" (holder))))

(deftest a-card-that-changes-hands-meanwhile-stays-with-its-new-holder
  (held-by! "lander")
  (let [transfer! handover/dispatch-transfer!]
    (with-redefs [handover/dispatch-transfer!
                  (fn [payload]
                    (assert (r/ok? (events/dispatch-claim! {:task-id tid :owner "thief" :steal-claim? true})))
                    (transfer! payload))]
      (is (str/includes? (str (:refused (wake! "lander"))) "held by thief"))))
  (is (= "thief" (holder))))

(deftest a-wake-does-not-take-the-card-of-a-stranger
  (doseq [stranger ["other" "coordinator:stranger" "lander-r3" "lander-wg5"]]
    (held-by! stranger)
    (is (:refused (wake! "lander")) stranger)
    (is (= stranger (holder)))))

(deftest a-card-its-parent-holds-stays-with-the-parent
  (held-by! lead)
  (is (= "lander-wg1" (:spawned (wake! "lander"))))
  (is (= lead (holder))))

(deftest a-spawn-that-only-carries-the-name-of-a-successor-is-a-stranger
  (held-by! "lander")
  (is (string? (spawn/kanban-claim-refusal {:name "lander-wg1" :parent lead
                                            :kanban_task_id tid})))
  (is (= "lander" (holder))))
