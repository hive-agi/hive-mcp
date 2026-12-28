(ns hive-mcp.tools.agent.spawn-brief-test
  "A spawn's initial brief reaches the backend, and the response says whether
   one was attached."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.data.json :as json]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.test.stub.headless-backend :as hb]
            [hive-mcp.test.stub.kanban :as kport]
            [hive-mcp.agent.ling.spawn :as ling-spawn]
            [hive-mcp.agent.ling.headless-registry :as hreg]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.tools.consolidated.workflow.spawn :as w-spawn]
            [hive-dsl.result :as r]
            [clojure.string :as str]
            [hive-test.isolation :as iso]
            [hive-mcp.isolation-methods]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each (iso/with-isolations :swarm-ds))

(deftest spawn-brief-picks-task-then-prompt
  (is (= "a" (spawn/spawn-brief {:task "a"})))
  (is (= "b" (spawn/spawn-brief {:prompt "b"})))
  (is (= "b" (spawn/spawn-brief {:task "  " :prompt "b"})))
  (is (= "same" (spawn/spawn-brief {:task "same" :prompt "same"})))
  (is (nil? (spawn/spawn-brief {})))
  (is (nil? (spawn/spawn-brief {:task "" :prompt " "}))))

(deftest spawn-brief-refuses-disagreeing-task-and-prompt
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"disagree"
                        (spawn/spawn-brief {:task "a" :prompt "b"}))))

(defn- spawn-headless
  "Spawn a headless ling through the handler against stub backend B.
   Returns [response spawn-opts-seen-by-backend]."
  [b params]
  (hb/with-backend :hive-agent b
    (let [resp (spawn/handle-spawn (merge {:type "ling"
                                           :cwd "/tmp/spawn-brief"
                                           :spawn_mode "headless"
                                           :model "venice:test-model"}
                                          params))]
      [resp (some-> (hb/calls-of b :spawn!) first second)])))

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))

(defn- ends-with-brief? [task brief]
  (and (string? task) (.endsWith ^String task brief)))

(deftest prompt-at-spawn-reaches-the-backend
  (testing "prompt is delivered as the initial task, not dropped"
    (let [[resp opts] (spawn-headless (hb/->backend :hive-agent)
                                      {:name "brief-prompt" :prompt "write the report"})]
      (is (not (:isError resp)) (:text resp))
      (is (ends-with-brief? (:task opts) "write the report"))
      (is (true? (:task-attached (body resp))))
      (is (nil? (:warning (body resp)))))))

(deftest task-at-spawn-reaches-the-backend
  (let [[resp opts] (spawn-headless (hb/->backend :hive-agent)
                                    {:name "brief-task" :task "fix the bug"})]
    (is (ends-with-brief? (:task opts) "fix the bug"))
    (is (true? (:task-attached (body resp))))))

(deftest spawn-without-a-brief-says-so
  (let [[resp opts] (spawn-headless (hb/->backend :hive-agent) {:name "brief-none"})]
    (is (not (:isError resp)))
    (is (nil? (:task opts)))
    (is (false? (:task-attached (body resp))))
    (is (re-find #"no task" (:warning (body resp))))))

(deftest disagreeing-brief-is-an-error-and-spawns-nothing
  (let [b (hb/->backend :hive-agent)
        [resp opts] (spawn-headless b {:name "brief-clash" :task "a" :prompt "b"})]
    (is (:isError resp))
    (is (re-find #"disagree" (:text resp)))
    (is (nil? opts))))

;;; =============================================================================
;;; Card as brief (RS2-I2)
;;; =============================================================================

(def ^:private card-id "card-rs2")

(def ^:private card
  {:id card-id :title "[RS2] card as brief" :status "todo" :priority "high"
   :tags ["kanban" "todo"] :description "Do the card's work."})

(defn- with-card-world*
  "Run F with a recording kanban port seeded with CARDS, a KG port answering
   EDGES, a memory port answering ENTRIES and a recording retag port. F gets
   the retag log atom."
  [{:keys [cards edges entries retag]} f]
  (let [stub   (kport/recording-kanban cards)
        prior  (into {} (for [p [:IKanbanRead :IKanbanWrite]
                              :when (hive-spi.kanban.registry/registered? p)]
                          [p (hive-spi.kanban.registry/provider p)]))
        log    (atom [])]
    (try
      (kport/install! stub)
      (binding [spawn/*card-edges*      (fn [_] edges)
                spawn/*card-plans*      (fn [_ _] (vals entries))
                ling-spawn/*card-retag!* (or retag (fn [p] (swap! log conj p) (r/ok {})))]
        (f log))
      (finally
        (doseq [p [:IKanbanRead :IKanbanWrite]]
          (if-let [impl (get prior p)]
            (hive-spi.kanban.registry/register! p impl)
            (hive-spi.kanban.registry/unregister! p)))))))

(def ^:private plan-entry
  {:id "plan-1" :type "plan" :tags ["plan" (str "plan-task:" card-id)]
   :content "# P\n\n## Rules for every card of this plan\n- Port 7910 is the operator's.\n\n## Next\n"})

(def ^:private card-edges
  [{:kg-edge/from "plan-1" :kg-edge/to card-id :kg-edge/relation :depends-on}
   {:kg-edge/from card-id :kg-edge/to "dec-1" :kg-edge/relation :depends-on}])

(deftest a-card-with-no-task-is-the-brief
  (with-card-world* {:cards [card] :edges card-edges :entries {"plan-1" plan-entry}}
    (fn [log]
      (let [[resp opts] (spawn-headless (hb/->backend :hive-agent)
                                        {:name "brief-card" :kanban_task_id card-id})
            b (body resp)]
        (is (not (:isError resp)) (:text resp))
        (is (true? (:task-attached b)))
        (is (nil? (:warning b)) "no no-task warning")
        (is (= "card" (:brief-source b)))
        (is (str/includes? (:task opts) "Kanban card card-rs2 is your brief."))
        (is (str/includes? (:task opts) "Do the card's work."))
        (is (str/includes? (:task opts) "Linked memories: plan-1, dec-1"))
        (is (str/includes? (:task opts) "- Port 7910 is the operator's."))
        (is (str/includes? (:task opts) "kg_refines plan-1"))
        (testing "a backend without chat points: ling tag only, no run id"
          (is (nil? (:run-id b)))
          (is (= [{:task-id card-id :add-tags ["ling:slave-brief-card"]}] @log)))))))

(deftest a-task-with-a-card-is-kept-and-names-the-card
  (with-card-world* {:cards [card]}
    (fn [_]
      (let [[resp opts] (spawn-headless (hb/->backend :hive-agent)
                                        {:name "brief-both" :task "fix the bug"
                                         :kanban_task_id card-id})]
        (is (str/ends-with? (:task opts) "fix the bug\n\nCard card-rs2 is the brief of record."))
        (is (nil? (:brief-source (body resp))) "a task-led response is unchanged")))))

(deftest an-unreadable-card-is-a-refusal-not-a-nil-brief
  (with-card-world* {:cards []}
    (fn [log]
      (let [b (hb/->backend :hive-agent)
            [resp opts] (spawn-headless b {:name "brief-nocard" :kanban_task_id "card-missing"})
            out (body resp)]
        (is (not (:isError resp)) "refusal is data")
        (is (false? (:success out)))
        (is (true? (:refused out)))
        (is (= "card-unreadable" (:reason out)))
        (is (= "card-missing" (:card out)))
        (is (nil? opts) "nothing spawned")
        (is (empty? @log) "nothing stamped")))))

(deftest a-chat-point-backend-mints-the-run-and-stamps-it
  (with-card-world* {:cards [card]}
    (fn [log]
      (let [b (hb/->backend :hive-agent)
            [resp opts] (hb/with-backend :hive-agent b
                          (hreg/register-headless! :hive-agent b
                                                   {:priority 1000 :capabilities #{:chat-points}})
                          (let [resp (spawn/handle-spawn {:type "ling" :cwd "/tmp/spawn-brief"
                                                          :spawn_mode "headless"
                                                          :model "venice:test-model"
                                                          :name "brief-run"
                                                          :kanban_task_id card-id})]
                            [resp (some-> (hb/calls-of b :spawn!) first)]))
            run-id (:run-id (body resp))
            [ctx _] opts]
        (is (string? run-id))
        (is (re-matches #"[0-9a-f-]{36}" run-id))
        (is (= run-id (:chat-run-id ctx)) "the backend runs under the minted id")
        (is (= [{:task-id card-id
                 :add-tags ["ling:slave-brief-run" (str "chat-run:" run-id)]}]
               @log))
        (is (not-any? #(str/starts-with? % "run:") (mapcat :add-tags @log)))))))

(deftest a-given-chat-run-id-is-kept
  (is (= "given" (ling-spawn/card-chat-run-id "c" "given" #{:chat-points} (constantly "new"))))
  (is (= "new" (ling-spawn/card-chat-run-id "c" nil #{:chat-points} (constantly "new"))))
  (is (nil? (ling-spawn/card-chat-run-id nil nil #{:chat-points} (constantly "new"))))
  (is (nil? (ling-spawn/card-chat-run-id "c" nil #{:cap/streaming} (constantly "new"))))
  (is (= ["ling:l-1"] (ling-spawn/card-stamp-tags "l-1" nil)))
  (is (= ["ling:l-1" "chat-run:u"] (ling-spawn/card-stamp-tags "l-1" "u"))))

(deftest a-failed-stamp-never-fails-the-spawn
  (with-card-world* {:cards [card]
                     :retag (fn [_] (throw (ex-info "store down" {})))}
    (fn [_]
      (let [[resp opts] (spawn-headless (hb/->backend :hive-agent)
                                        {:name "brief-stampfail" :kanban_task_id card-id})]
        (is (not (:isError resp)) (:text resp))
        (is (true? (:success (body resp))))
        (is (some? opts))))))

(deftest the-card-brief-extension-wins
  (with-card-world* {:cards [card]}
    (fn [_]
      (let [before (ext/get-extension :spawn/card-brief)]
        (try
          (ext/register! :spawn/card-brief (fn [id _] {:brief (str "EXT " id)}))
          (let [[_ opts] (spawn-headless (hb/->backend :hive-agent)
                                         {:name "brief-ext" :kanban_task_id card-id})]
            (is (str/ends-with? (:task opts) "EXT card-rs2")))
          (finally
            (ext/deregister! :spawn/card-brief)
            (when before (ext/register! :spawn/card-brief before))))))))

(deftest forge-spark-sends-one-brief-on-a-card
  ;; RS2-F1 S2: spark! spawns through the REAL handle-spawn (stub backend).
  ;; The spawn answers brief-source "card", so the ling starts on the card
  ;; brief and forge sends no second prompt; the card is still marked
  ;; in progress.
  (with-card-world* {:cards [card]}
    (fn [_]
      (let [b         (hb/->backend :hive-agent)
            dispatches (atom [])
            kanban    (atom [])]
        (hb/with-backend :hive-agent b
          (let [out (w-spawn/spark!
                     {:directory "/tmp/spawn-brief" :spawn_mode "headless" :max_slots 1
                      :model "venice:test-model" :tasks [card]}
                     {:await-ready-fn (fn [id _] {:ready? true :slave {:slave/id id}})
                      :send-prompt-fn (fn [p] (swap! dispatches conj p) {:text "{}"})
                      :kanban-fn      (fn [p] (swap! kanban conj p) nil)
                      :agents-fn      (constantly [])
                      :project-id-fn  (constantly "p")})]
            (is (= 1 (:count out)) (pr-str out))
            (is (= 1 (count (hb/calls-of b :spawn!))) "one spawn")
            (is (str/includes? (-> (hb/calls-of b :spawn!) first second :task)
                               "Kanban card card-rs2 is your brief."))
            (is (empty? (hb/calls-of b :dispatch!)) "no backend dispatch")
            (is (empty? @dispatches) "forge sends no second brief")
            (is (= [card-id] (map :task_id @kanban)) "the card is still marked in progress")))))))
