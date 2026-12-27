(ns hive-mcp.hivemind.tools-test
  "Facets for the hivemind MCP tool table and register-tools!.

   register-tools! hands every tool to an injected register fn (its port),
   so it runs here with a recording stub. The golden pins the advertised
   surface (names, required params, property keys) and the handler branches
   that answer before touching the swarm: hivemind_respond without an answer,
   hivemind_messages with neither agent_id nor context_id. The other branches
   reach the swarm library and are driven in test-swarm/."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-mcp.hivemind.tools :as tools]
            [hive-mcp.test.shim-facets :as sf]
            [hive-test.golden :refer [deftest-golden]]
            [hive-test.mutation :as hmut]
            [hive-mcp.hivemind.messaging]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- registered
  "The tools register-tools! hands to a recording register fn, in order."
  []
  (let [seen (atom [])]
    (tools/register-tools! #(swap! seen conj %))
    @seen))

(defn- surface
  "A tool as the MCP client sees it, without the handler fn. The event_type
   :enum is present only with the swarm library, so it is dropped here."
  [{:keys [name inputSchema]}]
  {:name name
   :required (vec (:required inputSchema))
   :properties (vec (sort (keys (:properties inputSchema))))})

(defn- handler [tool-name]
  (:handler (first (filter #(= tool-name (:name %)) tools/tools))))

(defn- answer [tool-name args]
  (json/read-str (:text ((handler tool-name) args)) :key-fn keyword))

(deftest-golden hivemind-tool-surface-golden
  "test/golden/hive-mcp/hivemind/tools-surface.edn"
  {:registered (mapv surface (registered))
   :respond-blank [(answer "hivemind_respond" {:ask_id "a1"})
                   (answer "hivemind_respond" {:ask_id "a1" :answer "  "})]
   :messages-without-ids [(answer "hivemind_messages" {})
                          (answer "hivemind_messages" {:agent_id ""})]})

(deftest an-ask-without-question-text-is-refused-before-any-popup
  (doseq [args [{} {:question ""} {:question "  "} {:message "which one?" :options ["a" "b"]} {:help true}]]
    (let [r (tools/ask-refusal args)]
      (is (:isError r) (pr-str args))
      (is (re-find #"question is required" (:text r)))))
  (is (re-find #"not `message`" (:text (tools/ask-refusal {:message "x"}))))
  (is (re-find #"no `help` param" (:text (tools/ask-refusal {:help true}))))
  (is (nil? (tools/ask-refusal {:question "Delete these?"})))
  ;; the handler answers the refusal without reaching messaging/ask!
  (let [r ((handler "hivemind_ask") {:message "which one?" :options ["a" "b"]})]
    (is (:isError r))
    (is (re-find #"Nothing was asked" (:text r)))))

(deftest status-is-bounded-for-the-wire
  (let [msgs (vec (range 20))
        status {:agents {"a" {:messages msgs :status :idle}
                         "b" {:messages [] :status :working}}
                :project-id "p"}]
    (testing "default keeps the newest five and the true count"
      (let [a (get-in (tools/shape-status status {}) [:agents "a"])]
        (is (= [15 16 17 18 19] (:messages a)))
        (is (= 20 (:message-count a)))))
    (testing "summary drops the rings, keeps counts"
      (let [s (tools/shape-status status {:summary? true})]
        (is (= [] (get-in s [:agents "a" :messages])))
        (is (= 20 (get-in s [:agents "a" :message-count])))
        (is (= 0 (get-in s [:agents "b" :message-count])))))
    (testing "message-limit overrides, 0 keeps none"
      (is (= [18 19] (get-in (tools/shape-status status {:message-limit 2}) [:agents "a" :messages])))
      (is (= [] (get-in (tools/shape-status status {:message-limit 0}) [:agents "a" :messages]))))
    (testing "the rest of the status passes through"
      (is (= "p" (:project-id (tools/shape-status status {})))))))

(defspec register-tools-hands-each-tool-once-in-order 50
  (prop/for-all [n (gen/choose 1 3)]
    ;; however many times it is called, each call hands the table over once
    (let [seen (atom [])]
      (dotimes [_ n] (tools/register-tools! #(swap! seen conj (:name %))))
      (= (apply concat (repeat n (mapv :name tools/tools))) @seen))))

(deftest respond-without-an-answer-never-reaches-the-swarm
  (doseq [args [{:ask_id "x"} {:ask_id "x" :answer ""} {:ask_id "x" :decision " "}]]
    (is (= {:error "answer is required"} (answer "hivemind_respond" args)) (pr-str args))))

(hmut/deftest-mutations register-tools-mutations
  hive-mcp.hivemind.tools/register-tools!
  [["registers nothing" (fn [_] nil)]
   ["registers only the first tool" (fn [register] (register (first tools/tools)) nil)]
   ["registers in reverse" (fn [register] (doseq [t (reverse tools/tools)] (register t)))]]
  (fn []
    (is (= ["hivemind_shout" "hivemind_ask" "hivemind_status" "hivemind_respond" "hivemind_messages"]
           (mapv :name (registered))))
    (is (every? fn? (map :handler (registered))))))

(deftest status-and-messages-handlers-need-the-swarm-offline
  (if (sf/offline?)
    (is (= {:ns "hive-agent.swarm.hivemind.state" :var "pending-asks"}
           (sf/outcome (handler "hivemind_status") [{:project_id "p"}]))
        "offline, hivemind.status raises the delegate's addon-missing (it used to NPE)")
    (is (string? (:text ((handler "hivemind_status") {:project_id "p"}))))))

(deftest lift-nested-payload-cases
  (is (= {:task nil :message "hi" :data {"x" 1} :lifted ["message"]}
         (tools/lift-nested-payload {:data {"message" "hi" "x" 1}}))
      "string-keyed nested message is lifted")
  (is (= {:task "t" :message "hi" :data {} :lifted ["task" "message"]}
         (tools/lift-nested-payload {:message "" :data {:message "hi" :task "t"}}))
      "keyword-keyed nested task and message are lifted over a blank top level")
  (is (= {:task nil :message "top" :data {} :lifted []}
         (tools/lift-nested-payload {:message "top" :data {"message" "nested"}}))
      "a top-level message wins and the nested copy cannot override it")
  (is (= {:task nil :message nil :data {} :lifted []}
         (tools/lift-nested-payload {:data {}}))
      "a truly empty payload stays empty")
  (is (= {:task nil :message nil :data nil :lifted []}
         (tools/lift-nested-payload {}))))

(hmut/deftest-mutations lift-nested-payload-mutations
  hive-mcp.hivemind.tools/lift-nested-payload
  [["never lifts" (fn [{:keys [task message data]}] {:task task :message message :data data :lifted []})]
   ["always overwrites top level"
    (fn [{:keys [task message data]}]
      {:task (or (get data "task") (:task data) task)
       :message (or (get data "message") (:message data) message)
       :data data :lifted []})]]
  (fn []
    (is (= "hi" (:message (tools/lift-nested-payload {:data {"message" "hi"}}))))
    (is (= "top" (:message (tools/lift-nested-payload {:message "top" :data {:message "x"}}))))))

(defn- shout-with-stub
  "Run hivemind_shout with the verdict fn stubbed by the real empty-payload
   guard, returning [data-sent answer]."
  [args]
  (let [sent (atom nil)]
    (with-redefs [hive-mcp.hivemind.messaging/shout-with-verdict!
                  (fn [_id _et data]
                    (reset! sent data)
                    (if (hive-mcp.hivemind.messaging/empty-shout? data)
                      {:delivered false :reason :empty-payload}
                      {:delivered true :routing :spawner :shout-id "s"}))]
      (let [a (answer "hivemind_shout" (merge {:agent_id "ling-1" :event_type "progress"} args))]
        [@sent a]))))

(deftest nested-data-message-is-delivered-and-named
  (let [[sent a] (shout-with-stub {:data {"message" "ECHO-9044"}})]
    (is (= "ECHO-9044" (:message sent)))
    (is (not (contains? sent "message")))
    (is (true? (:success a)))
    (is (= ["message"] (:lifted_from_data a)))))

(deftest empty-shout-is-refused-with-a-named-error
  (let [[_ a] (shout-with-stub {:data {}})]
    (is (false? (:success a)))
    (is (= "empty-payload" (:error a)))
    (is (= tools/empty-payload-error (:hint a)))))

(deftest top-level-message-shout-is-unchanged
  (let [[sent a] (shout-with-stub {:message "plain"})]
    (is (= "plain" (:message sent)))
    (is (true? (:success a)))
    (is (not (contains? a :lifted_from_data)))
    (is (not (contains? a :error)))))
