(ns hive-mcp.hivemind.answer-identity-test
  "An answer to a hivemind ask is delivered under the id of the request or the
   connection it came on. What the message or the arguments say about their
   sender is not used.

   `messaging/respond-ask!` is stubbed here, so the properties read what it is
   handed. test-swarm/ runs the same routes against the swarm library."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-mcp.channel.inbound :as inbound]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.hivemind.messaging :as messaging]
            [hive-mcp.hivemind.tools :as tools]
            [hive-test.mutation :refer [deftest-mutations]]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private gen-name
  (gen/one-of [(gen/elements ["human" "Human" " human " "human:123" "coordinator" "ling-1" "" nil])
               gen/string-alphanumeric]))

(defn- delivered
  "The argument lists `messaging/respond-ask!` gets while `f` runs."
  [f]
  (let [calls (atom [])]
    (with-redefs [messaging/respond-ask! (fn [& args] (swap! calls conj (vec args)) true)]
      (f))
    @calls))

(defn- holds? [property]
  (:pass? (tc/quick-check 200 property :seed 20261230)))

;; --- the hivemind_respond tool ---------------------------------------------

(defn- respond [args]
  ((:handler (first (filter #(= "hivemind_respond" (:name %)) tools/tools))) args))

(def ^:private the-tool-names-the-request-caller
  (prop/for-all [caller (gen/elements [nil "coordinator:ab12cd34" "ling-7"])
                 claims (gen/map (gen/elements [:by :agent_id :_caller_id :caller_id :from])
                                 gen-name)]
    (= [["ask-1" "yes" :by caller]]
       (delivered #(ctx/with-request-context (ctx/make-request-ctx {:caller-id caller})
                     (respond (merge claims {:ask_id "ask-1" :answer "yes"})))))))

(defn- p2 []
  (is (holds? the-tool-names-the-request-caller)))

(deftest the-tool-answers-as-the-request-caller
  (p2))

(deftest-mutations respond-tool-mutants
  hive-mcp.hivemind.tools/answer-ask!
  [["the id is read from the arguments"
    (fn [{:keys [ask_id answer _caller_id agent_id]}]
      (messaging/respond-ask! ask_id answer :by (or agent_id _caller_id (ctx/current-caller-id))))]
   ["no id is passed" (fn [{:keys [ask_id answer]}] (messaging/respond-ask! ask_id answer))]]
  p2)

;; --- the WebSocket channel ---------------------------------------------------

(def ^:private the-channel-names-the-connection
  (prop/for-all [client (gen/fmap #(str "ws-" %) gen/nat)
                 by     gen-name
                 [k-type k-ask k-answer k-by] (gen/elements [[:type :ask-id :decision :by]
                                                             [:type :ask-id :answer :by]
                                                             ["type" "ask-id" "answer" "by"]])]
    (= [["ask-1" "yes" :by (str "client:" client)]]
       (delivered #(inbound/handle-client-message!
                    {k-type "hivemind-response" k-ask "ask-1" k-answer "yes" k-by by}
                    client)))))

(defn- p3 []
  (is (holds? the-channel-names-the-connection)))

(deftest a-client-answers-as-its-connection
  (p3))

(deftest-mutations client-message-mutants
  hive-mcp.channel.inbound/handle-client-message!
  [["the name is read from the message"
    (fn [msg client-id]
      (messaging/respond-ask! "ask-1" "yes"
                              :by (or (:by msg) (get msg "by") (str "client:" client-id))))]
   ["a fixed name is passed"
    (fn [_msg _client-id] (messaging/respond-ask! "ask-1" "yes" :by "human"))]]
  p3)
