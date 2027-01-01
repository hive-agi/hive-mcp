(ns hive-mcp.hivemind.answer-identity-e2e-test
  "Who the asker reads as the responder, for each way to answer a pending ask,
   run against the swarm library: the hivemind_respond tool, the WebSocket
   handler and `ss reply`.

   Asks are put in the pending table directly, so nothing is shown to anyone."
  (:require [clojure.core.async :as async]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.mcp-tool :as ss]
            [hive-agent.swarm.hivemind.state :as state]
            [hive-mcp.channel.inbound :as inbound]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.hivemind.tools :as tools]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- reply-to
  "The reply the asker of a pending ask receives when `answer!` answers it."
  [answer!]
  (let [ask-id (str "identity-e2e-" (random-uuid))
        ch     (async/chan 1)]
    (swap! state/pending-asks assoc ask-id
           {:agent-id "identity-e2e-ling" :question "go?" :response-chan ch :asked-at 1})
    (try
      (answer! ask-id)
      (async/poll! ch)
      (finally (swap! state/pending-asks dissoc ask-id)))))

(def ^:private claims [nil "" "human" " Human" "human:123" "coordinator" "ling-1"])

(defn- respond [caller args]
  (ctx/with-request-context (ctx/make-request-ctx {:caller-id caller})
    ((:handler (first (filter #(= "hivemind_respond" (:name %)) tools/tools))) args)))

(deftest the-respond-tool-records-the-request-caller
  (doseq [claim claims]
    (let [args (fn [id] {:ask_id id :answer "yes" :by claim :agent_id claim :_caller_id claim})]
      (is (= {:answer "yes" :by "coordinator:ab12cd34" :human-surface? false}
             (select-keys (reply-to #(respond "coordinator:ab12cd34" (args %)))
                          [:answer :by :human-surface? :surface]))
          (pr-str claim))
      (is (= "unidentified" (:by (reply-to #(respond nil (args %))))) (pr-str claim)))))

(deftest a-websocket-client-is-recorded-as-its-connection
  (doseq [claim claims]
    (is (= {:answer "yes" :by "client:ws-1" :human-surface? false}
           (select-keys (reply-to #(inbound/handle-client-message!
                                    {:type "hivemind-response" :ask-id % :decision "yes" :by claim}
                                    "ws-1"))
                        [:answer :by :human-surface? :surface]))
        (pr-str claim))))

(deftest ss-reply-never-records-a-human
  (doseq [claim claims]
    (let [reply (reply-to #(ss/handle-reply {:to % :message "yes" :by claim :agent_id claim
                                             :_caller_id claim}))]
      (testing (pr-str claim)
        (is (= "yes" (:answer reply)))
        (is (false? (:human-surface? reply)))
        (is (not (str/starts-with? (str/lower-case (str/trim (:by reply))) "human")))))))
