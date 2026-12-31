(ns hive-mcp.tools.agent.spawn-resume-test
  "resume / chat_run_id given to `agent spawn` reach the headless backend's
   ctx as kebab keys, through a stub backend (no concrete bb-ling)."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.test.stub.headless-backend :as hb]
            [hive-test.isolation :as iso]
            [hive-mcp.isolation-methods]
            [hive-mcp.agent.ling.headless-registry :as headless-registry]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.transport.delivery :as delivery]
            [hive-agent.swarm.tools.agent.broadcast :as broadcast]
            [clojure.data.json :as json]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each (iso/with-isolations :swarm-ds))

(defn- spawn-headless
  "Spawn through the handler against a chat-point capable stub backend."
  [b params]
  (hb/with-backend :hive-agent b
    (headless-registry/register-headless! :hive-agent b
                                          {:priority 1000 :capabilities #{:chat-points}})
    (let [resp (spawn/handle-spawn (merge {:type "ling"
                                           :cwd "/tmp/spawn-resume"
                                           :spawn_mode "headless"
                                           :model "venice:test-model"}
                                          params))]
      [resp (some-> (hb/calls-of b :spawn!) first first)])))

(deftest resume-at-a-turn-reaches-the-backend-ctx
  (let [[resp ctx] (spawn-headless (hb/->backend :hive-agent)
                                   {:name "resume-fork"
                                    :task "continue"
                                    :llm_retries 4
                                    :resume {:run_id "run-a" :at {:turn 3} :prompt "other way"}
                                    :chat_run_id "run-b"})]
    (is (not (:isError resp)) (:text resp))
    (is (= {:run-id "run-a" :at {:turn 3} :prompt "other way"} (:resume ctx)))
    (is (= "run-b" (:chat-run-id ctx)))
    (is (= 4 (:llm-retries ctx)))))

(deftest a-plain-spawn-carries-no-resume
  (let [[_ ctx] (spawn-headless (hb/->backend :hive-agent) {:name "resume-none" :task "x"})]
    (is (some? ctx))
    (is (not (contains? ctx :resume)))
    (is (not (contains? ctx :chat-run-id)))))

(deftest a-malformed-resume-is-an-error-and-spawns-nothing
  (let [b (hb/->backend :hive-agent)
        [resp ctx] (spawn-headless b {:name "resume-bad" :task "x" :resume {:at {:seq 1}}})]
    (is (:isError resp))
    (is (re-find #"run_id" (:text resp)))
    (is (nil? ctx))))

(deftest resume-on-a-backend-that-drops-it-is-refused
  (testing "a headless backend other than the chat-point one spawns nothing"
    (let [b    (hb/->backend :test-headless)
          resp (hb/with-backend :test-headless b
                 (spawn/handle-spawn {:type "ling" :name "resume-elsewhere" :task "x"
                                      :cwd "/tmp/spawn-resume" :spawn_mode "headless"
                                      :model "venice:test-model"
                                      :resume {:run_id "run-a"}}))
          ctx  (some-> (hb/calls-of b :spawn!) first first)]
      (is (:isError resp))
      (is (re-find #"resume" (:text resp)))
      (is (nil? ctx))))
  (testing "a terminal spawn refuses chat_run_id before launching anything"
    (let [resp (spawn/handle-spawn {:type "ling" :name "resume-vterm" :task "x"
                                    :cwd "/tmp/spawn-resume" :spawn_mode "claude"
                                    :model "venice:test-model"
                                    :chat_run_id "run-b"})]
      (is (:isError resp))
      (is (re-find #"chat_run_id" (:text resp))))))

(deftest a-mistyped-chat-run-id-is-a-clear-error
  (let [b (hb/->backend :hive-agent)
        [resp ctx] (spawn-headless b {:name "resume-num" :task "x" :chat_run_id 42})]
    (is (:isError resp))
    (is (re-find #"chat_run_id" (:text resp)))
    (is (nil? ctx))))

(deftest a-resume-with-no-task-starts-instead-of-idling
  (testing "resume {run_id, prompt} and no task: a brief is attached and the prompt rides the resume"
    (let [b (hb/->backend :hive-agent)
          [resp ctx] (spawn-headless b {:name "resume-prompt-only"
                                        :resume {:run_id "run-a" :prompt "go on"}})
          opts (some-> (hb/calls-of b :spawn!) first second)
          body (json/read-str (:text resp) :key-fn keyword)]
      (is (not (:isError resp)) (:text resp))
      (is (true? (:task-attached body)))
      (is (nil? (:warning body)))
      (is (string? (:task opts)))
      (is (= {:run-id "run-a" :prompt "go on"} (:resume ctx)))))
  (testing "a bare resume with no task also starts"
    (let [b (hb/->backend :hive-agent)
          [resp _] (spawn-headless b {:name "resume-bare-2" :resume {:run_id "run-a"}})]
      (is (true? (:task-attached (json/read-str (:text resp) :key-fn keyword)))))))

(deftest a-task-given-with-a-resume-reaches-the-resumed-conversation
  (testing "no resume.prompt: the task is the message the resumed run reads next"
    (let [[resp ctx] (spawn-headless (hb/->backend :hive-agent)
                                     {:name "resume-task" :task "do the new order"
                                      :resume {:run_id "run-a"}})]
      (is (not (:isError resp)) (:text resp))
      (is (= {:run-id "run-a" :prompt "do the new order"} (:resume ctx)))
      (is (nil? (:warning (json/read-str (:text resp) :key-fn keyword))))))
  (testing "the prompt alias of task, a blank resume.prompt and a branch point"
    (let [[_ ctx] (spawn-headless (hb/->backend :hive-agent)
                                  {:name "resume-alias" :prompt "do it"
                                   :resume {:run_id "run-a" :at {:turn 2} :prompt " "}})]
      (is (= {:run-id "run-a" :at {:turn 2} :prompt "do it"} (:resume ctx)))))
  (testing "the same text twice is no conflict"
    (let [[resp _] (spawn-headless (hb/->backend :hive-agent)
                                   {:name "resume-same" :task "go"
                                    :resume {:run_id "run-a" :prompt "go"}})]
      (is (nil? (:warning (json/read-str (:text resp) :key-fn keyword)))))))

(deftest a-task-and-another-resume-prompt-are-answered-with-a-warning
  (let [b       (hb/->backend :hive-agent)
        request {:name "resume-both" :task "one order"
                 :resume {:run_id "run-a" :prompt "another order"}}
        answer  (fn [params]
                  (json/read-str (:text (first (spawn-headless b params))) :key-fn keyword))
        planned (answer (assoc request :dry_run true))
        planned-spawns (count (hb/calls-of b :spawn!))
        real    (answer request)]
    (is (= "another order" (-> (hb/calls-of b :spawn!) first first (get-in [:resume :prompt])))
        "resume.prompt is kept")
    (is (false? (:task-attached real)))
    (testing "the words hold for a run with messages and for one that recorded none"
      (is (re-find #"resume\.prompt, or task when the resumed run recorded no message"
                   (str (:warning real)))))
    (testing "a plan says the same, and spawns nothing"
      (is (zero? planned-spawns))
      (is (false? (:task-attached planned)))
      (is (some? (:warning planned)))
      (is (= (:warning real) (:warning planned))))
    (testing "a plan without the conflict does not warn"
      (let [plan (answer {:name "resume-plain" :task "go" :dry_run true})]
        (is (true? (:task-attached plan)))
        (is (nil? (:warning plan)))))))

(deftest a-resume-with-no-task-is-collectable-and-reachable
  (testing "the answer names the task id the run serves, and the backend gets the same id"
    (let [b (hb/->backend :hive-agent)
          [resp ctx] (spawn-headless b {:name "resume-collect" :parent "coordinator:2238473"
                                        :_caller_id "coordinator:2238473"
                                        :resume {:run_id "run-a"}})
          opts (some-> (hb/calls-of b :spawn!) first second)
          body (json/read-str (:text resp) :key-fn keyword)
          id   (:agent-id body)]
      (is (not (:isError resp)) (:text resp))
      (is (some? ctx))
      (is (re-matches #"task-\d+-.+" (str (:task-id body))) (:text resp))
      (is (= (:task-id body) (:task-id opts)))
      (testing "the registry row the answer names is a ling target for delivery"
        (is (some? (queries/get-slave id)))
        (is (= :ling (delivery/target-kind id))))
      (testing "broadcast scope=children reaches the resumed ling"
        (let [sent (atom [])
              host {:all-slaves queries/get-all-slaves
                    :dispatch (fn [i _] (swap! sent conj i)
                                {:type "text" :text (json/write-str {:task-id "t"})})}
              out (broadcast/handle-broadcast* host {:prompt "status?" :scope "children"
                                                     :_caller_id "coordinator:2238473"})]
          (is (not (:isError out)) (:text out))
          (is (= [id] @sent))))))
  (testing "a resume WITH a task is named by an id too"
    (let [b (hb/->backend :hive-agent)
          [resp _] (spawn-headless b {:name "resume-with-task" :task "go" :resume {:run_id "run-a"}})
          body (json/read-str (:text resp) :key-fn keyword)]
      (is (re-matches #"task-\d+-.+" (str (:task-id body))))))
  (testing "a plain spawn has no task id either"
    (let [b (hb/->backend :hive-agent)
          [resp _] (spawn-headless b {:name "plain-no-resume" :task "go"})]
      (is (nil? (:task-id (json/read-str (:text resp) :key-fn keyword))))))
  (testing "a bare duplicate keeps the original check"
    (let [b (hb/->backend :hive-agent)
          [resp _] (spawn-headless b {:name "resume-bare" :resume {:run_id "run-a"}})]
      (is (true? (:task-attached (json/read-str (:text resp) :key-fn keyword)))))))
