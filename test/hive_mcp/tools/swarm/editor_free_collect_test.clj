(ns hive-mcp.tools.swarm.editor-free-collect-test
  "Collect of a HEADLESS ling's task with no editor vessel.

   The operator's case (2026-12-15): `agent collect task_id=<headless task>`
   timed out with 'Collection timed out after ... (via: jvm-poll)' for a
   completed headless ling. The journal held nothing for the id, so the JVM
   poll waited out its whole timeout. The ling's transcript still holds the
   run, and collect now reads its final report instead.

   The transcript store is the real JSONL source under /tmp/hive-transcripts;
   the tests write a one-run transcript and remove it afterwards."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-mcp.agent.transcript-insight :as insight]
            [hive-mcp.tools.swarm.collect :as collect]
            [hive-mcp.tools.swarm.channel :as channel]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private transcript-dir "/tmp/hive-transcripts")

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))

(defn- write-transcript!
  "Write a two-entry JSONL transcript for AGENT-ID: a user turn and one final
   assistant report carrying RUN-ID."
  [agent-id run-id final-text]
  (let [f (io/file transcript-dir (str agent-id ".jsonl"))]
    (.mkdirs (.getParentFile f))
    (spit f (str/join "\n"
                      [(json/write-str {"role" "user" "turn" 1 "content" "do the thing"})
                       (json/write-str {"role" "assistant" "turn" 2 "content" final-text
                                        "run-id" run-id})]))
    f))

(def ^:private a-run
  "Ports over a fixed transcript: one ling, one finished run."
  {:read (fn [_agent-id] (r/ok [{:role "user" :turn 1 :content "do the thing"}
                                 {:role "assistant" :turn 2 :content "the final report"
                                  :run-id "run-cp-1"}]))
   :report insight/final-report
   :running? (constantly false)})

(deftest headless-run-result-reads-the-finished-run
  (testing "a completed headless run answers its final report from the transcript"
    (let [out (collect/headless-run-result "ling-a" a-run)]
      (is (= "completed" (:status out)))
      (is (= "the final report" (:result out)))
      (is (= "ling-a" (:slave-id out)))
      (is (= "run-cp-1" (get-in out [:chat-point :run-id])))
      (is (true? (get-in out [:chat-point :resumable?])))))

  (testing "a task row bridges a task id to the ling whose transcript holds it"
    (let [out (collect/headless-run-result "task-9" (assoc a-run :task-ling (constantly "ling-a")))]
      (is (= "ling-a" (:slave-id out)))
      (is (= "the final report" (:result out)))))

  (testing "a STILL-RUNNING ling's mid-write transcript is not a finished result"
    (is (nil? (collect/headless-run-result "ling-a" (assoc a-run :running? (constantly true))))))

  (testing "no transcript entries, no result"
    (is (nil? (collect/headless-run-result "ling-a"
                                           (assoc a-run :read (fn [_] (r/err :transcript/not-found {}))))))))

(deftest a-real-transcript-on-disk-answers-collect
  (testing "the operator's case: a dispatched headless id whose journal entry never landed"
    (let [ling-id (str "headless-ling-" (random-uuid))
          file    (write-transcript! ling-id "run-on-disk" "on disk report")]
      (try
        ;; a spawn registers the task under the ling id it starts
        (channel/record-dispatched-task! ling-id)
        (let [t0   (System/currentTimeMillis)
              resp (collect/handle-swarm-collect {:task_id ling-id :timeout_ms 30000})
              p    (body resp)
              elapsed (- (System/currentTimeMillis) t0)]
          (is (not (str/includes? (:text resp) "timed out"))
              "the answer is the transcript report, not 'Collection timed out ... (via: jvm-poll)'")
          (is (< elapsed 5000) "answered at once, no 30s poll")
          (is (= "completed" (:status p)))
          (is (= "on disk report" (:result p)))
          (is (= "run-on-disk" (get-in p [:chat_point :run_id]))))
        (finally (.delete file))))))

(deftest the-journal-still-wins-when-it-has-the-result
  (testing "a journal hit is answered from the journal, before any transcript read"
    (let [task-id (str "t-" (random-uuid))]
      (channel/record-task-result! task-id {:status "completed" :result "from-journal"})
      (let [p (body (collect/handle-swarm-collect {:task_id task-id :timeout_ms 1000}))]
        (is (= "from-journal" (:result p)))
        (is (= "journal-immediate" (:via p)))))))

(deftest an-unknown-id-is-still-an-unknown-id
  (testing "no journal entry, no transcript, not dispatched: unknown at once"
    (let [task-id (str "bogus-" (random-uuid))
          t0      (System/currentTimeMillis)
          resp    (collect/handle-swarm-collect {:task_id task-id :timeout_ms 30000})
          elapsed (- (System/currentTimeMillis) t0)]
      (is (:isError resp))
      (is (= (str "Unknown task id: " task-id) (:error (body resp))))
      (is (< elapsed 5000) "fails fast, never waits out 30s"))))

(deftest headless-run-result-is-nil-without-a-transcript
  (is (nil? (collect/headless-run-result (str "no-such-ling-" (random-uuid)))))
  (is (nil? (collect/headless-run-result nil))))
