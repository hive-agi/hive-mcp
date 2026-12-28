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
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private transcript-dir "/tmp/hive-transcripts")

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))

(defn- write-transcript!
  "Write a two-entry JSONL transcript for AGENT-ID: a user turn and one final
   assistant report carrying RUN-ID, both stamped AT (epoch ms, default now)."
  ([agent-id run-id final-text]
   (write-transcript! agent-id run-id final-text (System/currentTimeMillis)))
  ([agent-id run-id final-text at]
   (let [f (io/file transcript-dir (str agent-id ".jsonl"))]
     (.mkdirs (.getParentFile f))
     (spit f (str/join "\n"
                       [(json/write-str {"role" "user" "turn" 1 "content" "do the thing"
                                         "timestamp" at})
                        (json/write-str {"role" "assistant" "turn" 2 "content" final-text
                                         "run-id" run-id "timestamp" at})]))
     f)))

(deftest a-second-dispatch-never-answers-the-previous-run
  (testing "entries older than the task's dispatch are another run's: pending, not its text"
    (let [old-run {:read (fn [_] (r/ok [{:role "user" :turn 1 :content "first task" :timestamp 1000}
                                        {:role "assistant" :turn 2 :content "FIRST run report"
                                         :run-id "run-1" :timestamp 2000}]))
                   :report insight/final-report
                   :running? (constantly false)
                   :in-window? insight/entry-in-window?}]
      (is (nil? (collect/headless-run-result "ling-a" (assoc old-run :since-ms 5000)))
          "dispatched at 5000, every entry is older: no result yet")
      (is (= "FIRST run report"
             (:result (collect/headless-run-result "ling-a" (assoc old-run :since-ms 1000))))
          "the same entries answer the task they were written for")))

  (testing "an idle ling whose new run only called tools so far is not finished"
    (let [mid {:read (fn [_] (r/ok [{:role "user" :turn 1 :content "t" :timestamp 6000}
                                    {:role "assistant" :turn 2 :content "looking"
                                     :tool_calls [{:name "read" :arguments "{}"}]
                                     :timestamp 6001}]))
               :report insight/final-report
               :running? (constantly false)
               :in-window? insight/entry-in-window?
               :since-ms 5000}]
      (is (nil? (collect/headless-run-result "ling-a" mid)))))

  (testing "end to end: dispatch after a finished run on disk collects as pending"
    (let [ling-id (str "headless-ling-" (random-uuid))
          file    (write-transcript! ling-id "run-old" "old report"
                                     (- (System/currentTimeMillis) 60000))]
      (try
        (channel/record-dispatched-task! ling-id)
        (let [resp (collect/handle-swarm-collect {:task_id ling-id :timeout_ms 300})
              p    (body resp)]
          (is (not= "old report" (:result p)) "the previous run's text is never the answer")
          (is (not= "completed" (:status p)))
          (is (= "timeout" (:status p)) "still pending for the new task"))
        (finally (.delete file))))))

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
          ;; a spawn registers the task under the ling id it starts, then
          ;; the run writes its transcript
          _       (channel/record-dispatched-task! ling-id)
          file    (write-transcript! ling-id "run-on-disk" "on disk report"
                                     (+ 1 (System/currentTimeMillis)))]
      (try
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
