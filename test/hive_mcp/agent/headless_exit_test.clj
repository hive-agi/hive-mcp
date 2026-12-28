(ns hive-mcp.agent.headless-exit-test
  "A finished headless run keeps its result: a clean exit (0) with a final
   message stores the result and marks the row :completed; a non-zero exit
   marks it :dead with the cause. Driven against a stub process, plus the
   pure classification rules."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.agent.headless :as headless]
            [hive-mcp.tools.swarm.channel :as channel]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each
  (fn [f]
    (headless/kill-all-headless!)
    (try (f) (finally (headless/kill-all-headless!)))))

(defn- stub-script!
  "Write an executable stub script BODY under the temp dir and answer its
   absolute path."
  [name body]
  (let [f (io/file (System/getProperty "java.io.tmpdir") name)]
    (spit f (str "#!/bin/sh\n" body "\n"))
    (.setExecutable f true)
    (.getAbsolutePath f)))

(defn- await-verdict
  "The exit verdict the monitor recorded for TASK-ID (polled up to 6s), or nil."
  [task-id]
  (let [deadline (+ (System/currentTimeMillis) 6000)]
    (loop []
      (let [ev (channel/check-event-journal task-id)]
        (if (or ev (>= (System/currentTimeMillis) deadline))
          ev
          (do (Thread/sleep 50) (recur)))))))

(defn- with-slave-update-captured
  "Call F with requiring-resolve shadowed so update-slave! records its args in
   UPDATED instead of writing DataScript. UPDATED is held across F's whole
   life: the exit monitor runs on its own thread, so the redef must outlive the
   spawn call. F receives UPDATED."
  [f]
  (let [updated (atom nil)
        orig requiring-resolve]
    (with-redefs [requiring-resolve
                  (fn [sym]
                    (if (= sym 'hive-mcp.swarm.datascript.lings/update-slave!)
                      (fn [id attrs] (reset! updated [id attrs]))
                      (orig sym)))]
      (f updated))))

(deftest exit-verdict-classifies-clean-and-failed-exits
  (let [result-line "{\"type\":\"result\",\"is_error\":false,\"result\":\"final answer\"}"
        err-line "{\"type\":\"result\",\"is_error\":true,\"result\":\"model refused\"}"]
    (testing "exit 0 with a final message is completed and carries the result"
      (is (= {:exit-code 0 :status :completed :result "final answer" :cause nil}
             (headless/exit-verdict 0 [result-line] nil))))
    (testing "an assistant event alone is the final message when no result event"
      (is (= "hello"
             (:result (headless/exit-verdict
                       0 ["{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"hello\"}]}}"]
                       nil)))))
    (testing "a non-zero exit is dead with the stderr tail as its cause"
      (is (= {:exit-code 7 :status :dead :result nil :cause "fatal: model unavailable"}
             (headless/exit-verdict 7 [] "fatal: model unavailable"))))
    (testing "exit 0 that reports is_error is dead with the result event's cause"
      (is (= :dead (:status (headless/exit-verdict 0 [err-line] nil))))
      (is (= "model refused" (:cause (headless/exit-verdict 0 [err-line] nil)))))
    (testing "exit 0 with no message at all is completed with no result"
      (is (= {:exit-code 0 :status :completed :result nil :cause nil}
             (headless/exit-verdict 0 [] nil))))))

(deftest exit-verdict-cause-falls-back-to-the-exit-code
  (is (= "process exited with code 2"
         (:cause (headless/exit-verdict 2 [] nil))))
  (is (= :dead (:status (headless/exit-verdict 2 [] nil)))))

(deftest a-clean-exit-stores-its-result-and-marks-completed
  (let [ling-id (str "fb3-clean-" (random-uuid))
        task-id (str "task-fb3-clean-" (random-uuid))
        script  (stub-script! (str "fb3-clean-" (random-uuid) ".sh")
                              (str "echo '{\"type\":\"result\",\"is_error\":false,\"result\":\"final answer\"}'\nexit 0"))]
    (with-slave-update-captured
      (fn [updated]
        (headless/spawn-headless! ling-id {:cwd (System/getProperty "java.io.tmpdir")
                                           :claude-cmd script
                                           :task-id task-id
                                           :task "do the thing"
                                           :buffer-capacity 100})
        (let [ev (await-verdict task-id)]
          (is (= "completed" (:status ev)) (pr-str ev))
          (is (= "final answer" (:result ev)) (pr-str ev))
          (is (= ling-id (:slave-id ev))))
        (testing "the row is marked completed, never dead"
          (is (= ling-id (first @updated)))
          (is (= :completed (get-in @updated [1 :slave/status])))
          (is (not (contains? (second @updated) :slave/alive?))))
        (testing "the process is no longer alive"
          (is (false? (:alive? (headless/headless-status ling-id)))))))))

(deftest a-non-zero-exit-marks-dead-with-the-cause
  (let [ling-id (str "fb3-fail-" (random-uuid))
        task-id (str "task-fb3-fail-" (random-uuid))
        script  (stub-script! (str "fb3-fail-" (random-uuid) ".sh")
                              "echo 'fatal: model unavailable' >&2\nexit 7")]
    (with-slave-update-captured
      (fn [updated]
        (headless/spawn-headless! ling-id {:cwd (System/getProperty "java.io.tmpdir")
                                           :claude-cmd script
                                           :task-id task-id
                                           :task "do the thing"
                                           :buffer-capacity 100})
        (let [ev (await-verdict task-id)]
          (is (= "error" (:status ev)) (pr-str ev))
          (is (= "fatal: model unavailable" (:error ev)) (pr-str ev))
          (is (= "fatal: model unavailable" (:result ev)) (pr-str ev)))
        (testing "the row is marked dead, not alive, with the cause"
          (is (= :dead (get-in @updated [1 :slave/status])))
          (is (false? (get-in @updated [1 :slave/alive?])))
          (is (= "fatal: model unavailable" (get-in @updated [1 :ling/error-message]))))))))

(deftest a-spawn-with-a-task-registers-a-collectable-task-id
  (let [ling-id (str "fb3-collect-" (random-uuid))
        script  (stub-script! (str "fb3-collect-" (random-uuid) ".sh")
                              "echo '{\"type\":\"result\",\"is_error\":false,\"result\":\"collected\"}'\nexit 0")]
    (headless/spawn-headless! ling-id {:cwd (System/getProperty "java.io.tmpdir")
                                       :claude-cmd script
                                       :task "do the thing"
                                       :buffer-capacity 100})
    (let [entry (.get ^java.util.concurrent.ConcurrentHashMap @#'headless/process-registry ling-id)
          task-id (:task-id entry)]
      (is (string? task-id) "the spawn minted a task id")
      (is (channel/dispatched-task? task-id) "collect recognizes the task id as dispatched")
      (let [ev (await-verdict task-id)]
        (is (= "completed" (:status ev)) (pr-str ev))
        (is (= "collected" (:result ev)) (pr-str ev))))))

(deftest a-dead-entry-does-not-refuse-the-name
  (let [ling-id (str "fb3-reuse-" (random-uuid))
        script  (stub-script! (str "fb3-reuse-" (random-uuid) ".sh") "exit 0")]
    (headless/spawn-headless! ling-id {:cwd (System/getProperty "java.io.tmpdir")
                                       :claude-cmd script
                                       :buffer-capacity 100})
    ;; wait for the stub to exit, without waiting for the monitor to classify
    (Thread/sleep 300)
    (is (false? (:alive? (headless/headless-status ling-id))))
    (testing "spawning the same name again replaces the dead row instead of refusing"
      (let [res (headless/spawn-headless! ling-id {:cwd (System/getProperty "java.io.tmpdir")
                                                    :claude-cmd script
                                                    :buffer-capacity 100})]
        (is (= ling-id (:ling-id res)))
        (is (pos? (:pid res)))))))
