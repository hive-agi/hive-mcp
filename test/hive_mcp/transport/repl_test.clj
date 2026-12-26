(ns hive-mcp.transport.repl-test
  "The :repl chain: a headless nREPL registers in the JVM-side registry with
   no Emacs, and the chain falls to :emacs-cider only when it cannot start."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-mcp.transport.repl :as rc]
            [hive-mcp.transport.registry :as reg]
            [hive-spi.editor.services :as svc]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each
  ;; No :vessel is registered while a test runs, so :emacs-cider is the
  ;; editor-absent case whatever another namespace left registered.
  (fn [f]
    (let [prior (get (svc/registered) :vessel)]
      (svc/unregister-services! :vessel)
      (reg/clear!)
      (try (f)
           (finally
             (reg/clear!)
             (run! rc/stop! (keys (rc/sessions)))
             (when (seq prior) (svc/register-services! :vessel prior)))))))

(def ^:private fake-argv
  ["sh" "-c" "echo 'nREPL server started on port 40123 on host 127.0.0.1'; sleep 30"])

(deftest argv-and-banner
  (is (= ["clojure" "-M:dev-repl"] (rc/command-argv nil)))
  (is (= ["clojure" "-M:test:dev-repl"] (rc/command-argv ["test" "dev-repl"])))
  (is (= 44293 (rc/parse-port "nREPL server started on port 44293 on host 127.0.0.1")))
  (is (nil? (rc/parse-port "WARNING: something")))
  (is (nil? (rc/parse-port nil))))

(deftest start-registers-without-emacs
  (let [out (rc/start! {:name "t1" :dir "/tmp" :argv fake-argv :timeout-ms 10000})
        s   (:ok out)]
    (is (r/ok? out))
    (is (= 40123 (:port s)))
    (is (= s (rc/session "t1")))
    (is (= {:stopped? true} (rc/stop! "t1")))
    (is (nil? (rc/session "t1")))))

(deftest no-banner-is-unavailable-and-not-registered
  (let [out (rc/start! {:name "t2" :dir "/tmp" :argv ["sh" "-c" "echo hi"] :timeout-ms 5000})]
    (is (= :unavailable (:error/kind out)))
    (is (nil? (rc/session "t2")))))

(deftest chain-prefers-headless-and-names-fallback-when-it-fails
  (reg/rebind! {:repl {:chain [:headless-nrepl :emacs-cider]}})
  (testing "headless adapter failing falls to emacs-cider, which says why"
    (let [out (rc/spawn-repl! {:name "t3" :dir "/nonexistent-dir-xyz"})]
      (is (contains? out :error) (pr-str out))
      (is (= :transport/chain-exhausted (:error out)))
      (is (= [:headless-nrepl :emacs-cider] (mapv :adapter (:skipped out)))
          "both failures are named: the headless one is never hidden")
      (is (str/includes? (get-in out [:skipped 0 :error :message] "") "nonexistent-dir-xyz")
          "the headless failure says why"))))
