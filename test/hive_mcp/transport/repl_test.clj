(ns hive-mcp.transport.repl-test
  "The :repl chain: a headless nREPL registers in the JVM-side registry with
   no Emacs, and the chain falls to :emacs-cider only when it cannot start."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-mcp.transport.repl :as rc]
            [hive-mcp.transport.registry :as reg]
            [hive-spi.cider.ports :as cider]
            [hive-spi.cider.registry :as cider-registry]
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

(defn- fake-pool
  "A pool with one warm JVM in /w. CALLS records [verb params]; REFUSAL, when
   given, answers every spawn."
  [calls refusal]
  (let [said (fn [text error?] {:content [{:type "text" :text text}] :isError error?})
        note (fn [verb params answer] (swap! calls conj [verb params]) answer)]
    (reify cider/ICiderPort
      (cider-eval [_ _] (said "" false))
      (cider-doc [_ _] (said "" false))
      (cider-info [_ _] (said "" false))
      (cider-complete [_ _] (said "" false))
      (cider-apropos [_ _] (said "" false))
      (cider-status [_ _] (said "" false))
      (spawn-session [_ p] (note :spawn p (said (or refusal "session") (some? refusal))))
      (connect-session [_ _] (said "" false))
      (list-sessions [_ _]
        (said "[{\"name\":\"p1\",\"port\":40555,\"pid\":77,\"project-dir\":\"/w\"}]" false))
      (kill-session [_ p] (note :kill p (said "closed" false)))
      (kill-all-sessions [_ _] (said "" false))
      (ensure-connected [_ _] (said "" false)))))

(defn- with-pool [port f]
  (cider-registry/register-port! :hive-repl port)
  (try (f) (finally (cider-registry/unregister-port! :hive-repl))))

(deftest a-mounted-pool-serves-the-headless-adapter
  (reg/rebind! {:repl {:chain [:headless-nrepl :emacs-cider]}})
  (let [calls (atom [])]
    (with-pool (fake-pool calls nil)
      (fn []
        (let [out (rc/spawn-repl! {:name "p1" :dir "/w" :aliases ["dev"]})]
          (is (= {:name "p1" :port 40555 :pid 77 :dir "/w" :via :hive-repl}
                 (dissoc (get-in out [:ok :value]) :started-at)))
          (is (= [:spawn {:name "p1" :agent_id "p1" :project_dir "/w" :aliases ["dev"]}]
                 (first @calls)))
          (is (= {:stopped? true} (rc/stop! "p1")))
          (is (= [:kill {:session_name "p1" :agent_id "p1"}] (last @calls))
              "the session closes; no process is signalled here")
          (is (nil? (rc/session "p1"))))))))

(deftest a-refusal-of-the-pool-ends-the-chain
  (reg/rebind! {:repl {:chain [:headless-nrepl :emacs-cider]}})
  (with-pool (fake-pool (atom []) "refused: 4 REPL JVMs run")
    (fn []
      (let [out (rc/spawn-repl! {:name "p2" :dir "/w"})]
        (is (str/includes? (pr-str out) "4 REPL JVMs run"))
        (is (not= :transport/chain-exhausted (:error out)) "no adapter is tried after it")
        (is (nil? (rc/session "p2")))))))
