(ns hive-mcp.await.wake-attempt-test
  "What a wake does when something else happens during its attempt: its save is
   interrupted or fails, the wait is cancelled, or somebody resumes the run by
   hand. A wake is never lost, and one run never gets two successors."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.await.ports :as ports]
            [hive-mcp.await.registry :as registry]
            [hive-mcp.await.resumers.hive-agent-run :as har]
            [hive-mcp.await.sources.manual :as manual]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.tools.consolidated.agent :as agent-tool]
            [hive-spi.swarm.agent :as spi-agent]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private started
  ;; The names of the lings the spawn double started, in order.
  (atom []))

(def ^:private ended
  ;; The names of the lings that were ended again.
  (atom []))

(def ^:private on-spawn
  ;; Called with the spawn params before the double starts its ling. A map it
  ;; answers is the answer of the spawn, and no ling starts.
  (atom nil))

(defn- answer [m] {:type "text" :text (json/write-str m)})

(defn- spawn-double [{:keys [name] :as params}]
  (let [said (@on-spawn params)]
    (if (map? said)
      said
      (do (swap! started conj name)
          (answer {:success true :agent-id name})))))

(defn- end-double [{:keys [agent_id]}]
  (swap! ended conj agent_id)
  (answer {:killed? true :id agent_id}))

(use-fixtures :each
  (fn [t]
    (let [gate (ext/get-extension :await/wake-gate)]
      (reset! started [])
      (reset! ended [])
      (reset! on-spawn (constantly nil))
      (reset! har/spawn-fn spawn-double)
      (reset! har/end-fn end-double)
      (ext/deregister! :await/wake-gate)
      (try (t)
           (finally
             (reset! har/spawn-fn nil)
             (reset! har/end-fn nil)
             (if gate
               (ext/register! :await/wake-gate gate)
               (ext/deregister! :await/wake-gate)))))))

(defn- wait-until [pred]
  (let [end (+ (System/currentTimeMillis) 10000)]
    (loop []
      (or (pred)
          (when (< (System/currentTimeMillis) end)
            (Thread/sleep 10)
            (recur))))))

(defn- temp-path []
  (str (io/file (.toFile (java.nio.file.Files/createTempDirectory
                          "await-attempt" (make-array java.nio.file.attribute.FileAttribute 0)))
                "registry.edn")))

(defn- registry-on [path]
  (doto (assoc (registry/make-registry path {:max-attempts 3}) :ask-again-ms 20)
    (registry/init!)))

(defn- with-registry
  ([f] (with-registry (temp-path) f))
  ([path f]
   (let [reg (registry-on path)]
     (try (f reg) (finally (registry/shutdown! reg))))))

(defn- after-a-crash
  "Call `f` with the registry a host finds that starts again on what `reg` has on
   disk right now."
  [reg f]
  (let [path (temp-path)]
    (io/copy (io/file (:path reg)) (io/file path))
    (with-registry path f)))

(defn- park! [reg id]
  (registry/create! reg {:id id
                         :owner {:kind :hive-agent-run :ling-id id :cwd "/tmp"}
                         :subscription {:type :manual}})
  (registry/arm! reg id (str "run-" id)))

(defn- wake! [id] (manual/fire! {} id))

(defn- end-of [reg id] ((juxt :status :successor) (registry/lookup reg id)))

(defn- on-disk [reg id]
  ((juxt :status :successor) (get (registry/read-awaiters (:path reg)) id)))

;; --- a save that is interrupted, and one that fails ---

(deftest a-save-ignores-an-interrupt
  (let [path (temp-path)
        a    {:id "s1" :owner {:kind :hive-agent-run} :subscription {:type :manual}
              :deadline nil :prompt nil :status :waking}]
    (is (= [path true]
           @(future (.interrupt (Thread/currentThread))
                    [(try (registry/write-awaiters! path {"s1" a}) (catch Throwable t (class t)))
                     (Thread/interrupted)]))
        "it is written, and the thread still knows that it was interrupted")
    (is (= {"s1" a} (registry/read-awaiters path)))))

(deftest a-wake-survives-an-interrupt-during-its-save
  (testing "of the thread that brings the event"
    (with-registry
      (fn [reg]
        (park! reg "i1")
        @(future (.interrupt (Thread/currentThread))
                 (try (wake! "i1") (catch Throwable _ nil)))
        (is (wait-until #(= [:woken "i1-wg1"] (end-of reg "i1"))))
        (is (= ["i1-wg1"] @started)))))
  (testing "of the thread that resumes"
    (reset! started [])
    (ext/register! :await/wake-gate (fn [_] (.interrupt (Thread/currentThread)) nil))
    (with-registry
      (fn [reg]
        (park! reg "i2")
        (wake! "i2")
        (is (wait-until #(= [:woken "i2-wg1"] (end-of reg "i2"))))
        (is (= ["i2-wg1"] @started))))))

(deftest a-wake-that-cannot-be-saved-goes-once-it-can
  (with-registry
    (fn [reg]
      (park! reg "f1")
      (let [file       (io/file (:path reg))
            in-the-way (io/file file "in-the-way")]
        ;; nothing can be moved over a directory that is not empty
        (.delete file)
        (.mkdirs in-the-way)
        (try (wake! "f1") (catch Throwable _ nil))
        (Thread/sleep 300)
        (is (= [] @started) "no attempt runs whose number is not on disk")
        (is (= :waking (:status (registry/lookup reg "f1"))))
        (.delete in-the-way)
        (.delete file)
        (is (wait-until #(= [:woken "f1-wg1"] (end-of reg "f1"))))
        (is (= 1 (:attempt (registry/lookup reg "f1"))) "and none was spent on it")
        (is (wait-until #(= [:woken "f1-wg1"] (on-disk reg "f1"))))
        (is (= ["f1-wg1"] @started))))))

(deftest a-registry-that-is-shut-down-saves-nothing-later
  (let [reg   (registry-on (temp-path))
        asked (promise)
        over  (atom false)]
    (reset! on-spawn (fn [_]
                       (deliver asked true)
                       (try (Thread/sleep 10000) (catch InterruptedException _shut-down nil))
                       (Thread/sleep 200)
                       (reset! over true)
                       {:success false}))
    (park! reg "d1")
    (wake! "d1")
    (is (deref asked 10000 false))
    (registry/shutdown! reg)
    (is (true? @over) "the resume it interrupted has ended")
    (is (= [:waking nil] (on-disk reg "d1")) "so the next host tries again")))

;; --- a cancel during the attempt ---

(defn- at-the-boundary
  "A spawn that runs the real last step before a ling starts."
  [params]
  (try
    (#'spawn/spawn-at-boundary!
     {:params      params
      :routed-opts {}
      :ling-agent  (reify spi-agent/IAgent
                     (spawn! [_ _] (swap! started conj (:name params)) (:name params))
                     (dispatch! [_ _]) (status [_]) (kill! [_]) (agent-type [_] :ling)
                     (can-chain-tools? [_] true) (claims [_]) (claim-files! [_ _ _])
                     (release-claims! [_]))})
    {:success true}
    (catch Exception e {:isError true :text (ex-message e)})))

(deftest a-ling-whose-wait-was-cancelled-does-not-start
  (with-registry
    (fn [reg]
      (reset! on-spawn (fn [params]
                         (registry/cancel! reg "c1")
                         (at-the-boundary params)))
      (park! reg "c1")
      (wake! "c1")
      (is (wait-until #(registry/resume-result reg "c1")))
      (is (= [] @started))
      (is (= [] @ended) "so there is none to end")
      (is (= [:cancelled nil] (end-of reg "c1")))
      (testing "a wake that is still wanted starts, and so does a spawn that is no wake"
        (reset! on-spawn at-the-boundary)
        (park! reg "c2")
        (wake! "c2")
        (is (wait-until #(= [:woken "c2-wg1"] (end-of reg "c2"))))
        (is (= {:success true} (at-the-boundary {:name "c1-wg1"})))
        (is (= ["c2-wg1" "c1-wg1"] @started))))))

(deftest a-ling-that-started-for-a-cancelled-wait-is-ended
  (with-registry
    (fn [reg]
      (reset! on-spawn (fn [_] (registry/cancel! reg "c3") nil))
      (park! reg "c3")
      (wake! "c3")
      (is (wait-until #(registry/resume-result reg "c3")))
      (is (= ["c3-wg1"] @started @ended))
      (is (= [:cancelled nil] (end-of reg "c3") (on-disk reg "c3")))
      (is (false? (:ok? (registry/resume-result reg "c3"))))
      (testing "one that cannot be ended is named"
        (reset! har/end-fn (constantly {:isError true :text "no such agent"}))
        (reset! on-spawn (fn [_] (registry/cancel! reg "c4") nil))
        (park! reg "c4")
        (wake! "c4")
        (is (wait-until #(registry/resume-result reg "c4")))
        (let [{:keys [ok? error]} (registry/resume-result reg "c4")]
          (is (false? ok?))
          (is (str/includes? error "c4-wg1"))
          (is (str/includes? error "no such agent")))))))

(deftest what-counts-as-an-ended-ling
  (let [end! #(ports/end-successor! {:kind :hive-agent-run} "x-wg1")]
    (reset! har/end-fn (constantly (answer {:killed? true})))
    (is (true? (end!)))
    (reset! har/end-fn (constantly (answer {:killed? false :aborted? true :state "aborting"})))
    (is (true? (end!)) "it finishes its turn and is gone")
    (reset! har/end-fn (constantly (answer {:killed? false})))
    (is (thrown? clojure.lang.ExceptionInfo (end!))))
  (is (nil? (ports/end-successor! {:kind :journal} "x-wg1")) "a kind that starts no ling"))

;; --- a resume by hand ---

(defn- by-hand!
  "The answer, read, to the `agent spawn` `params` (or of a ling by-hand that
   resumes the run `params` names), with `spawn!` as the spawn path."
  [reg params spawn!]
  (let [params (if (string? params) {:name "by-hand" :resume {:run_id params}} params)
        {:keys [isError text]} (agent-tool/spawn-in-place-of-wake! reg params spawn!)]
    (if isError {:refused text} (json/read-str text :key-fn keyword))))

(deftest a-wake-that-comes-while-its-run-is-resumed-by-hand-starts-nobody
  (with-registry
    (fn [reg]
      (park! reg "h1")
      (let [during (atom nil)
            res    (by-hand! reg "run-h1"
                             (fn []
                               (wake! "h1")
                               (wait-until #(:waiting (registry/resume-result reg "h1")))
                               (Thread/sleep 100)
                               (reset! during [(end-of reg "h1") (on-disk reg "h1") @started])
                               (answer {:success true :agent-id "by-hand"})))]
        (is (= [[:waking nil] [:waking nil] []] @during))
        (is (= ["h1"] (:superseded-awaiters res)))
        (is (= [:woken "by-hand"] (end-of reg "h1") (on-disk reg "h1")))
        (Thread/sleep 100)
        (is (= [] @started))))))

(deftest a-resume-by-hand-that-starts-nobody-gives-the-run-back-to-its-wake
  (doseq [[id spawn!] {"r1" #(answer {:success false :deferred true})
                       "r2" (constantly {:isError true :type "text" :text "no such model"})
                       "r3" #(throw (ex-info "boom" {}))}]
    (reset! started [])
    (with-registry
      (fn [reg]
        (park! reg id)
        (try (by-hand! reg (str "run-" id) (fn [] (wake! id) (Thread/sleep 50) (spawn!)))
             (catch clojure.lang.ExceptionInfo e (is (= "boom" (ex-message e)))))
        (is (wait-until #(= [:woken (str id "-wg1")] (end-of reg id))) id)
        (is (= [(str id "-wg1")] @started))))))

(deftest a-run-is-not-resumed-by-hand-while-its-wake-starts-a-ling
  (with-registry
    (fn [reg]
      (let [asked  (promise)
            go     (promise)
            spawns (atom 0)
            hand!  #(by-hand! reg "run-w1" (fn []
                                             (swap! spawns inc)
                                             (answer {:success true :agent-id "by-hand"})))]
        (reset! on-spawn (fn [_] (deliver asked true) (deref go 10000 nil)))
        (park! reg "w1")
        (wake! "w1")
        (is (deref asked 10000 false))
        (is (str/includes? (str (:refused (hand!))) "awaiter w1"))
        (is (= 0 @spawns))
        (testing "until the wake starts nobody"
          (deliver go {:success false})
          (is (wait-until #(:give-up? (registry/resume-result reg "w1"))))
          (is (= ["w1"] (:superseded-awaiters (hand!))))
          (is (= [:woken "by-hand"] (end-of reg "w1")))
          (is (= [1 []] [@spawns @started])))))))

(deftest two-resumes-by-hand-of-one-run-start-one-ling
  (with-registry
    (fn [reg]
      (park! reg "t1")
      (let [other (atom nil)]
        (by-hand! reg "run-t1"
                  (fn []
                    (reset! other (by-hand! reg "run-t1" #(answer {:success true :agent-id "other"})))
                    (answer {:success true :agent-id "by-hand"})))
        (is (str/includes? (str (:refused @other)) "by-hand") "the refusal names the first")
        (is (= [:woken "by-hand"] (end-of reg "t1")))))))

(deftest a-fork-a-plan-and-an-unknown-run-reserve-nothing
  (with-registry
    (fn [reg]
      (park! reg "n1")
      (doseq [params [{:resume {:run_id "run-n1" :at {:turn 3}}}
                      {:resume {:run_id "run-n1"} :dry_run true}
                      {:resume {:run_id "run-other"}}
                      {:task "no resume"}]]
        (by-hand! reg params (fn []
                               (is (nil? (:by-hand (registry/lookup reg "n1"))) (pr-str params))
                               (answer {:success false}))))
      (is (= {:success true} (by-hand! nil "run-n1" #(answer {:success true})))
          "a host with no registry up spawns as it is asked"))))

(deftest a-restart-starts-no-second-successor-of-a-run-resumed-by-hand
  (testing "whose ling was just being started"
    (with-registry
      (fn [reg]
        (park! reg "b1")
        (is (= {:reserved ["b1"]} (registry/reserve! reg "run-b1" "by-hand")))
        (after-a-crash reg
                       (fn [again]
                         (is (= [:woken "by-hand"] (end-of again "b1") (on-disk again "b1")))
                         (is (nil? (registry/deliver! again "b1" {:reason :event}))))))))
  (testing "while an attempt of its wake ran"
    (with-registry
      (fn [reg]
        (let [asked (promise) go (promise)]
          (reset! on-spawn (fn [_] (deliver asked true) (deref go 10000 nil) {:success false}))
          (park! reg "b2")
          (wake! "b2")
          (is (deref asked 10000 false))
          (registry/supersede! reg "run-b2" "by-hand")
          (after-a-crash reg
                         (fn [again]
                           (is (= [:woken "by-hand"] (end-of again "b2")))
                           (Thread/sleep 500)
                           (is (= [] @started))))
          (deliver go true))))))
