(ns hive-mcp.await.forward-test
  "A dispatch to a parked ling's old id is kept and handed to its successor
   (friction 20261124143646-36d6a823, second half)."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.await.domain :as domain]
            [hive-mcp.await.forward :as forward]
            [hive-mcp.await.registry :as registry]
            [hive-mcp.await.resumers.hive-agent-run :as har]
            [hive-mcp.await.sources.manual]
            [hive-mcp.tools.agent.dispatch :as dispatch]
            [hive-mcp.transport.delivery :as delivery]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- wait-until [ms pred]
  (let [end (+ (System/currentTimeMillis) ms)]
    (loop []
      (let [v (pred)]
        (if (or v (> (System/currentTimeMillis) end)) v (do (Thread/sleep 10) (recur)))))))

(defn- with-temp-registry [f]
  (let [d   (.toFile (java.nio.file.Files/createTempDirectory
                      "await-fwd" (make-array java.nio.file.attribute.FileAttribute 0)))
        reg (registry/make-registry (str (io/file d "registry.edn")))]
    (registry/init! reg)
    (try (f reg d)
         (finally (registry/shutdown! reg)))))

(defn- park!
  "An armed :hive-agent-run awaiter of ling `ling`, parked like a 429 park."
  [reg d id ling]
  (registry/create! reg {:id id
                         :owner {:kind :hive-agent-run :ling-id ling :cwd (str d)}
                         :subscription {:type :manual :filter {:to ling}}
                         :prompt "resume"})
  (registry/arm! reg id (str "run-" id)))

(deftest route-is-pure-over-the-awaiters
  (let [a (fn [status & {:as more}]
            (merge {:id (str status) :status status :created 1
                    :owner {:kind :hive-agent-run :ling-id "L"}} more))]
    (is (nil? (forward/route [(a :pending)] "L")) "a pending awaiter: the ling is still running")
    (is (nil? (forward/route [(a :armed)] "other")))
    (is (= {:op :record :awaiter-id ":armed"} (forward/route [(a :armed)] "L")))
    (is (= :record (:op (forward/route [(a :waking)] "L"))))
    (is (= :full (:op (forward/route [(a :armed :forwarded (vec (repeat domain/max-forwarded
                                                                       {:prompt "p" :at 1})))]
                                     "L"))))
    (is (= {:op :redirect :to "L-wg1" :awaiter-id ":woken"}
           (forward/route [(a :woken :successor "L-wg1")] "L")))
    (is (nil? (forward/route [(a :woken)] "L")) "a woken awaiter with no recorded successor")))

(deftest a-dispatch-while-parked-reaches-the-successor-prompt
  (with-temp-registry
    (fn [reg d]
      (let [spawned (atom [])]
        (reset! har/spawn-fn (fn [params] (swap! spawned conj params) {:success true}))
        (try
          (park! reg d "aw1" "ling-x")
          (is (= {:op :recorded :awaiter-id "aw1"}
                 (forward/forward! reg {:agent_id "ling-x" :prompt "also run the linter"
                                        :files ["a.clj"]})))
          (is (= {:op :recorded :awaiter-id "aw1"}
                 (forward/forward! reg {:agent_id "ling-x" :prompt "and rebase"})))
          (is (= 2 (count (:forwarded (registry/lookup reg "aw1")))))
          (is (nil? (forward/forward! reg {:agent_id "someone-else" :prompt "x"})))
          (registry/deliver! reg "aw1" {:reason :event :at 1})
          (is (wait-until 3000 #(= :woken (:status (registry/lookup reg "aw1")))))
          (let [prompt (get-in (first @spawned) [:resume :prompt])]
            (is (str/includes? prompt "also run the linter"))
            (is (str/includes? prompt "and rebase"))
            (is (< (str/index-of prompt "also run the linter")
                   (str/index-of prompt "and rebase")) "oldest first"))
          (is (= (:name (first @spawned)) (:successor (registry/lookup reg "aw1"))))
          (testing "after the wake a dispatch to the old id is redirected"
            (is (= {:op :redirect :awaiter-id "aw1" :to (:name (first @spawned))}
                   (forward/forward! reg {:agent_id "ling-x" :prompt "later"}))))
          (finally (reset! har/spawn-fn nil)))))))

(deftest a-dispatch-during-the-resume-is-redelivered
  (with-temp-registry
    (fn [reg d]
      (let [late (atom [])]
        (try
          (reset! registry/late-forward-sink (fn [succ entries] (swap! late conj [succ entries])))
          ;; the resume spawn is when a dispatch can still arrive: the prompt is built already
          (reset! har/spawn-fn (fn [_]
                                 (forward/forward! reg {:agent_id "ling-y" :prompt "during resume"})
                                 {:success true}))
          (park! reg d "aw2" "ling-y")
          (registry/deliver! reg "aw2" {:reason :event :at 1})
          (is (wait-until 3000 #(= :woken (:status (registry/lookup reg "aw2")))))
          (is (wait-until 1000 #(seq @late)))
          (is (= (:successor (registry/lookup reg "aw2")) (ffirst @late)))
          (is (str/starts-with? (ffirst @late) "ling-y"))
          (is (= ["during resume"] (mapv :prompt (second (first @late)))))
          (finally (reset! har/spawn-fn nil)
                   (reset! registry/late-forward-sink forward/late-deliver!)))))))

(deftest a-pending-awaiter-keeps-nothing
  (with-temp-registry
    (fn [reg d]
      (registry/create! reg {:id "aw3" :owner {:kind :hive-agent-run :ling-id "ling-z" :cwd (str d)}
                             :subscription {:type :manual :filter {:to "ling-z"}}})
      (is (nil? (registry/record-forward! reg "aw3" {:prompt "p" :at 1})))
      (is (nil? (forward/forward! reg {:agent_id "ling-z" :prompt "p"}))))))

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))

(deftest agent-dispatch-records-then-redirects
  (with-temp-registry
    (fn [reg d]
      (let [delivered (atom [])]
        (with-redefs [registry/current-registry (constantly reg)
                      delivery/deliver! (fn [op] (swap! delivered conj op)
                                          {:ok {:value {} :via :stub}})]
          (reset! har/spawn-fn (fn [_] {:success true}))
          (try
            (park! reg d "aw4" "ling-q")
            (let [resp (dispatch/handle-dispatch {:agent_id "ling-q" :prompt "do b"})]
              (is (not (:isError resp)))
              (is (true? (:forwarded (body resp))))
              (is (empty? @delivered) "a parked ling is not delivered to"))
            (registry/deliver! reg "aw4" {:reason :event :at 1})
            (is (wait-until 3000 #(= :woken (:status (registry/lookup reg "aw4")))))
            (let [resp (dispatch/handle-dispatch {:agent_id "ling-q" :prompt "do c"})]
              (is (not (:isError resp)))
              (is (= [(:successor (registry/lookup reg "aw4"))] (mapv :to @delivered))
                  "redirected to the successor"))
            (finally (reset! har/spawn-fn nil))))))))
