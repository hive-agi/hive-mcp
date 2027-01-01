(ns hive-mcp.crystal.wrap-give-back-test
  "A wrap takes the created memories out of their buffer before it stores a
   summary of them. When it stores none they wait there again. `session wrap`
   itself is held to this in wrap-caller-scope-test; here are the wrap at the
   end of the process and the native one."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.crystal.chain :as chain]
            [hive-mcp.crystal.core :as crystal]
            [hive-mcp.crystal.fanout :as fan]
            [hive-mcp.crystal.hooks :as hooks]
            [hive-mcp.crystal.persist :as persist]
            [hive-mcp.crystal.recall :as recall]
            [hive-mcp.crystal.synthesis :as synthesis]
            [hive-mcp.crystal.wrap-handler :as wrap-handler]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.tools.memory.scope :as scope]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each
  (fn [t]
    (recall/flush-created-ids!)
    (try
      (with-redefs [scope/get-current-project-id (constantly "proj-a")]
        (t))
      (finally (recall/flush-created-ids!)))))

(def ^:private dir (System/getProperty "java.io.tmpdir"))

(defn- waiting
  "The memories that wait for a wrap after F ran with one of them waiting."
  [f]
  (recall/flush-created-ids!)
  (recall/register-created-id! "mem-1" "proj-a" "note" "coordinator:A")
  (f)
  (mapv :id (recall/get-created-ids)))

(deftest the-wrap-at-the-end-of-the-process-keeps-what-it-could-not-store
  (let [cleared (atom 0)
        ends    (fn [synthesize]
                  (reset! cleared 0)
                  [(waiting #(with-redefs [synthesis/synthesize   synthesize
                                           hooks/clear-harvested! (fn [_ _] (swap! cleared inc))]
                               (#'hooks/on-session-end {:directory dir :reason "test"})))
                   @cleared])]
    (testing "no summary: the memories wait again, and no other row is cleared"
      (is (= [["mem-1"] 0] (ends (fn [_] (throw (ex-info "model down" {}))))))
      (is (= [["mem-1"] 0] (ends (constantly {:error "store down"})))))
    (is (= [[] 1] (ends (constantly {:summary-id "sum-1"}))))))

(deftest the-native-wrap-keeps-what-it-could-not-store
  (let [answer (atom nil)
        wraps  (fn [persist]
                 (waiting #(with-redefs [mem-proto/store-set?          (constantly true)
                                         chain/store-chain             (constantly nil)
                                         crystal/synthesis-delegated?  (constantly false)
                                         fan/synthesize-wraps          (constantly [])
                                         persist/persist-wraps!        persist]
                             (reset! answer (wrap-handler/handle-native-wrap {:directory dir})))))]
    (is (= ["mem-1"] (wraps (constantly {:total 1 :persisted 0 :failed 1 :results []}))))
    (is (= ["mem-1"] (wraps (fn [_] (throw (ex-info "store down" {}))))))
    (is (:isError @answer))
    (is (= [] (wraps (constantly {:total 1 :persisted 1 :failed 0
                                  :results [{:pid "proj-a" :project-id "proj-a" :id "sum-1"
                                             :success? true :error nil}]}))))))

(deftest the-native-wrap-keeps-the-memories-of-the-scopes-it-could-not-store
  (let [report (fn [& stored]
                 (let [results (for [pid ["proj-a" :umbrella]]
                                 {:pid pid :project-id (str pid) :id (when (some #{pid} stored) "sum")
                                  :success? (boolean (some #{pid} stored)) :error nil})]
                   {:total 2 :persisted (count stored) :failed (- 2 (count stored)) :results (vec results)}))
        wraps  (fn [delegated? persisted upgraded]
                 (waiting #(with-redefs [mem-proto/store-set?         (constantly true)
                                         chain/store-chain            (constantly nil)
                                         crystal/synthesis-delegated? (constantly delegated?)
                                         fan/synthesize-wraps         (constantly [])
                                         fan/mechanical-wraps         (constantly [])
                                         persist/persist-wraps!       (constantly persisted)
                                         persist/upgrade-wraps!       (constantly upgraded)]
                             (wrap-handler/handle-native-wrap {:directory dir}))))]
    (is (= ["mem-1"] (wraps false (report :umbrella) nil)) "the scope of the memory was not stored")
    (is (= [] (wraps false (report "proj-a") nil)) "another scope was not stored")
    (testing "a scope whose mechanical wrap is stored is stored, whatever becomes of its synthesis"
      (is (= [] (wraps true (report "proj-a") (report :umbrella))))
      (is (= [] (wraps true (report "proj-a") (report))))
      (is (= ["mem-1"] (wraps true (report :umbrella) (report :umbrella))))
      (is (= [] (wraps true (report :umbrella) (report "proj-a" :umbrella)))))))
