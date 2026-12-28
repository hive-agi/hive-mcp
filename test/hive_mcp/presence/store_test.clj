(ns hive-mcp.presence.store-test
  "The adapter contract shared by in-memory and JetStream KV stores."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.presence.domain :as domain]
            [hive-mcp.presence.store :as store]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private t0 #inst "2026-12-01T12:00:00.000-00:00")

(defn presence-store-contract
  "Run the exact same behavioral assertions against any PresenceStore adapter."
  [adapter]
  (let [card-a (domain/card {:inbox "coordinator-a" :agent-id "coordinator:a"
                             :title "Working" :owns ["hive-mcp"]
                             :cwd "/work/a" :updated-at t0})
        card-b (domain/card {:inbox "coordinator-b" :agent-id "coordinator:b"
                             :title nil :owns [] :updated-at t0})
        replacement (assoc card-a :title "Updated")]
    (testing "fetch and remove are nil for absent cards"
      (is (nil? (store/fetch adapter (:inbox card-a))))
      (is (nil? (store/remove! adapter (:inbox card-a)))))
    (testing "put replaces by canonical inbox and returns the stored card"
      (is (= card-a (store/put! adapter card-a)))
      (is (= card-a (store/fetch adapter (:inbox card-a))))
      (is (= replacement (store/put! adapter replacement)))
      (is (= replacement (store/fetch adapter (:inbox card-a)))))
    (testing "all returns the current cards"
      (is (= #{replacement card-b}
             (set (concat (store/all adapter)
                          [(store/put! adapter card-b)])))))
    (testing "remove returns the last card and is idempotent"
      (is (= replacement (store/remove! adapter (:inbox card-a))))
      (is (nil? (store/fetch adapter (:inbox card-a))))
      (is (nil? (store/remove! adapter (:inbox card-a))))
      (is (= [card-b] (vec (store/all adapter)))))))

(deftest atom-store-contract
  (presence-store-contract (store/atom-store)))

(deftest default-store-is-lazy-and-call-time-selectable
  (let [original (store/install-default! nil)
        isolated (store/atom-store)]
    (try
      (is (identical? original (store/store)))
      (store/with-store isolated
        #(do (store/put-card! (domain/card {:inbox "bound"
                                            :agent-id "coordinator:bound"
                                            :updated-at t0}))
             (is (= "bound" (:inbox (store/fetch-card "bound"))))))
      (is (nil? (store/fetch-card "bound")))
      (finally (store/install-default! nil)))))
