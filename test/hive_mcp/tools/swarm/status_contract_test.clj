(ns hive-mcp.tools.swarm.status-contract-test
  "Contract facets for swarm status: the lings formatter over both input
   shapes, and the host-less refusals of broadcast / presets / status."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.swarm.core :as core]
            [hive-mcp.tools.swarm.status :as sts]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :as golden]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(deftrifecta-from-schema registry-lings-gain-an-age
  #'sts/format-lings-for-response
  {:in [:cat [:map-of [:enum "a" "b"] [:map [:name [:enum "x" "y"]]
                                       [:spawned-at [:int {:min 0 :max 1000}]]]]]
   :out [:map-of :string [:map [:age-minutes :int]]]
   :rel (fn [[lings] out]
          (and (= (set (keys lings)) (set (keys out)))
               (every? (fn [[k v]] (= (:name v) (get-in lings [k :name]))) out)))
   :num-tests 100})

(defn- reply-shape
  "The stable shape of a hostless reply: whether it is an error and the keys
   its JSON body carries, sorted. The body TEXT is a JSON object whose key
   order is not contractual, so the golden pins the keys, not the bytes."
  [resp]
  {:isError (boolean (:isError resp))
   :keys    (sort (keys (json/read-str (:text resp) :key-fn keyword)))})

(golden/deftest-golden status-hostless-golden
  "test/golden/hive-mcp/tools/swarm/status-hostless.edn"
  {:elisp-list (sts/format-lings-for-response [{:slave_id "s1" :name "n" :status "idle"}])
   :other      (sts/format-lings-for-response "neither")
   :broadcast  (reply-shape (sts/handle-swarm-broadcast {:prompt "x"}))
   ;; the preset list is this host's preset directory: pin the reader with no
   ;; directory, so the golden does not depend on what the checkout ships
   :presets    (sts/headless-presets nil)
   :status     (reply-shape (sts/handle-swarm-status {}))})

(deftest headless-paths-answer-with-no-vessel
  (testing "with no swarm host, status/broadcast/presets answer from this JVM, never 'unavailable'"
    (when-not (core/swarm-addon-available?)
      (doseq [resp [(sts/handle-swarm-status {})
                    (sts/handle-swarm-broadcast {:prompt "x"})
                    (sts/handle-swarm-list-presets {})]]
        (is (not (re-find #"Swarm host unavailable" (:text resp))))))))

(deftest no-host-means-no-elisp-lings
  (when-not (core/swarm-addon-available?)
    (is (nil? (sts/query-elisp-lings)))))
