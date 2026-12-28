(ns hive-mcp.presence.nats-kv-live-test
  "JetStream KV PresenceStore contract against a throwaway local NATS server.
   Skipped unless Docker is available; never targets an operator broker."
  (:require [clojure.test :refer [deftest is]]
            [clojure.java.shell :as sh]
            [hive-mcp.presence.adapters.nats-kv :as nats-kv]
            [hive-mcp.presence.store-test :as store-test])
  (:import [io.nats.client Nats]
           [java.net ServerSocket InetAddress]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- free-port []
  (with-open [socket (ServerSocket. 0 0 (InetAddress/getLoopbackAddress))]
    (.getLocalPort socket)))

(defn- docker? []
  (try (zero? (:exit (sh/sh "docker" "info" "--format" "{{.ID}}")))
       (catch Exception _ false)))

(defn- connect-when-up [url timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (or (try (Nats/connect ^String url) (catch Exception _ nil))
          (when (< (System/currentTimeMillis) deadline)
            (Thread/sleep 100)
            (recur))))))

(defn with-broker [f]
  (if-not (docker?)
    (println "SKIP: docker unavailable")
    (let [port (free-port)
          container (str "hive-test-presence-" port)
          url (str "nats://127.0.0.1:" port)]
      (try
        (let [{:keys [exit]} (sh/sh "docker" "run" "-d" "--name" container
                                    "-p" (str "127.0.0.1:" port ":4222")
                                    "nats:2.10-alpine" "-js")]
          (when-not (zero? exit)
            (throw (ex-info "could not start throwaway NATS container"
                            {:container container}))))
        (with-open [conn (connect-when-up url 15000)]
          (when-not conn
            (throw (ex-info "throwaway NATS container did not become ready"
                            {:container container})))
          (f conn))
        (finally
          (sh/sh "docker" "rm" "-f" container))))))

(deftest ^:e2e nats-kv-presence-store-contract
  (with-broker
    (fn [conn]
      (let [store (nats-kv/nats-store conn
                                      {:bucket (str "HIVE_PRESENCE_TEST_"
                                                    (subs (str (random-uuid)) 0 8))
                                       :ttl-ms 60000})]
        (store-test/presence-store-contract store)))))
