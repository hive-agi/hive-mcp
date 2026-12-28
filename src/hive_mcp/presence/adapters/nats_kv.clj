(ns hive-mcp.presence.adapters.nats-kv
  "JetStream KV PresenceStore. The bucket TTL is the presence liveness TTL,
   so coordinator cards expire when their publisher disappears."
  (:require [clojure.edn :as edn]
            [hive-mcp.presence.store :as store]
            [hive-mcp.presence.domain :as domain]
            [malli.core :as m])
  (:import [io.nats.client Connection KeyValue JetStreamApiException]
           [io.nats.client.api KeyValueConfiguration KeyValueOperation]
           [java.time Duration Instant]
           [java.util Date]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def default-bucket "HIVE_PRESENCE")
(def default-ttl-ms (* 15 60 1000))
(def ^:private bucket-not-found 10059)
(def ^:private key-not-found 10037)

(defn encode-card [card]
  (update card :updated-at
          (fn [updated-at]
            (cond
              (instance? Instant updated-at) (.toEpochMilli ^Instant updated-at)
              (instance? Date updated-at) (.getTime ^Date updated-at)
              (number? updated-at) (long updated-at)
              :else (throw (ex-info "presence updated-at must be a Date, Instant or epoch millis"
                                    {:updated-at updated-at}))))))

(defn decode-card [card]
  (update card :updated-at #(Date/from (Instant/ofEpochMilli (long %)))))

(m/=> encode-card [:=> [:cat :map] :map])
(m/=> decode-card [:=> [:cat :map] :map])

(defn- kv-not-found? [^JetStreamApiException e]
  (contains? #{bucket-not-found key-not-found} (.getApiErrorCode e)))

(defn- key-value? [^Connection conn bucket]
  (try
    (.getBucketInfo (.keyValueManagement conn) bucket)
    true
    (catch JetStreamApiException e
      (if (kv-not-found? e) false (throw e)))))

(defn ensure-bucket!
  "Create or update the presence bucket with the liveness TTL."
  [^Connection conn bucket ttl-ms]
  (let [config (-> (KeyValueConfiguration/builder bucket)
                   (.description "Coordinator presence cards; bucket TTL is liveness TTL")
                   (.ttl (Duration/ofMillis ttl-ms))
                   (.build))
        manager (.keyValueManagement conn)]
    (if (key-value? conn bucket)
      (.update manager config)
      (.create manager config))
    (.keyValue conn bucket)))

(m/=> ensure-bucket! [:=> [:cat :any :string [:int {:min 1}]] :any])

(defrecord NatsKvPresenceStore [^KeyValue kv]
  store/PresenceStore
  (put! [_ card]
    (.put kv ^String (:inbox card) ^bytes (.getBytes (pr-str (encode-card card)) "UTF-8"))
    card)
  (fetch [_ inbox]
    (try
      (let [entry (.get kv inbox)]
        (when (and entry (= KeyValueOperation/PUT (.getOperation entry)))
          (decode-card (edn/read-string (.getValueAsString entry)))))
      (catch JetStreamApiException e
        (if (kv-not-found? e) nil (throw e)))))
  (all [_]
    (->> (.keys kv)
         (keep (fn [key]
                 (try
                   (let [entry (.get kv ^String key)]
                     (when (and entry (= KeyValueOperation/PUT (.getOperation entry)))
                       (decode-card (edn/read-string (.getValueAsString entry)))))
                   (catch JetStreamApiException e
                     (if (kv-not-found? e) nil (throw e))))))
         vec))
  (remove! [this inbox]
    (let [card (store/fetch this inbox)]
      (when card
        (.delete kv ^String inbox))
      card)))

(defn nats-store
  "Ensure and open a JetStream KV bucket for presence cards."
  ([conn] (nats-store conn {}))
  ([conn {:keys [bucket ttl-ms]
          :or {bucket default-bucket ttl-ms default-ttl-ms}}]
   (->NatsKvPresenceStore (ensure-bucket! conn bucket ttl-ms))))

(m/=> nats-store [:function
                  [:=> [:cat :any] :any]
                  [:=> [:cat :any :map] :any]])

(defn install!
  "Install a NATS KV adapter as the current process default."
  ([conn] (install! conn {}))
  ([conn options]
   (store/install-default! (nats-store conn options))))

(m/=> install! [:function
                [:=> [:cat :any] :any]
                [:=> [:cat :any :map] :any]])
