(ns hive-mcp.nats.session-mailbox-durability-test
  "Card 20261130130647-63ca4e28 items 1 and 2: undelivered mail survives a
   host restart, and a session's listener is released when the session goes
   idle. The listener is the real hive-mcp.nats.inbox-consumer/consume! over
   an in-test broker with JetStream's explicit-ack semantics: a message
   fetched and not acked is redelivered after the ack wait, a nak'd one at
   once. A restart is the mailbox state dropped WITHOUT a nak, the way a
   dying JVM drops it. No NATS, no with-redefs."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.channel.blocks :as blocks]
            [hive-mcp.nats.inbox-consumer :as ic]
            [hive-mcp.nats.session-mailbox :as mb]
            [hive-mcp.spi.session :as session]
            [malli.instrument :as mi]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private ack-wait-ms 150)

(defn- broker
  "One durable: a message stays until acked. Fetched, it is in flight until
   acked, nak'd (fetchable again now) or its ack wait runs out (fetchable
   again then)."
  []
  (let [q*      (atom (sorted-map))   ; seq -> msg
        flight* (atom {})             ; seq -> redeliver-at ms
        acked*  (atom [])
        naks*   (atom 0)
        seq*    (atom 0)
        now     #(System/currentTimeMillis)]
    {:q* q* :acked* acked* :naks* naks*
     :send!  (fn [body]
               (let [s (swap! seq* inc)]
                 (swap! q* assoc s {:seq s :id (str "m-" s) :from "coordinator-bc9c6e20"
                                    :body body :ts s})
                 s))
     :arm!   (fn [_] {:armed? true})
     :source (fn [_ {:keys [n wait-ms]}]
               (let [t     (now)
                     ready (->> (vals @q*)
                                (remove #(when-let [at (get @flight* (:seq %))] (< t at)))
                                (take n) vec)]
                 (if (empty? ready)
                   (do (Thread/sleep (long (min 10 (or wait-ms 10)))) [])
                   (do (swap! flight* into (map (fn [m] [(:seq m) (+ t ack-wait-ms)]) ready))
                       (mapv (fn [{s :seq :as msg}]
                               {:message msg
                                :ack! (fn [] (swap! q* dissoc s) (swap! flight* dissoc s)
                                        (swap! acked* conj s) true)
                                :nak! (fn [] (swap! naks* inc) (swap! flight* dissoc s) true)})
                             ready)))))}))

(def ^:dynamic *broker* nil)

(defn- consume-port [b]
  (fn [id handler _opts]
    (ic/consume! id handler {:source (:source b) :arm! (:arm! b)
                             :wait-ms 10 :retry-ms 10 :nak-ms 10})))

(def ^:private contracted
  [(mi/-filter-ns 'hive-mcp.nats.session-mailbox 'hive-mcp.spi.session)])

(use-fixtures :each
  (fn [t]
    (let [b (broker)]
      (mi/instrument! {:filters contracted})
      (session/install! session/noop)
      (try
        (mb/with-ports {:consume (consume-port b)}
          (fn []
            (mb/install!)
            (binding [*broker* b] (t))))
        (finally
          (doseq [id (session/known-sessions)] (session/record-session-end! id :test))
          (mb/uninstall!)
          (ic/stop-all!)
          (session/uninstall!)
          (mi/unstrument! {:filters contracted}))))))

(def caller "coordinator:ef0b5cd5")
(def inbox  "coordinator-ef0b5cd5")

(defn- wait-until [pred ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (while (and (not (pred)) (< (System/currentTimeMillis) deadline)) (Thread/sleep 5))
    (pred)))

(defn- inbox-block [c]
  (some (fn [[tag body]] (when (= "INBOX" tag) body))
        (blocks/render {:caller-id c :tool-name "memory"})))

(defn- pending [] (:pending (mb/status inbox)))

(defn- restart!
  "The host dies: listeners stop, every mailbox is forgotten, and nothing
   is nak'd. The session lifecycle forgets its sessions too."
  []
  (mb/reset-all!)
  (doseq [id (session/known-sessions)]
    (session/remove-session-observer! mb/observer-key)
    (session/record-session-end! id :jvm-death))
  (mb/install!))

(deftest mail-held-by-a-host-that-dies-is-delivered-after-restart
  (session/record-session-start! caller)
  ((:send! *broker*) "survive me")
  (is (wait-until #(= 1 (pending)) 2000) "stored in the mailbox")
  (is (empty? @(:acked* *broker*)) "held: the broker still owns it")
  (is (= 1 (:held (mb/status inbox))))
  (restart!)
  (is (nil? (mb/status inbox)) "the dead host's mailbox is gone")
  (session/record-session-start! caller)
  (is (wait-until #(= 1 (pending)) 2000) "redelivered after the ack wait")
  (let [block (inbox-block caller)]
    (is (str/includes? block "survive me"))
    (is (str/starts-with? block "1 inbox message(s)") "once, not twice"))
  (is (= [1] @(:acked* *broker*)) "acked when the reader took it"))

(deftest taking-mail-acks-it-and-a-redelivery-is-not-shown-again
  (session/record-session-start! caller)
  ((:send! *broker*) "one")
  (is (wait-until #(= 1 (pending)) 2000))
  (Thread/sleep (* 2 ack-wait-ms))
  (is (= 1 (pending)) "redelivered while waiting, stored once")
  (is (= ["one"] (mapv #(get % "body") (mb/take-for-caller! caller))))
  (is (= [1] @(:acked* *broker*)))
  (Thread/sleep (* 2 ack-wait-ms))
  (is (= 0 (pending)) "acked: never redelivered")
  (is (nil? (inbox-block caller))))

(deftest unbinding-gives-held-mail-back-to-the-broker
  (session/record-session-start! caller)
  ((:send! *broker*) "while bound")
  (is (wait-until #(= 1 (pending)) 2000))
  (session/record-session-end! caller :disconnect)
  (is (= 1 @(:naks* *broker*)) "nak'd back, not kept twice")
  (is (= 0 (pending)))
  (is (= [1] (keys @(:q* *broker*))) "the broker is its one keeper")
  (session/record-session-start! caller)
  (is (wait-until #(= 1 (pending)) 2000))
  (is (str/includes? (inbox-block caller) "while bound")))

(deftest an-idle-session-is-ended-and-its-listener-released
  (session/record-session-start! caller)
  (session/record-session-start! "coordinator:12345678")
  (is (= 2 (count (ic/consumers))))
  (let [now (System/currentTimeMillis)]
    (testing "a session active within the idle window is kept"
      (is (= #{} (mb/sweep-idle! now 60000)))
      (is (true? (:bound? (mb/status inbox)))))
    (testing "a parked wait keeps its session alive"
      (let [parked (future (mb/park-for-caller! caller 3000))]
        (is (wait-until #(= :parked (mb/reach-of inbox)) 2000))
        (is (= #{"coordinator:12345678"} (mb/sweep-idle! (+ now 120000) 60000)))
        (is (true? (:bound? (mb/status inbox))))
        ((:send! *broker*) "wake")
        (is (true? (deref parked 2000 ::timeout)))))
    (testing "idle and not parked: ended, listener released"
      (is (= #{caller} (mb/sweep-idle! (+ now 120000) 60000)))
      (is (false? (:bound? (mb/status inbox))))
      (is (empty? (ic/consumers)) "no listener left")
      (is (not (contains? (session/known-sessions) caller))))
    (testing "the session's next call binds it again"
      (session/record-session-start! caller)
      (is (true? (:bound? (mb/status inbox))))
      (is (wait-until #(= 1 (pending)) 2000) "the nak'd mail comes back")
      (is (str/includes? (inbox-block caller) "wake")))))

(deftest idle-sessions-reads-the-last-request
  (session/record-session-start! "coordinator:aaaaaaaa")
  (let [now (System/currentTimeMillis)]
    (is (= #{} (session/idle-sessions now 60000)))
    (is (= #{"coordinator:aaaaaaaa"} (session/idle-sessions (+ now 60000) 60000)))
    (session/record-session-end! "coordinator:aaaaaaaa" :test)
    (is (= #{} (session/idle-sessions (+ now 60000) 60000)) "an ended session is not idle")))
