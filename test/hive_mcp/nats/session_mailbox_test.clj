(ns hive-mcp.nats.session-mailbox-test
  "Push delivery of coordinator inbox mail (hive-mcp.nats.session-mailbox).
   The broker is a stub :consume port: an in-memory stream per inbox that
   hands its backlog to a new listener and every later send to the live one,
   the way the HIVE_INBOX durable does. No with-redefs."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.channel.blocks :as blocks]
            [hive-mcp.nats.inbox :as inbox-store]
            [hive-mcp.tools.consolidated.inbox :as tool]
            [hive-mcp.nats.session-mailbox :as mb]
            [hive-mcp.spi.session :as session]
            [malli.instrument :as mi]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn- stub-broker
  "{:consume port, :send! (fn [inbox mail]), :consumes atom, :stops atom}.
   Mail sent while no listener runs is kept and handed to the next one
   (stored-then-pushed); a listener's handler takes each message once."
  []
  (let [stream   (atom {})   ; inbox -> [mail]
        cursor   (atom {})   ; inbox -> index handed so far
        live     (atom {})   ; inbox -> handler
        consumes (atom 0)
        stops    (atom 0)
        seq*     (atom 0)
        pump!    (fn [id]
                   (when-let [h (get @live id)]
                     (let [msgs (get @stream id [])]
                       (loop []
                         (let [i (get @cursor id 0)]
                           (when (< i (count msgs))
                             (h (nth msgs i))
                             (swap! cursor assoc id (inc i))
                             (recur)))))))]
    {:consumes consumes
     :stops    stops
     :consume  (fn [id handler _opts]
                 (swap! consumes inc)
                 (swap! live assoc id handler)
                 (pump! id)
                 (fn [] (swap! stops inc) (swap! live dissoc id) nil))
     :send!    (fn [id body & [from]]
                 (let [s (swap! seq* inc)]
                   (swap! stream update id (fnil conj [])
                          {:seq s :id (str "m-" s) :from (or from "coordinator-bc9c6e20")
                           :body body :ts (* 1000 s)})
                   (pump! id)
                   s))}))

(def ^:dynamic *broker* nil)

(def ^:private contracted
  "Every fn this suite drives runs under its m/=> contract."
  [(mi/-filter-ns 'hive-mcp.nats.session-mailbox 'hive-mcp.spi.session)])

(use-fixtures :each
  (fn [t]
    (let [b (stub-broker)]
      (mi/instrument! {:filters contracted})
      (session/install! session/noop)
      (try
        (mb/with-ports {:consume (:consume b) :now-ms (constantly 42)}
          (fn []
            (mb/install!)
            (binding [*broker* b] (t))))
        (finally
          (doseq [id (session/known-sessions)] (session/record-session-end! id :test))
          (mb/uninstall!)
          (session/uninstall!)
          (mi/unstrument! {:filters contracted}))))))

(def caller "coordinator:ef0b5cd5")
(def inbox  "coordinator-ef0b5cd5")

(defn- send! [body] ((:send! *broker*) inbox body))

(defn- inbox-block [c]
  (some (fn [[tag body]] (when (= "INBOX" tag) body))
        (blocks/render {:caller-id c :tool-name "memory"})))

(deftest a-session-that-never-armed-gets-mail-on-its-next-call
  (session/record-session-start! caller)
  (is (= :live (mb/reach-of inbox)) "bound by the lifecycle hook, no inbox arm")
  (send! {"order" "merge A then B"})
  (let [block (inbox-block caller)]
    (is (some? block))
    (is (str/includes? block "merge A then B"))
    (is (str/includes? block "\"from\":\"coordinator-bc9c6e20\""))
    (is (str/includes? block "\"seq\":1"))
    (is (str/includes? block "reply: swarm inbox send to=coordinator-bc9c6e20")))
  (is (nil? (inbox-block caller)) "handed over once, not on the following call"))

(deftest mail-sent-before-the-session-existed-is-delivered-on-bind
  (send! "early 1")
  (send! "early 2")
  (is (= :stored-only (mb/reach-of inbox)))
  (session/record-session-start! caller)
  (let [block (inbox-block caller)]
    (is (str/includes? block "early 1"))
    (is (str/includes? block "early 2"))
    (is (str/starts-with? block "2 inbox message(s)"))))

(deftest binding-is-idempotent-and-survives-a-reconnect
  (session/record-session-start! caller)
  (session/record-session-start! caller)
  (is (= {:bound? true :inbox inbox :created? false} (mb/bind! caller)))
  (is (= {:bound? true :inbox inbox :created? false} (mb/bind! "coordinator:ef0b5cd5-hive-mcp"))
      "a project-suffixed lane is the same session")
  (is (= 1 @(:consumes *broker*)) "one listener")
  (let [st (mb/status inbox)]
    (is (:bound? st))
    (is (= 42 (:bound-since st)))
    (is (= :nats-durable-consumer (:listener st)))
    (is (= 0 (:pending st)))))

(deftest the-listener-is-released-on-session-end-and-rebound-on-return
  (session/record-session-start! caller)
  (is (true? (session/record-session-end! caller :disconnect)))
  (is (= 1 @(:stops *broker*)) "listener stopped")
  (is (false? (:bound? (mb/status inbox))))
  (is (= :stored-only (mb/reach-of inbox)))
  (send! "while away")
  (session/record-session-start! caller)
  (is (= 2 @(:consumes *broker*)))
  (is (str/includes? (inbox-block caller) "while away") "held mail arrives on rebind"))

(deftest session-end-for-every-session-releases-all
  (session/record-session-start! caller)
  (session/record-session-start! "coordinator:12345678")
  (is (= 2 (session/end-all-sessions! "shutdown")))
  (is (= 2 @(:stops *broker*))))

(deftest a-parked-wait-is-woken-by-a-send
  (session/record-session-start! caller)
  (let [t0     (System/currentTimeMillis)
        parked (future (mb/park-for-caller! caller 5000))]
    (loop [n 0] (when (and (< n 200) (not= :parked (mb/reach-of inbox)))
                  (Thread/sleep 5) (recur (inc n))))
    (is (= :parked (mb/reach-of inbox)) "a sender sees the target parked")
    (send! "wake up")
    (is (true? (deref parked 2000 ::timeout)))
    (is (< (- (System/currentTimeMillis) t0) 2000) "woken, not run to its 5 s timeout")
    (let [got (mb/take-for-caller! caller)]
      (is (= ["wake up"] (mapv #(get % "body") got)))
      (is (= inbox (get (first got) "inbox")))))
  (is (nil? (inbox-block caller)) "what the wait took is not piggybacked again"))

(deftest exactly-once-across-wait-piggyback-and-read
  (session/record-session-start! caller)
  (send! "one")
  (is (some? (inbox-block caller)))
  (is (= [] (mb/take-for-caller! caller)) "the wait finds nothing the block delivered")
  (send! "two")
  (is (= ["two"] (mapv #(get % "body") (mb/take-for-caller! caller))))
  (is (nil? (inbox-block caller)))
  (send! "three")
  (is (= ["three"] (mapv :body (:mail (mb/take! inbox :read)))))
  (testing "delivered mail stays readable, flagged with its reader"
    (is (= [[:piggyback "one"] [:wait "two"] [:read "three"]]
           (mapv (juxt :delivered-by :body) (mb/recent inbox))))))

(deftest a-redelivered-message-is-stored-once
  (session/record-session-start! caller)
  (let [h (atom nil)]
    (mb/with-ports {:consume (fn [_ handler _] (reset! h handler) (fn [] nil))}
      (fn []
        (mb/unbind! caller)
        (mb/bind! caller)
        (@h {:seq 9 :id "m-9" :from "x" :body "dup" :ts 1})
        (@h {:seq 9 :id "m-9" :from "x" :body "dup" :ts 1})
        (is (= 1 (count (:mail (mb/take! inbox :read)))))))))

(deftest a-large-backlog-is-split-across-calls
  (session/record-session-start! caller)
  (dotimes [i 5] (send! (apply str i (repeat 1200 "x"))))
  (let [b1 (inbox-block caller)]
    (is (re-find #"more on your next call" b1))
    (is (<= (count b1) blocks/max-body-chars) "never truncated by the renderer"))
  (loop [n 0] (when (and (< n 10) (inbox-block caller)) (recur (inc n))))
  (is (= 5 (count (mb/recent inbox))) "every message delivered, none twice"))

(deftest only-coordinator-sessions-are-bound
  (session/record-session-start! "ling-7")
  (is (= 0 @(:consumes *broker*)))
  (is (= {:bound? false :reason :not-a-coordinator-session} (mb/bind! "coordinator")))
  (is (nil? (mb/inbox-of-caller "ling-7"))))

(deftest both-address-spellings-name-one-inbox
  (is (= inbox (mb/inbox-of-caller "coordinator:ef0b5cd5")))
  (is (= inbox (mb/inbox-of-caller "coordinator:ef0b5cd5-hive-mcp")))
  (session/record-session-start! caller)
  ((:send! *broker*) (mb/inbox-of-caller "coordinator:ef0b5cd5") "colon form")
  (is (str/includes? (inbox-block caller) "colon form")))

(defn- send-answer
  "`inbox send` through the handler, the bus stubbed: inbox/send! publishes
   to the stub broker, so a bound target's listener stores the message."
  [params]
  (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly ::conn)
                inbox-store/send! (fn [_ {:keys [to body]}]
                                    (let [to (inbox-store/encode-inbox-id to)
                                          s  ((:send! *broker*) to body)]
                                      {:id (str "m-" s) :to to :subject (inbox-store/subject to)
                                       :seq s :duplicate? false}))]
    (let [r (tool/handle-send params)]
      (is (not (:isError r)) (pr-str r))
      (json/read-str (:text r) :key-fn keyword))))

(deftest inbox-send-answers-what-the-sender-can-expect
  (testing "stored-only: no listener for the target in this host"
    (let [a (send-answer {:to "coordinator:ef0b5cd5" :body "hello" :from "me"})]
      (is (= "stored-only" (:reach a)))
      (is (= inbox (:to a)) "the colon spelling is encoded")
      (is (str/includes? (:expect a) "until the target binds"))))
  (testing "live: the target session is bound"
    (session/record-session-start! caller)
    (let [a (send-answer {:to inbox :body "next call" :from "me"})]
      (is (= "live" (:reach a)))
      (is (str/includes? (:expect a) "---INBOX---")))
    (is (str/includes? (inbox-block caller) "next call")))
  (testing "parked: a wait is woken now"
    (let [parked (future (mb/park-for-caller! caller 5000))]
      (loop [n 0] (when (and (< n 200) (not= :parked (mb/reach-of inbox)))
                    (Thread/sleep 5) (recur (inc n))))
      (let [a (send-answer {:to inbox :body "wake" :from "me"})]
        (is (= "parked" (:reach a)))
        (is (str/includes? (:expect a) "woken now")))
      (is (true? (deref parked 2000 ::timeout)))))
  (testing "the receipt rides along"
    (let [a (send-answer {:to "coordinator-deadbeef" :message "alias" :from "me"})]
      (is (= #{:id :to :subject :seq :duplicate? :reach :expect} (set (keys a))))
      (is (false? (:duplicate? a))))))

(deftest an-unknown-target-is-stored-only
  (is (= :stored-only (mb/reach-of "coordinator-deadbeef")))
  (is (= :stored-only (mb/reach nil)))
  (is (= :live (mb/reach {:bound? true :parked 0})))
  (is (= :parked (mb/reach {:bound? true :parked 1}))))
