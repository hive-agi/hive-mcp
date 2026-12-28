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
            [hive-mcp.server.routes.identity :as identity]
            [hive-mcp.server.routes.middleware :as middleware]
            [hive-mcp.spi.session :as session]
            [malli.instrument :as mi]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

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
  (let [box-state @#'mb/mailboxes*
        ready (promise)]
    (add-watch box-state ::park-ready
               (fn [_ _ _ boxes]
                 (when (pos? (get-in boxes [inbox :parked] 0)) (deliver ready true))))
    (let [parked (future (mb/park-for-caller! caller 10000))]
      (try
        (is (= true (deref ready 2000 ::timeout)))
        (is (= :parked (mb/reach-of inbox)))
        (send! "wake up")
        (is (= true (deref parked 2000 ::timeout)))
        (let [got (mb/take-for-caller! caller)]
          (is (= ["wake up"] (mapv #(get % "body") got)))
          (is (= inbox (get (first got) "inbox"))))
        (finally
          (remove-watch box-state ::park-ready)
          (future-cancel parked)))))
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

(defn- receipt [s]
  (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly nil)]
    (let [r (tool/handle-status {:inbox inbox :seq s})]
      (when-not (:isError r) (json/read-str (:text r) :key-fn keyword)))))

(deftest two-long-messages-wait-for-whole-answers
  (session/record-session-start! caller)
  (let [a (str (apply str (repeat 1500 "a")) "a-end")
        b (str (apply str (repeat 1500 "b")) "b-end")
        ctx {:caller-id caller}]
    (send! a)
    (send! b)
    (is (empty? (blocks/render ctx 100)) "neither fits this answer")
    (is (empty? (mb/recent inbox)) "deferral is not delivery")
    (is (= 2 (:pending (mb/status inbox))))
    (let [body (some (fn [[tag body]] (when (= "INBOX" tag) body))
                     (blocks/render ctx 2200))]
      (is (str/includes? body a) "take just the message that fits")
      (is (not (str/includes? body "b-end"))))
    (is (= [1] (mapv :seq (mb/recent inbox))))
    (is (= "waiting" (:state (receipt 2))))
    (is (str/includes? (inbox-block caller) b))
    (is (= [1 2] (mapv :seq (mb/recent inbox))))))

(deftest failed-mcp-answer-construction-leaves-mail-pending
  (session/record-session-start! caller)
  (let [handler (middleware/wrap-handler-piggybacks
                 (constantly [{:type "text" :text "answer"}]) "test")
        args {:_caller_id caller}]
    (send! "whole at the end")
    (with-redefs [identity/wrap-piggyback (fn [& _] (throw (ex-info "no answer" {})))]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no answer" (handler args))))
    (is (= "waiting" (:state (receipt 1))))
    (is (empty? (mb/recent inbox)))
    (let [answer (apply str (map :text (handler args)))]
      (is (str/includes? answer "---INBOX---"))
      (is (str/includes? answer "whole at the end"))
      (is (= "attached-whole" (:state (receipt 1)))))))

(deftest oversized-mail-is-noticed-by-id-and-readable-whole
  (session/record-session-start! caller)
  (let [body (apply str (repeat 4200 "x"))]
    (send! body)
    (send! "next")
    (let [block (inbox-block caller)]
      (is (str/includes? block "m-1"))
      (is (str/includes? block (str "swarm inbox read inbox=" inbox " seq=1")))
      (is (not (str/includes? block "...[truncated]"))))
    (is (= [2] (mapv :seq (mb/recent inbox))))
    (is (= "attached-cut" (:state (receipt 1))))
    (is (:isError (tool/handle-read {:inbox inbox :seq 1 :_caller_id "coordinator:deadbeef"})))
    (is (= 1 (:pending (mb/status inbox))))
    (send! "unrelated")
    (let [reply (tool/handle-read {:inbox inbox :seq "1" :_caller_id caller})]
      (is (= [body] (mapv :body (:messages (json/read-str (:text reply) :key-fn keyword))))))
    (is (= 1 (:pending (mb/status inbox))) "only the requested sequence was taken")
    (is (= "attached-cut" (:state (receipt 1))) "the cut receipt survives recovery")
    (is (= "read" (:reader (receipt 1))))
    (is (str/includes? (inbox-block caller) "unrelated"))))

(deftest a-dropped-answer-does-not-prove-client-display
  (session/record-session-start! caller)
  (let [s (send! "recover me")]
    (inbox-block caller) ; simulate the client discarding the returned answer
    (let [state (receipt s)]
      (is (= "attached-whole" (:state state)))
      (is (= caller (:session state)))
      (is (= 42 (:attached-at state)))
      (is (false? (:client-display-confirmed? state))))
    (let [r (tool/handle-read {:inbox inbox :recent true})
          result (json/read-str (:text r) :key-fn keyword)]
      (is (= [] (:messages result)))
      (is (= [[s "recover me" "piggyback"]]
             (mapv (juxt :seq :body :delivered-by) (:recent result)))))))

(deftest a-timed-out-lane-does-not-mark-a-block-delivered
  (session/record-session-start! caller)
  (let [entered (promise)
        release (promise)
        finished (promise)
        render blocks/render
        ctx {:caller-id caller}]
    (send! "still waiting")
    (try
      (with-redefs [blocks/lane-deadline-ms 0
                    blocks/render (fn [& args]
                                    (deliver entered true)
                                    @release
                                    (try (apply render args)
                                         (finally (deliver finished true))))]
        (is (= [] (blocks/render-on-lane :headless ctx)))
        (is (= true (deref entered 2000 ::timeout)))
        (deliver release true)
        (is (= true (deref finished 2000 ::timeout)))
        (is (empty? (mb/recent inbox)))
        (is (= 1 (:pending (mb/status inbox)))))
      (finally (deliver release true)))
    (is (str/includes? (inbox-block caller) "still waiting"))))

(deftest a-shared-inbox-keeps-its-listener-and-names-the-receiving-lane
  (let [other (str caller "-second-lane")]
    (session/record-session-start! caller)
    (session/record-session-start! other)
    (is (= 1 @(:consumes *broker*)))
    (send! "shared")
    (is (str/includes? (inbox-block other) "shared"))
    (is (nil? (inbox-block caller)))
    (is (= other (:session (receipt 1))))
    (is (true? (session/record-session-end! other :disconnect)))
    (is (= :live (mb/reach-of inbox)))
    (send! "after disconnect")
    (is (str/includes? (inbox-block caller) "after disconnect"))
    (is (= caller (:session (receipt 2))))))

(deftest a-large-backlog-is-split-across-calls
  (session/record-session-start! caller)
  (dotimes [i 5] (send! (apply str i (repeat 1200 "x"))))
  (let [b1 (inbox-block caller)]
    (is (re-find #"more waiting" b1))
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
  (let [a (send-answer {:to caller :body "hello" :from "me"})]
    (is (= "stored-only" (:reach a)))
    (is (= inbox (:to a)))
    (is (str/includes? (:expect a) "until the target binds")))
  (session/record-session-start! caller)
  (let [a (send-answer {:to inbox :body "next call" :from "me"})]
    (is (= "live" (:reach a)))
    (is (str/includes? (:expect a) "---INBOX---"))
    (is (str/includes? (:expect a) "Client display is not confirmed"))
    (is (str/includes? (:expect a) (str "seq=" (:seq a))))
    (is (= "waiting" (:state (receipt (:seq a)))))
    (is (str/includes? (inbox-block caller) "next call"))
    (is (= "attached-whole" (:state (receipt (:seq a))))))
  (let [a (send-answer {:to "coordinator-deadbeef" :message "alias" :from "me"})]
    (is (= #{:id :to :subject :seq :duplicate? :reach :expect} (set (keys a))))
    (is (false? (:duplicate? a)))))

(deftest an-unknown-target-is-stored-only
  (is (= :stored-only (mb/reach-of "coordinator-deadbeef")))
  (is (= :stored-only (mb/reach nil)))
  (is (= :live (mb/reach {:bound? true :parked 0})))
  (is (= :parked (mb/reach {:bound? true :parked 1}))))
