(ns hive-mcp.nats.inbox-test
  "Unit tests for the pure half of hive-mcp.nats.inbox and the `inbox` verbs'
   refusals. The JetStream half runs in hive-mcp.nats.inbox-live-test."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-mcp.nats.inbox :as inbox]
            [hive-mcp.nats.sense-adapters :as sense-adapters]
            [hive-mcp.presence.adapters.nats-kv :as presence-kv]
            [hive-mcp.presence.store :as presence-store]
            [hive-mcp.nats.sense-republish :as sense-republish]
            [hive-mcp.tools.consolidated.inbox :as tool]
            [hive-mcp.tools.consolidated.swarm :as swarm]
            [hive-mcp.nats.session-mailbox :as mailbox]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(deftest inbox-ids-are-one-subject-token
  (is (inbox/valid-inbox-id? "coordinator-s36605"))
  (is (inbox/valid-inbox-id? "A_b-9"))
  (doseq [bad [nil "" "a.b" "a b" "a>" "*" "x/y" (apply str (repeat 65 "a")) 42]]
    (is (not (inbox/valid-inbox-id? bad)) (pr-str bad))))

(deftest naming-is-stable
  (is (= "hive.v1.inbox.alice" (inbox/subject "alice")))
  (is (= "inbox-alice" (inbox/durable "alice")))
  (is (= "HIVE_INBOX" inbox/stream-name)))

(deftest envelope-keeps-a-given-id-and-mints-one-otherwise
  (let [e (inbox/envelope {:to "bob" :body {:x 1} :from "alice" :ts 7})]
    (is (= {:to "bob" :body {:x 1} :from "alice" :ts 7} (dissoc e :id)))
    (is (string? (:id e))))
  (is (= "m-1" (:id (inbox/envelope {:id "m-1" :to "bob" :body "hi"}))))
  (is (not (contains? (inbox/envelope {:to "bob" :body "hi"}) :from))))

(deftest decode-round-trips-an-envelope-and-keeps-foreign-payloads
  (let [env (inbox/envelope {:id "m-2" :to "bob" :from "alice" :body {:k "v"} :ts 9})
        d   (inbox/decode (.getBytes ^String (json/write-str env) "UTF-8") 5)]
    (is (= {:seq 5 :id "m-2" :from "alice" :body {:k "v"} :ts 9} d)))
  (is (= {:seq 3 :body "plain text"} (inbox/decode (.getBytes "plain text" "UTF-8") 3))))

(deftest resolve-inbox-id-precedence
  (is (= "a" (tool/resolve-inbox-id {:inbox "a" :id "b"} "c")))
  (is (= "b" (tool/resolve-inbox-id {:inbox " " :id "b"} "c")))
  (is (= "c" (tool/resolve-inbox-id {} "c")))
  (is (nil? (tool/resolve-inbox-id {} nil))))

(defn- err-text [resp] (when (:isError resp) (:text resp)))

(deftest verbs-refuse-plainly
  (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly nil)]
    (testing "no bus"
      (is (re-find #"no connected event bus" (err-text (tool/handle-arm {:inbox "x"}))))
      (is (re-find #"no connected event bus" (err-text (tool/handle-status {})))))
    (testing "missing params are named"
      (is (re-find #"`to`" (err-text (tool/handle-send {:body "x"}))))
      (is (re-find #"`body`" (err-text (tool/handle-send {:to "x"})))))))

(deftest swarm-routes-the-inbox-subdomain
  (is (= #{:arm :send :read :status :who} (set (keys (:inbox swarm/canonical-handlers)))))
  (is (contains? (get-in swarm/tool-def [:inputSchema :properties]) "command")))

;; -- TC-S3: canonical inbox id encoding --------------------------------------

(defn- thrown-data [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest encode-inbox-id-canonicalises-the-coordinator-lane
  (is (= "coordinator-134462" (inbox/encode-inbox-id "coordinator:134462")))
  (is (= "coordinator:134462"
         (inbox/decode-inbox-id (inbox/encode-inbox-id "coordinator:134462")))
      "round trip")
  (testing "a Claude Code session token round-trips too (kanban 20261111164432-2be7b1e6)"
    (is (= "coordinator-a2f8cfa6" (inbox/encode-inbox-id "coordinator:a2f8cfa6")))
    (is (= "coordinator:a2f8cfa6"
           (inbox/decode-inbox-id (inbox/encode-inbox-id "coordinator:a2f8cfa6")))))
  (is (= "coordinator-s36605" (inbox/encode-inbox-id "coordinator-s36605")))
  (is (= "coordinator-s36605" (inbox/decode-inbox-id "coordinator-s36605"))
      "not a session token: left as given")
  (is (= "ling-7" (inbox/decode-inbox-id "ling-7")) "a plain dash stays a dash"))

(deftest encode-inbox-id-is-idempotent-on-valid-ids
  (let [alphabet (vec "abcXYZ019_-")
        ids      (for [n (range 1 40)
                       s (range 3)]
                   (apply str (map #(nth alphabet (mod (+ (* % 7) (* n 3) s) (count alphabet)))
                                   (range n))))]
    (doseq [id ids]
      (is (inbox/valid-inbox-id? id))
      (is (= id (inbox/encode-inbox-id id)) id)
      (is (= (inbox/encode-inbox-id id)
             (inbox/encode-inbox-id (inbox/encode-inbox-id id)))))))

(deftest encode-inbox-id-refuses-garbage-naming-both-forms
  (doseq [bad [nil "" "a.b" "a b" "a>" "*" "x/y" "coordinator:a.b" 42
               (apply str (repeat 65 "a"))]]
    (is (= :inbox/invalid-id (:error (thrown-data #(inbox/encode-inbox-id bad))))
        (pr-str bad)))
  (let [d (thrown-data #(inbox/encode-inbox-id "coordinator:a.b"))]
    (is (= "coordinator:a.b" (:inbox d)))
    (is (= "coordinator-a.b" (:encoded d)))))

(deftest validity-stays-strict
  (is (not (inbox/valid-inbox-id? "coordinator:134462")) "no leniency in the grammar"))

(deftest safe-encode-is-total
  (is (= "coordinator-1" (inbox/safe-encode-inbox-id "coordinator:1")))
  (is (nil? (inbox/safe-encode-inbox-id "a.b")))
  (is (nil? (inbox/safe-encode-inbox-id nil))))

(deftest tool-refuses-garbage-and-encodes-coordinator-ids
  (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly ::conn)]
    (let [seen (atom nil)]
      (with-redefs [inbox/read! (fn [_ id _] (reset! seen id) {:inbox id :messages [] :pending 0})]
        (tool/handle-read {:inbox "coordinator:134462"})
        (is (= "coordinator-134462" @seen))))
    (let [r (tool/handle-read {:inbox "a.b"})]
      (is (:isError r))
      (is (str/includes? (:text r) "inbox/invalid-id")))))

(deftest nats-kv-card-codec-round-trips-date-and-instant
  (let [millis 1735689600123
        card {:inbox "coordinator-test" :updated-at (java.util.Date. millis)}]
    (is (= card (-> card presence-kv/encode-card presence-kv/decode-card))))
  (let [instant (java.time.Instant/ofEpochMilli 1735689600123)
        card {:inbox "coordinator-test" :updated-at instant}
        decoded (-> card presence-kv/encode-card presence-kv/decode-card)]
    (is (= (java.util.Date/from instant) (:updated-at decoded)))
    (is (= 1735689600123 (:updated-at (presence-kv/encode-card card))))))

(deftest auto-arm-publishes-default-presence-card
  (let [stored (atom nil)
        isolated (presence-store/atom-store)]
    (binding [hive-mcp.context.request/*request-ctx* {:directory "/tmp/hive-mcp" :project-id "hive-mcp"}]
      (presence-store/with-store isolated
        (fn []
          (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly ::conn)
                        inbox/arm! (fn [_ id] {:inbox id :armed? true})
                        sense-adapters/start! (fn [& _] nil)]
            (let [result (tool/auto-arm! "coordinator:abc123")
                  card (presence-store/fetch-card "coordinator-abc123")]
              (reset! stored card)
              (is (:armed? result))
              (is (= {:published? true :refreshed? true} (:presence result)))
              (is (= "coordinator-abc123" (:inbox card)))
              (is (= "coordinator:abc123" (:agent-id card)))
              (is (nil? (:title card)))
              (is (= ["scope:project:hive-mcp"] (:owns card)))
              (is (= "/tmp/hive-mcp" (:cwd card))))))))))

(deftest auto-arm-presence-store-failure-does-not-fail-arm
  (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly ::conn)
                inbox/arm! (fn [_ id] {:inbox id :armed? true})
                presence-store/put-card! (fn [_] (throw (ex-info "down" {:error :store-down})))
                sense-adapters/start! (fn [& _] nil)]
    (let [result (tool/auto-arm! "coordinator:abc123")]
      (is (:armed? result))
      (is (= {:published? false :reason :store-down} (:presence result))))))

(deftest explicit-inbox-arm-publishes-title-and-owns
  (let [stored (atom nil)
        previous {:inbox "coordinator-abc123"
                  :agent-id "coordinator:abc123"
                  :title "Prior work"
                  :owns ["scope:project:prior"]
                  :cwd "/old"
                  :updated-at #inst "2026-12-01T11:00:00.000-00:00"}]
    (binding [hive-mcp.context.request/*request-ctx* {:directory "/tmp/hive-mcp" :project-id "hive-mcp"}]
      (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly ::conn)
                    inbox/arm! (fn [_ id] {:inbox id :armed? true})
                    presence-store/fetch-card (fn [_] previous)
                    presence-store/put-card! (fn [card] (reset! stored card) card)
                    sense-republish/bind-inbox! (fn [& _] nil)
                    sense-adapters/start! (fn [& _] nil)
                    hive-mcp.tools.consolidated.inbox/channel-port (constantly nil)
                    mailbox/inbox-of-caller (fn [_] nil)
                    mailbox/status (fn [& _] {:bound? false})]
        (tool/handle-arm {:inbox "coordinator:abc123" :_caller_id "coordinator:abc123"
                          :title "  Doing work " :owns ["a" "scope:project:b"]})
        (is (= "Doing work" (:title @stored)))
        (is (= ["scope:project:a" "scope:project:b"] (:owns @stored)))
        (is (= "coordinator:abc123" (:agent-id @stored)))
        (is (= "/tmp/hive-mcp" (:cwd @stored)))
        (is (instance? java.util.Date (:updated-at @stored)))))))

(deftest explicit-inbox-arm-preserves-omitted-title-and-owns
  (let [stored (atom nil)
        previous {:inbox "coordinator-abc123"
                  :agent-id "coordinator:abc123"
                  :title "Keep this title"
                  :owns ["scope:project:keep"]
                  :cwd "/old"
                  :updated-at #inst "2026-12-01T11:00:00.000-00:00"}]
    (binding [hive-mcp.context.request/*request-ctx* {:directory "/tmp/new-cwd" :project-id "new-project"}]
      (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly ::conn)
                    inbox/arm! (fn [_ id] {:inbox id :armed? true})
                    presence-store/fetch-card (fn [_] previous)
                    presence-store/put-card! (fn [card] (reset! stored card) card)
                    sense-republish/bind-inbox! (fn [& _] nil)
                    sense-adapters/start! (fn [& _] nil)
                    hive-mcp.tools.consolidated.inbox/channel-port (constantly nil)
                    mailbox/inbox-of-caller (fn [_] nil)
                    mailbox/status (fn [& _] {:bound? false})]
        (tool/handle-arm {:inbox "coordinator:abc123" :_caller_id "coordinator:abc123"})
        (is (= "Keep this title" (:title @stored)))
        (is (= ["scope:project:keep"] (:owns @stored)))
        (is (= "/tmp/new-cwd" (:cwd @stored)))
        (is (not= (:updated-at previous) (:updated-at @stored)))))))

(deftest explicit-owns-always-writes-within-refresh-window
  (let [previous {:inbox "coordinator-abc123"
                  :agent-id "coordinator:abc123"
                  :title "Keep this title"
                  :owns ["scope:project:old"]
                  :cwd "/old"
                  :updated-at (java.util.Date. 1000)}
        isolated (presence-store/atom-store [previous])]
    (binding [hive-mcp.context.request/*request-ctx* {:directory "/tmp/new-cwd" :project-id "new-project"}]
      (presence-store/with-store isolated
        (fn []
          (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly ::conn)
                        inbox/arm! (fn [_ id] {:inbox id :armed? true})
                        sense-republish/bind-inbox! (fn [& _] nil)
                        sense-adapters/start! (fn [& _] nil)
                        hive-mcp.tools.consolidated.inbox/channel-port (constantly nil)
                        mailbox/inbox-of-caller (fn [_] nil)
                        mailbox/status (fn [& _] {:bound? false})]
            (tool/handle-arm {:inbox "coordinator:abc123" :_caller_id "coordinator:abc123"
                              :owns "new-project"})
            (let [stored (presence-store/fetch-card "coordinator-abc123")]
              (is (= ["scope:project:new-project"] (:owns stored)))
              (is (= "Keep this title" (:title stored)))
              (is (not= (:updated-at previous) (:updated-at stored))))))))))

(defn- json-payload [response]
  (json/read-str (:text response) :key-fn keyword))

(deftest inbox-who-filters-project-query-expired-and-empty-roster
  (let [now (java.util.Date.)
        live-a {:inbox "coordinator-a" :agent-id "coordinator:a"
                :title "Working on alpha" :owns ["scope:project:alpha"]
                :cwd "/alpha" :updated-at now}
        live-b {:inbox "coordinator-b" :agent-id "coordinator:b"
                :title "Fixing beta" :owns ["scope:project:beta"]
                :cwd "/beta" :updated-at now}
        expired (assoc live-a :inbox "coordinator-old"
                       :title "Old alpha" :updated-at (java.util.Date. (- (.getTime now) (* 16 60 1000))))
        cards [live-a live-b expired]]
    (presence-store/with-store (presence-store/atom-store cards)
      (fn []
        (testing "project filter"
          (let [{:keys [coordinators count]} (json-payload (tool/handle-who {:project "alpha"}))]
            (is (= 1 count))
            (is (= ["coordinator-a"] (mapv :inbox coordinators)))))
        (testing "query filter"
          (let [{:keys [coordinators count]} (json-payload (tool/handle-who {:query "fixing"}))]
            (is (= 1 count))
            (is (= ["coordinator-b"] (mapv :inbox coordinators)))))
        (testing "expired cards are hidden"
          (let [{:keys [coordinators count]} (json-payload (tool/handle-who {:query "old"}))]
            (is (zero? count))
            (is (empty? coordinators))))
        (testing "default limit is bounded and age is reported"
          (let [{:keys [coordinators count]} (json-payload (tool/handle-who {}))]
            (is (= 2 count))
            (is (every? #(number? (:age-s %)) coordinators))))))
    (presence-store/with-store (presence-store/atom-store [])
      (fn []
        (is (= {:coordinators [] :count 0}
               (json-payload (tool/handle-who {}))))))))

(defn- owner-send [cards params]
  (let [sent (atom [])]
    (presence-store/with-store (presence-store/atom-store cards)
      (fn []
        (with-redefs [tool/connection (constantly ::conn)
                      inbox/send! (fn [_ msg]
                                   (swap! sent conj msg)
                                   {:id (or (:id msg) "test-id")
                                    :to (:to msg)
                                    :subject (str "hive.v1.inbox." (:to msg))
                                    :seq (count @sent) :duplicate? false})
                      mailbox/reach-of (constantly :stored-only)]
          [(tool/handle-send params) @sent])))))

(defn- owner-card [inbox title owns updated-at]
  {:inbox inbox :agent-id (str "coordinator:" inbox) :title title
   :owns owns :cwd "" :updated-at updated-at})

(deftest inbox-send-resolves-only-live-project-owners
  (let [now (java.util.Date.)
        expired (java.util.Date. (- (.getTime now) (* 16 60 1000)))
        cards [(owner-card "coordinator-live" "Live owner" ["scope:project:alpha"] now)
               (owner-card "coordinator-old" "Expired owner" ["scope:project:alpha"] expired)
               (owner-card "coordinator-other" "Other" ["beta"] now)]
        [response sent] (owner-send cards {:to_owner "scope:project:alpha" :body "hello"})
        result (json-payload response)]
    (is (= ["coordinator-live"] (mapv :to sent)))
    (is (= "coordinator-live" (:to result)))
    (is (= "Live owner" (:title result)))
    (is (= "hello" (:body (first sent))))))

(deftest inbox-send-owner-refuses-no-live-owner
  (let [now (java.util.Date.)
        expired (java.util.Date. (- (.getTime now) (* 16 60 1000)))
        [response sent] (owner-send [(owner-card "coordinator-old" "Old" ["alpha"] expired)]
                                   {:to_owner "alpha" :body "hello"})]
    (is (:isError response))
    (is (str/includes? (:text response) ":inbox/no-live-owner"))
    (is (str/includes? (:text response) "kanban card"))
    (is (empty? sent))))

(deftest inbox-send-owner-refuses-ambiguous-live-owners-unless-all
  (let [now (java.util.Date.)
        cards [(owner-card "coordinator-a" "First" ["scope:project:alpha"] now)
               (owner-card "coordinator-b" "Second" ["scope:project:alpha"] now)]
        [response sent] (owner-send cards {:to_owner "alpha" :body "hello"})]
    (is (:isError response))
    (is (str/includes? (:text response) ":inbox/ambiguous-owner"))
    (is (str/includes? (:text response) "coordinator-a"))
    (is (str/includes? (:text response) "First"))
    (is (str/includes? (:text response) "coordinator-b"))
    (is (str/includes? (:text response) "Second"))
    (is (empty? sent)))
  (let [now (java.util.Date.)
        cards [(owner-card "coordinator-a" "First" ["scope:project:alpha"] now)
               (owner-card "coordinator-b" "Second" ["scope:project:alpha"] now)]
        [response sent] (owner-send cards {:to_owner "scope:project:alpha" :all true
                                           :body "hello"})
        result (json-payload response)]
    (is (= 2 (:count result)))
    (is (= #{"coordinator-a" "coordinator-b"} (set (map :to sent))))
    (is (= #{"First" "Second"} (set (map :title (:sent result)))))))

(deftest inbox-send-refuses-to-and-to-owner-together
  (let [now (java.util.Date.)
        [response sent] (owner-send [(owner-card "coordinator-a" "Owner" ["alpha"] now)]
                                   {:to "coordinator-explicit" :to_owner "alpha" :body "hello"})]
    (is (:isError response))
    (is (str/includes? (:text response) ":inbox/conflicting-targets"))
    (is (empty? sent))))

(deftest auto-arm-only-arms-coordinator-sessions
  (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly ::conn)
                inbox/arm! (fn [& _] {:armed? true})
                sense-adapters/start! (fn [& _] nil)]
    (is (= :not-a-coordinator-session (:reason (tool/auto-arm! "ling-7")))))
  (is (= {:armed? false :reason :not-a-coordinator-session} (tool/auto-arm! nil)))
  (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly nil)]
    (is (= {:armed? false :reason :no-bus :inbox "coordinator-134462"}
           (tool/auto-arm! "coordinator:134462"))))
  (let [armed (atom nil)]
    (with-redefs [hive-mcp.tools.consolidated.inbox/connection (constantly ::conn)
                  inbox/arm! (fn [_ id] (reset! armed id) {:inbox id :armed? true})
                  sense-adapters/start! (fn [& _] nil)]
      (is (= {:armed? true :inbox "coordinator-134462"
              :presence {:published? true :refreshed? true}}
             (tool/auto-arm! "coordinator:134462")))
      (is (= "coordinator-134462" @armed))
      (is (= "coordinator-134462"
             (get (sense-republish/bindings) "coordinator:134462")))
      (sense-republish/unbind-inbox! "coordinator:134462"))))

(deftest inbox-send-multi-owner-suffixes-message-id-per-inbox
  (let [now (java.util.Date.)
        cards [(owner-card "coordinator-a" "First" ["scope:project:alpha"] now)
               (owner-card "coordinator-b" "Second" ["scope:project:alpha"] now)]
        [response sent] (owner-send cards {:to_owner "alpha" :all true
                                           :body "hello" :msg_id "origin-id"})
        result (json-payload response)]
    (is (= 2 (:count result)))
    (is (= {"coordinator-a" "origin-id-coordinator-a"
            "coordinator-b" "origin-id-coordinator-b"}
           (into {} (map (juxt :to :id) sent)))))
  (let [now (java.util.Date.)
        [_ sent] (owner-send [(owner-card "coordinator-single" "One" ["scope:project:alpha"] now)]
                             {:to_owner "alpha" :body "hello" :msg_id "origin-id"})]
    (is (= "origin-id" (:id (first sent))))))
