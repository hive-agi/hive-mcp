(ns hive-mcp.tools.consolidated.transcript-card-tool-test
  "`transcript list|find card=<id>` select exactly the card's exchanges.

   Every port is a stub: the TranscriptSource is a record over in-memory
   entries, the runs port lists chat-point summaries with and without the
   RS2-I4a :kanban-task-id key, and the card port answers CardFacts. No
   store on disk is opened."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-mcp.tools.memory-kanban.transcript-card :as tcard]
            [hive-mcp.agent.transcript-source :as src]
            [hive-mcp.tools.consolidated.transcript :as transcript]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private t0 (tcard/parse-time "2026-12-06T15:39:40-0300"))

(defn- e [agent turn role content & {:as more}]
  (merge {:transcript/agent-id agent :transcript/turn turn
          :transcript/role (keyword role) :transcript/content content
          :transcript/timestamp (+ t0 (* 1000 turn))}
         more))

(def ^:private long-text (apply str "LONG:" (repeat 300 "x")))

(def ^:private entries
  {"rs2-ling"  [(e "rs2-ling" 1 "user" "read the card")
                (e "rs2-ling" 2 "assistant" long-text :transcript/kanban-task-id "card-1")
                (e "rs2-ling" 3 "assistant" "work on card-2" :transcript/kanban-task-id "card-2")]
   "meta-ling" [(e "meta-ling" 4 "assistant" "spawned on the card, old entry with no stamp")]
   "coordinator:b453dc4c"
   [(assoc (e "coordinator:b453dc4c" 0 "user" "before the claim") :transcript/timestamp (- t0 5000))
    (e "coordinator:b453dc4c" 5 "assistant" "dispatching the card")
    (assoc (e "coordinator:b453dc4c" 9 "user" "after review") :transcript/timestamp (+ t0 999000))]
   "other-ling" [(e "other-ling" 1 "assistant" "never selected")]})

(defrecord StubSource [entries busy]
  src/TranscriptSource
  (list-transcripts [_]
    (r/ok (mapv (fn [a] {:agent-id a :source :stub :modified 1}) (keys entries))))
  (read-entries [_ agent-id]
    (cond
      (contains? busy agent-id) (r/err :transcript/store-busy {:agent-id agent-id})
      (contains? entries agent-id) (r/ok (get entries agent-id))
      :else (r/err :transcript/not-found {:agent-id agent-id}))))

(def ^:private runs
  {:list-runs (fn [] (r/ok [{:run-id "run-tag" :agent-id "rs2-ling" :created 3}
                            {:run-id "run-meta" :agent-id "meta-ling" :created 2
                             :kanban-task-id "card-1" :parent-id "coordinator:b453dc4c"}
                            {:run-id "run-old" :agent-id "other-ling" :created 1}]))
   :run-tip   (fn [_] (r/ok nil))})

(def ^:private card-facts
  {:id "card-1" :status "review"
   :tags ["kanban" "review" "ling:rs2-ling" "ling:gone-ling" "chat-run:run-tag"
          "agent-session:coordinator:b453dc4c"]
   :claim {:owner "coordinator:b453dc4c" :since "2026-12-06T15:39:40-0300"}
   :closed-at (+ t0 60000)})

(def ^:private cards
  (fn [id] (if (= id "card-1")
             (r/ok card-facts)
             (r/err :transcript/card-not-found {:card id :message (str "No kanban card " id)}))))

(defn- ports
  ([] (ports #{}))
  ([busy] {:source (->StubSource entries busy) :runs runs :cards cards}))

(defn- call
  ([params] (call (ports) params))
  ([p params] (transcript/handle-transcript p params)))

(defn- body [res]
  (is (not (:isError res)) (:text res))
  (json/read-str (:text res) :key-fn keyword))

(deftest find-card-answers-the-cards-entries-without-a-query
  (let [b (body (call {:command "find" :card "card-1"}))]
    (is (= "card-1" (:card b)))
    (is (= ["coordinator:b453dc4c" "gone-ling" "meta-ling" "rs2-ling"] (:agents b))
        "tags, claim and the meta-matched run; never other-ling")
    (is (= [["rs2-ling" 1] ["rs2-ling" 2] ["meta-ling" 4] ["coordinator:b453dc4c" 5]]
           (map (juxt :agent :turn) (:entries b)))
        "time order; coordinator clipped to its window; the card-2 entry left out")
    (is (= 4 (:matched b)))
    (is (= [{:run_id "run-meta" :agent "meta-ling" :via ["meta"]}
            {:run_id "run-tag" :agent "rs2-ling" :via ["tag"]}]
           (:runs b)))
    (is (= {:from "2026-12-06T18:39:40Z" :to "2026-12-06T18:40:40Z"} (:window b)))
    (is (= [{:agent "gone-ling" :status "transcript/not-found" :run_ids []}] (:missing b)))
    (is (nil? (:skipped b)))
    (is (every? :preview (:entries b)) "a preview by default")))

(deftest find-card-full-and-max-chars-return-literal-text
  (let [full (body (call {:command "find" :card "card-1" :full true}))
        cut  (body (call {:command "find" :card "card-1" :max_chars "10"}))
        long (fn [b] (first (filter #(= 2 (:turn %)) (:entries b))))]
    (is (= long-text (:content (long full))) "full is the literal content, uncut")
    (is (= "LONG:xxxxx" (:content (long cut))))
    (is (true? (:truncated (long cut))))
    (is (:isError (call {:command "find" :card "card-1" :max_chars 0})))))

(deftest find-card-with-a-query-narrows-and-snippets
  (let [b (body (call {:command "find" :card "card-1" :query "dispatching"}))]
    (is (= [["coordinator:b453dc4c" 5]] (map (juxt :agent :turn) (:entries b))))
    (is (str/includes? (first (:snippets (first (:entries b)))) "dispatching"))
    (is (= "dispatching" (:query b))))
  (testing "a query outside the card's entries finds nothing, even when another card says it"
    (is (zero? (:count (body (call {:command "find" :card "card-1" :query "card-2"}))))))
  (testing "role narrows without a query"
    (is (= [1] (map :turn (:entries (body (call {:command "find" :card "card-1" :role "user"})))))))
  (testing "limit caps the page, matched keeps the total"
    (let [b (body (call {:command "find" :card "card-1" :limit 2}))]
      (is (= 2 (:count b)))
      (is (= 4 (:matched b)))))
  (testing "a bad regex is an MCP error"
    (is (:isError (call {:command "find" :card "card-1" :query "/(/"})))))

(deftest find-card-lists-a-busy-agent-as-skipped
  (let [b (body (call (ports #{"meta-ling"}) {:command "find" :card "card-1"}))]
    (is (= [{:agent "meta-ling" :status "transcript/store-busy" :run_ids ["run-meta"]}] (:skipped b)))
    (is (not-any? #(= "meta-ling" (:agent %)) (:entries b)))))

(deftest list-card-answers-one-row-per-card-agent
  (let [b    (body (call {:command "list" :card "card-1"}))
        rows (into {} (map (juxt :agent identity)) (:transcripts b))]
    (is (= #{"coordinator:b453dc4c" "gone-ling" "meta-ling" "rs2-ling"} (set (keys rows))))
    (is (= {:agent "rs2-ling" :run_ids ["run-tag"] :entries 2 :turns 2 :ending "text"} (rows "rs2-ling")))
    (is (= 1 (:entries (rows "coordinator:b453dc4c"))) "clipped to the window")
    (is (= "transcript/not-found" (:status (rows "gone-ling"))))
    (is (= 4 (:count b)))
    (is (= 2 (count (:runs b))))))

(deftest card-selection-tolerates-runs-without-card-keys
  (let [old-runs {:list-runs (fn [] (r/ok [{:run-id "run-tag" :agent-id "rs2-ling"}
                                           {:run-id "run-meta" :agent-id "meta-ling"}]))
                  :run-tip   (fn [_] (r/ok nil))}
        b        (body (call (assoc (ports) :runs old-runs) {:command "find" :card "card-1"}))]
    (is (= [{:run_id "run-tag" :agent "rs2-ling" :via ["tag"]}] (:runs b)))
    (is (not-any? #{"meta-ling"} (:agents b)) "no meta key, no tag: not on the card"))
  (testing "an unreadable chat-point store still selects by tags"
    (let [b (body (call (assoc (ports) :runs {:list-runs (fn [] (r/err :boom {:message "down"}))
                                               :run-tip (fn [_] (r/ok nil))})
                        {:command "list" :card "card-1"}))]
      (is (some #{"rs2-ling"} (map :agent (:transcripts b)))))))

(deftest an-unknown-card-is-an-mcp-error
  (doseq [c ["find" "list"]]
    (let [res (call {:command c :card "card-x"})]
      (is (:isError res) c)
      (is (re-find #"card-x" (:text res)) c))))

(deftest find-without-card-still-requires-a-query
  (let [res (call {:command "find"})]
    (is (:isError res))
    (is (re-find #"query" (:text res)))))

(deftest help-declares-card
  (let [b    (body (call {:command "help"}))
        cmds (into {} (map (juxt :command identity)) (:commands b))]
    (is (some #{"card"} (get-in cmds ["find" :params])))
    (is (some #{"card"} (get-in cmds ["list" :params])))
    (is (some #{"full"} (get-in cmds ["find" :params])))
    (is (string? (get-in b [:filters :card])))))

(deftest run-row-carries-the-card-keys-of-run-meta
  (is (= {:run-id "r" :kanban-task-id "card-1" :parent-id "coordinator:1"}
         (transcript/run-row {:run-id "r"} {:run/meta {:kanban-task-id "card-1" :parent-id "coordinator:1"}})))
  (is (= {:run-id "r"} (transcript/run-row {:run-id "r"} {:run/meta {:agent-id "a"}}))
      "an old run keeps its summary unchanged")
  (is (= {:run-id "r"} (transcript/run-row {:run-id "r"} nil))))
