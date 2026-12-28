(ns hive-mcp.tools.consolidated.transcript-golden-test
  "Golden lock over every verb of the `transcript` tool.

   The fixture is real TranscriptSource records over a temporary directory:
   a JsonlSource dir and a DatalevinSource root whose store reader is
   `src/read-dir-with` with injected store fns and writer probes, so the
   fail-closed decision (busy, unknown) runs as in the server, and every
   store open is counted. Parents, chat-point runs, kanban cards and the
   clock are injected ports. Each case is one handler call; its whole
   answer, with the JSON text decoded and the stores opened during it, is
   compared with the golden EDN. No real transcript directory of the host
   is ever touched."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.walk :as walk]
            [hive-dsl.result :as r]
            [hive-mcp.agent.transcript-source :as src]
            [hive-mcp.tools.consolidated.transcript :as transcript]
            [hive-test.golden :as golden]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private now 100000000)

(def ^:private golden-path "test/golden/tools/consolidated/transcript-tool.edn")

(defn- e [agent turn role content & [calls more]]
  (cond-> (merge {:transcript/agent-id agent :transcript/turn turn :transcript/timestamp (* 1000 turn)
                  :transcript/role role :transcript/content content :transcript/cost-usd 0.0}
                 more)
    calls (assoc :transcript/tool-calls calls)))

(defn- tc [name args result]
  {:tool-call/name name :tool-call/arguments args :tool-call/result result})

(def ^:private final-text
  (str "Fixed the bug. " (str/join " " (map #(str "finding " %) (range 40)))))

(def ^:private datalevin-runs
  "agent-id -> {:project :modified :entries}. busy-1 has a live writer,
   unk-1 gets no answer from the writer probe, bad-1's store fails to open,
   rs-1 holds two runs stamped with their run ids."
  {"ss-a"   {:project "hive-mcp" :modified (- now 1000)
             :entries (vec (concat
                            [(e "ss-a" 0 :user "find the bug")
                             (e "ss-a" 1 :assistant "" [(tc "bash" "{\"command\":\"git commit -m x\"}"
                                                            "[feat/a abcdef1] fix: the bug")])
                             (e "ss-a" 2 :tool "file contents here")
                             (e "ss-a" 3 :assistant "step 3 on another card" nil
                                {:transcript/kanban-task-id "card-2"})]
                            (map #(e "ss-a" % :assistant (str "step " %)) (range 4 12))
                            [(e "ss-a" 12 :assistant "")
                             (e "ss-a" 13 :assistant final-text)]))}
   "ss-b"   {:project "hive-mcp" :modified (- now 7200000)
             :entries [(e "ss-b" 0 :user "write docs")
                       (e "ss-b" 1 :assistant "" [(tc "file_write" "{\"file_path\":\"README.md\"}" "ok")]
                          {:transcript/kanban-task-id "card-1"})]}
   "e3-c"   {:project "dirge" :modified (- now 500000)
             :entries [(e "e3-c" 0 :user "nothing about bugs here")
                       (e "e3-c" 1 :system "LLM error: 529 overloaded")]}
   "rs-1"   {:project "dirge" :modified (- now 600000)
             :entries [(e "rs-1" 0 :user "go" nil {:transcript/run-id "r-s1"})
                       (e "rs-1" 1 :assistant "first run done" nil {:transcript/run-id "r-s1"})
                       (e "rs-1" 0 :user "again" nil {:transcript/run-id "r-s2"})
                       (e "rs-1" 1 :assistant "second run done" nil {:transcript/run-id "r-s2"})]}
   "busy-1" {:project "hive-mcp" :modified (- now 2000) :entries [(e "busy-1" 0 :user "bug hidden")]}
   "unk-1"  {:project "dirge" :modified (- now 3000) :entries [(e "unk-1" 0 :user "bug hidden")]}
   "bad-1"  {:project "dirge" :modified (- now 4000) :entries []}})

(def ^:private jsonl-lines
  ["{\"turn\":1,\"role\":\"user\",\"content\":\"hello from jsonl\",\"cost_usd\":0.25}"
   "{\"turn\":2,\"role\":\"assistant\",\"content\":\"\",\"tool_calls\":[{\"id\":\"1\",\"function\":{\"name\":\"bash\",\"arguments\":\"{\\\"command\\\":\\\"ls\\\"}\"}}]}"
   ""
   "{\"turn\":3,\"role\":\"assistant\",\"content\":\"jsonl done, no bug\",\"cost_usd\":0.5}"])

(def ^:private parent-map
  {"ss-a" "coordinator:s1" "ss-b" "coordinator:s1" "e3-c" "coordinator:s2" "busy-1" "coordinator:s2"})

(def ^:private chat-runs
  "run-id -> {:row run-summary :tip tip-summary}."
  {"r-a1" {:row {:run-id "r-a1" :agent-id "ss-a" :project-id "hive-mcp" :model "m1"
                 :created (- now 5000) :parent-point nil}
           :tip {:seq 4 :turn 2 :ended? true}}
   "r-a2" {:row {:run-id "r-a2" :agent-id "ss-a" :project-id "hive-mcp" :model "m1"
                 :created (- now 1000) :parent-point {:run-id "r-a1" :seq 4 :turn 2}}
           :tip {:seq 6 :turn 3 :ended? false}}
   "r-c"  {:row {:run-id "r-c" :agent-id "e3-c" :project-id "dirge" :model "m2"
                 :created (- now 300) :parent-point nil}
           :tip nil}
   "r-b1" {:row {:run-id "r-b1" :agent-id "busy-1" :project-id "hive-mcp" :model "m1"
                 :created (- now 2000) :parent-point nil :kanban-task-id "card-1"}
           :tip {:seq 1 :turn 0 :ended? false}}
   "r-s1" {:row {:run-id "r-s1" :agent-id "rs-1" :project-id "dirge" :model "m2"
                 :created (- now 700000) :parent-point nil}
           :tip {:seq 2 :turn 1 :ended? true}}
   "r-s2" {:row {:run-id "r-s2" :agent-id "rs-1" :project-id "dirge" :model "m2"
                 :created (- now 650000) :parent-point nil}
           :tip {:seq 2 :turn 1 :ended? true}}
   "r-x"  {:row {:run-id "r-x" :agent-id nil :project-id "global" :model "m3"
                 :created nil :parent-point nil}
           :tip nil}})

(def ^:private runs-port
  {:list-runs (fn [] (r/ok (mapv :row (vals (into (sorted-map) chat-runs)))))
   :run-tip   (fn [id] (r/ok (get-in chat-runs [id :tip])))})

(def ^:private failing-runs-port
  {:list-runs (fn [] (r/err :chat-point/unreadable {:message "store down"}))
   :run-tip   (fn [_] (r/err :chat-point/unreadable {:message "store down"}))})

(def ^:private card-1
  {:id "card-1" :status "review"
   :tags ["kanban" "review" "ling:ss-b" "ling:ghost" "chat-run:r-a2" "agent-session:coordinator:s2"]
   :claim {:owner "coordinator:s2" :since "2026-12-06T15:39:40-0300"}
   :closed-at now})

(def ^:private cards-port
  (fn [id] (if (= id "card-1")
             (r/ok card-1)
             (r/err :transcript/card-not-found {:card id :message (str "No kanban card " id)}))))

(def ^:private parent-index
  (reify src/ParentIndex
    (parent-of [_ agent-id] (get parent-map agent-id))))

(defrecord ThrowingSource []
  src/TranscriptSource
  (list-transcripts [_] (throw (ex-info "disk gone" {})))
  (read-entries [_ _] (throw (ex-info "disk gone" {}))))

(defn- fixture
  "A temp root holding <root>/jsonl/j-old.jsonl and one Datalevin store dir
   per `datalevin-runs` agent, with mtimes set from the fixture. Returns
   {:root path :source TranscriptSource :opened (atom [agent-id ...])}.
   The reader is read-dir-with over injected store fns: `make` records the
   open, fails for bad-1, and the writer probe names busy-1's writer and
   answers nil (unknown) for unk-1."
  []
  (let [root   (doto (io/file (System/getProperty "java.io.tmpdir")
                              (str "transcript-golden-" (random-uuid)))
                 .mkdirs)
        jdir   (doto (io/file root "jsonl") .mkdirs)
        droot  (doto (io/file root "datalevin") .mkdirs)
        opened (atom [])
        jfile  (io/file jdir "j-old.jsonl")]
    (spit jfile (str (str/join "\n" jsonl-lines) "\n"))
    (.setLastModified jfile 1000000)
    (doseq [[agent {:keys [project modified]}] datalevin-runs]
      (let [d (doto (io/file droot project agent) .mkdirs)
            f (io/file d "data.mdb")]
        (spit f "x")
        (.setLastModified f modified)))
    (let [ops      {:make         (fn [{:keys [agent-id]}]
                                    (swap! opened conj agent-id)
                                    (if (= agent-id "bad-1")
                                      (r/err :transcript-store/exception {:msg "lock file unreadable"})
                                      (r/ok agent-id)))
                    :query        (fn [store agent-id]
                                    (r/ok (get-in datalevin-runs [store :entries] [{:wrong agent-id}])))
                    :close        (fn [_] nil)
                    :live-writers (fn [agent-id]
                                    (case agent-id
                                      "busy-1" [{:slave/id "busy-1"}]
                                      "unk-1"  nil
                                      []))}
          read-dir (fn [dir agent-id] (src/read-dir-with ops dir agent-id))]
      {:root   (str root)
       :opened opened
       :source (src/composite [(src/->JsonlSource (str jdir))
                               (src/->DatalevinSource (str droot) read-dir)])})))

(defn- answer
  "The handler's answer as data: the decoded JSON body of a success, the
   text of an error, the temp root replaced by <root>."
  [root resp]
  (let [scrub (fn [s] (str/replace s root "<root>"))]
    (walk/postwalk
     #(if (string? %) (scrub %) %)
     (cond-> (dissoc resp :text)
       (:isError resp)       (assoc :error-text (:text resp))
       (not (:isError resp)) (assoc :body (json/read-str (:text resp) :key-fn keyword))))))

(def ^:private cases
  "case id -> [ports params]. ports :std is the fixture with every port;
   :runs-down swaps in an unreadable chat-point store; :throwing replaces
   the source by one that throws."
  {:help                     [:std {:command "help"}]
   :unknown-verb             [:std {:command "bogus"}]
   :no-verb                  [:std {}]
   :list                     [:std {:command "list"}]
   :list-limit-string        [:std {:command "list" :limit "2"}]
   :list-limit-zero          [:std {:command "list" :limit 0}]
   :list-limit-word          [:std {:command "list" :limit "many"}]
   :list-since               [:std {:command "list" :since "1h"}]
   :list-since-bad           [:std {:command "list" :since "soonish"}]
   :list-agent-prefix        [:std {:command "list" :agent "ss-"}]
   :list-agent-glob          [:std {:command "list" :agent "*-1"}]
   :list-id-alias            [:std {:command "list" :id "e3"}]
   :list-project             [:std {:command "list" :project " dirge "}]
   :list-project-id          [:std {:command "list" :project_id "hive-mcp"}]
   :list-parent              [:std {:command "list" :parent "coordinator:s1"}]
   :list-injected-caller     [:std {:command "list" :agent_id "coordinator:caller" :limit 3}]
   :list-runs-down           [:runs-down {:command "list" :limit 2}]
   :list-throwing            [:throwing {:command "list"}]
   :list-card                [:std {:command "list" :card "card-1"}]
   :list-card-id-key         [:std {:command "list" :card_id " card-1 "}]
   :list-card-unknown        [:std {:command "list" :card "card-x"}]
   :list-card-runs-down      [:runs-down {:command "list" :card "card-1"}]
   :runs                     [:std {:command "runs"}]
   :runs-limit               [:std {:command "runs" :limit "1"}]
   :runs-limit-negative      [:std {:command "runs" :limit -1}]
   :runs-parent              [:std {:command "runs" :parent "coordinator:s2"}]
   :runs-since               [:std {:command "runs" :since "2s"}]
   :runs-agent               [:std {:command "runs" :agent "ss-a"}]
   :runs-down                [:runs-down {:command "runs"}]
   :find                     [:std {:command "find" :query "bug"}]
   :find-search-alias        [:std {:command "search" :query "BUG" :limit 2}]
   :find-regex-role          [:std {:command "find" :query "/[0-9a-f]{7}\\]/" :role "tool"}]
   :find-tool                [:std {:command "find" :query "README" :tool " file_write "}]
   :find-runs-cap            [:std {:command "find" :query "bug" :runs "2"}]
   :find-runs-zero           [:std {:command "find" :query "bug" :runs 0}]
   :find-no-query            [:std {:command "find"}]
   :find-bad-regex           [:std {:command "find" :query "/(/"}]
   :find-project             [:std {:command "find" :query "bug" :project "dirge"}]
   :find-runs-down           [:runs-down {:command "find" :query "bug"}]
   :find-card                [:std {:command "find" :card "card-1"}]
   :find-card-dash-key       [:std {:command "search" :card-id "card-1" :limit 2}]
   :find-card-query          [:std {:command "find" :card "card-1" :query "docs"}]
   :find-card-role-tool      [:std {:command "find" :card "card-1" :role "assistant" :tool "file_write"}]
   :find-card-full           [:std {:command "find" :card "card-1" :full "true"}]
   :find-card-max-chars      [:std {:command "find" :card "card-1" :max_chars "5"}]
   :find-card-max-chars-zero [:std {:command "find" :card "card-1" :max_chars 0}]
   :find-card-limit-zero     [:std {:command "find" :card "card-1" :limit 0}]
   :find-card-bad-regex      [:std {:command "find" :card "card-1" :query "/(/"}]
   :find-card-unknown        [:std {:command "find" :card "card-x"}]
   :find-card-runs-down      [:runs-down {:command "find" :card "card-1"}]
   :digest-one               [:std {:command "digest" :agent "ss-a"}]
   :digest-agent-id          [:std {:command "digest" :agent_id "ss-b"}]
   :digest-parent            [:std {:command "digest" :parent "coordinator:s1"}]
   :digest-glob              [:std {:command "digest" :agent "*-1"}]
   :digest-glob-limit        [:std {:command "digest" :agent "*" :limit 2}]
   :digest-glob-down         [:runs-down {:command "digest" :agent "*-1"}]
   :digest-ghost             [:std {:command "digest" :agent "ghost"}]
   :digest-no-agent          [:std {:command "digest"}]
   :digest-busy              [:std {:command "digest" :agent "busy-1"}]
   :query                    [:std {:command "query" :agent_id "ss-b"}]
   :query-agent-id-key       [:std {:command "query" :agent-id "ss-b"}]
   :query-full               [:std {:command "query" :agent_id "ss-a" :full "yes"}]
   :query-max-chars          [:std {:command "query" :agent_id "ss-a" :max_chars "20"}]
   :query-max-chars-kw       [:std {:command "query" :agent_id "ss-a" :max-chars 30 :full true}]
   :query-max-chars-zero     [:std {:command "query" :agent_id "ss-a" :max_chars 0}]
   :query-max-chars-word     [:std {:command "query" :agent_id "ss-a" :max_chars "lots"}]
   :query-jsonl              [:std {:command "query" :agent_id "j-old"}]
   :query-busy               [:std {:command "query" :agent_id "busy-1"}]
   :query-unknown-store      [:std {:command "query" :agent_id "unk-1"}]
   :query-open-fails         [:std {:command "query" :agent_id "bad-1"}]
   :query-nobody             [:std {:command "query" :agent_id "nobody"}]
   :query-no-agent           [:std {:command "query" :agent_id "  "}]
   :tail                     [:std {:command "tail" :agent_id "ss-a"}]
   :tail-n                   [:std {:command "tail" :agent_id "ss-a" :n "3"}]
   :tail-n-zero              [:std {:command "tail" :agent_id "ss-a" :n 0}]
   :tail-n-word              [:std {:command "tail" :agent_id "ss-a" :n "eight"}]
   :tail-n-float             [:std {:command "tail" :agent_id "ss-a" :n 2.5}]
   :tail-full                [:std {:command "tail" :agent_id "ss-a" :n 1 :full true}]
   :since                    [:std {:command "since" :agent_id "ss-a" :turn "11"}]
   :since-default            [:std {:command "since" :agent_id "j-old"}]
   :since-turn-word          [:std {:command "since" :agent_id "ss-a" :turn "x"}]
   :since-max-chars          [:std {:command "since" :agent_id "ss-a" :turn 12 :max_chars 4}]
   :report                   [:std {:command "report" :agent_id "ss-a"}]
   :report-final-alias       [:std {:command "final" :agent_id "e3-c"}]
   :report-jsonl             [:std {:command "report" :agent_id "j-old"}]
   :report-nobody            [:std {:command "report" :agent_id "nobody"}]
   :report-no-agent          [:std {:command "report"}]
   :report-ambiguous         [:std {:command "report" :agent_id "rs-1"}]
   :report-run-id            [:std {:command "report" :agent_id "rs-1" :run_id "r-s1"}]
   :report-run-id-dash       [:std {:command "report" :agent_id "rs-1" :run-id " r-s2 "}]
   :report-unknown-run       [:std {:command "report" :agent_id "rs-1" :run_id "r-zz"}]
   :report-runs-down         [:runs-down {:command "report" :agent_id "ss-a"}]
   :stats                    [:std {:command "stats" :agent_id "ss-a"}]
   :stats-jsonl              [:std {:command "stats" :agent_id "j-old"}]
   :replay                   [:std {:command "replay" :agent_id "j-old"}]
   :replay-system            [:std {:command "replay" :agent_id "e3-c"}]
   :tail-throwing            [:throwing {:command "tail" :agent_id "x"}]
   :report-throwing          [:throwing {:command "report" :agent_id "x"}]
   :find-card-throwing       [:throwing {:command "find" :card "card-1"}]})

(defn- run-case
  "{:answer data :opened [agent-id ...]} of one case over a fresh fixture."
  [[ports-kind params]]
  (let [{:keys [root source opened]} (fixture)
        ports {:source  (if (= ports-kind :throwing) (->ThrowingSource) source)
               :parents parent-index
               :runs    (if (= ports-kind :runs-down) failing-runs-port runs-port)
               :cards   cards-port
               :now-ms  (constantly now)}]
    {:answer (answer root (transcript/handle-transcript ports params))
     :opened @opened}))

(defn- run-all []
  (into (sorted-map) (map (fn [[id c]] [id (run-case c)])) cases))

(deftest every-verb-answers-as-locked
  (let [actual (run-all)
        path   (golden/anchor 'hive-mcp.tools.consolidated.transcript-golden-test golden-path)
        stored (golden/read-golden path)]
    (if (nil? stored)
      (golden/assert-golden path actual)
      (do (is (= (set (keys stored)) (set (keys actual))) "the case set is the locked one")
          (doseq [id (keys actual)]
            (is (= (get stored id) (get actual id)) (str "case " id)))))))

(deftest no-case-opens-a-store-twice-or-a-refused-store
  (doseq [[id {:keys [opened]}] (run-all)]
    (is (= (count opened) (count (distinct opened))) (str "case " id " opens a store once"))
    (is (not-any? #{"busy-1" "unk-1"} opened) (str "case " id " never opens a refused store"))))

(deftest run-row-is-locked
  (is (= {:run-id "r" :kanban-task-id "c" :parent-id "p"}
         (transcript/run-row {:run-id "r"} {:run/meta {:kanban-task-id "c" :parent-id "p"}})))
  (is (= {:run-id "r" :kanban-task-id false}
         (transcript/run-row {:run-id "r"} {:run/meta {:kanban-task-id false :parent-id nil}})))
  (is (= {:run-id "r"} (transcript/run-row {:run-id "r"} {:run/meta "not a map"})))
  (is (= {:run-id "r"} (transcript/run-row {:run-id "r"} nil))))
