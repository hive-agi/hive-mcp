(ns hive-mcp.agent.transcript-exact-run-fixture-test
  "RED/GREEN lifecycle fixture for reading an ENDED run's transcript.

   Card 20261128010827-78c304b8. `project transcript report agent_id=<X>`
   answers :transcript/store-busy (\"Store is held by a live writer; not
   opened\") for a run that has ENDED. Cause under test:
   `transcript-source/live-writers-fn` returns every swarm registry row whose
   agent id matches, and `store-decision` treats ANY row as a writer
   (\"Every row the registry returns counts as a writer, finished or not\").
   A terminal row therefore pins the store to :busy forever.

   The seam is the one that already exists and is already injected:
     `store-decision` [{:keys [registry-holds legacy-holds live-writers]} dir]
     `read-dir-with`  [{:keys [make query close] :as ops} dir agent-id]

   Every case is a pure call through those ports over a TEMPORARY directory,
   with an injected opener/query/close and an injected live-writers probe. No
   real Datalevin store is opened, no swarm registry is read, no with-redefs,
   no src/ change. Case (a) is RED against unchanged source; (b), (c) and (e)
   are the fail-closed guards that must stay GREEN."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-mcp.agent.transcript-source :as src]
            [hive-mcp.tools.consolidated.transcript :as transcript]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Fixture helpers — temp dir, injected ports, MCP body
;; =============================================================================

(defn- temp-root
  "A fresh temp dir. The ONLY store root this fixture ever touches."
  []
  (doto (io/file (System/getProperty "java.io.tmpdir")
                 (str "tr-exact-run-" (random-uuid)))
    (.mkdirs)))

(defn- store-dir!
  "Create <root>/<project>/<agent-id> holding a data.mdb — the shape
   `DatalevinSource/store-dirs` recognises as a store. Returns the File."
  [root project agent-id]
  (let [d (io/file root project agent-id)]
    (.mkdirs d)
    (spit (io/file d "data.mdb") "")
    d))

(def ^:private agent-id "ling-x")

(defn- final-entries
  "One finished run's persisted entries for `aid`: a user turn, then the
   assistant turn that is the final report."
  [aid]
  [{:transcript/agent-id aid :transcript/turn 1 :transcript/role :user
    :transcript/content "do the thing"}
   {:transcript/agent-id aid :transcript/turn 2 :transcript/role :assistant
    :transcript/content "FINAL: the thing is done"}])

(defn- counting-ops
  "read-dir-with ops with a counted opener and query. `probes` are the
   `store-decision` probes (:registry-holds :legacy-holds :live-writers);
   `entries` is what the query answers once the store is open."
  [probes entries]
  (let [opens   (atom 0)
        queries (atom 0)]
    {:opens   opens
     :queries queries
     :ops     (merge {:make  (fn [_] (swap! opens inc) (r/ok ::store))
                      :query (fn [_ _] (swap! queries inc) (r/ok entries))
                      :close (fn [_] nil)}
                     probes)}))

(defn- terminal-row
  "The swarm registry row of an agent whose run has ENDED."
  [aid]
  [{:slave/id aid :slave/status :terminated}])

(defn- live-row
  "The swarm registry row of an agent still writing."
  [aid status]
  [{:slave/id aid :slave/status status}])

(defn- body
  "The JSON body of an MCP-json envelope."
  [response]
  (json/read-str (:text response) :key-fn keyword))

(defrecord StubSource [entries-by-agent]
  src/TranscriptSource
  (list-transcripts [_] (r/ok []))
  (read-entries [_ aid]
    (if-let [es (get entries-by-agent aid)]
      (r/ok es)
      (r/err :transcript/not-found {:agent-id aid :source :stub}))))

(defn- stub-source
  "A TranscriptSource answering `entries` for `agent-id`. A pre-wrapped
   Result is unwrapped: read-entries wraps its own answer, so a caller that
   passes (r/ok [...]) still yields one Result, never a Result of a Result."
  [entries]
  (->StubSource {agent-id (if (and (map? entries) (contains? entries :ok))
                            (:ok entries)
                            entries)}))

;; =============================================================================
;; (a) EXACT RUN, terminal registered writer STILL REGISTERED  —  THE RED CASE
;;
;; The run has ended: its registry row is still present but terminal
;; (:terminated / :dead), and the store dir is complete. The read MUST
;; succeed and return the persisted final entries. Today it answers
;; :transcript/store-busy because `store-decision` counts ANY row as a writer.
;; =============================================================================

(deftest a-ended-run-terminal-row-must-be-readable--RED-test
  (doseq [terminal [:terminated :dead]]
    (let [root (temp-root)
          dir  (str (store-dir! root "global" agent-id))
          ;; A handle-truth probe is supplied, as PRODUCTION has one: the
          ;; loaded hive-agent exposes handle-counts, so `legacy-holds` is
          ;; present and answers 0 (nobody holds this dir). The ended-row
          ;; relaxation is licensed by that probe answering "no holder", NOT
          ;; by the status alone. See case (i) for the blind counterpart.
          {:keys [opens ops]} (counting-ops
                               {:legacy-holds (fn [_] 0)
                                :live-writers (fn [aid] (live-row aid terminal))}
                               (final-entries agent-id))
          res  (src/read-dir-with ops dir agent-id)]
      (testing (str "an ENDED run (terminal row " terminal ", no outstanding handle) is not a live writer")
        (is (not (src/unopened? res))
            (str "RED: a terminal registered writer must not pin the store to :busy; got "
                 (pr-str res))))
      (testing "the read returns the persisted final entries"
        (is (r/ok? res) (pr-str res))
        (is (= [1 2] (mapv :transcript/turn (:ok res))))
        (is (= "FINAL: the thing is done" (:transcript/content (last (:ok res)))))
        (is (pos? @opens))))))

(deftest a2-ended-run-report-must-not-answer-store-busy--RED-test
  (let [root (temp-root)
        _    (store-dir! root "global" agent-id)
        source (src/->DatalevinSource
                (str root)
                (fn [dir aid]
                  (src/read-dir-with
                   {:make  (fn [_] (r/ok ::store))
                    :query (fn [_ _] (r/ok (final-entries aid)))
                    :close (fn [_] nil)
                    ;; handle-truth present and answering 0, as PRODUCTION has
                    ;; it (loaded hive-agent exposes handle-counts).
                    :legacy-holds (fn [_] 0)
                    :live-writers (fn [a] (live-row a :terminated))}
                   dir aid)))
        res (transcript/handle-transcript {:source source}
                                          {:command "report" :agent_id agent-id})]
    (is (not (:isError res))
        (str "RED: `project transcript report` for an ended run must not answer store-busy; got "
             (:text res)))
    (when-not (:isError res)
      (is (= "FINAL: the thing is done" (:final-text (body res)))))))

;; =============================================================================
;; (b) LIVE WRITER  —  must STAY fail-closed
;; =============================================================================

(deftest b-a-live-writer-stays-fail-closed-test
  (let [dir (str (store-dir! (temp-root) "global" agent-id))]
    (doseq [status [:working :busy :idle]]
      (let [{:keys [opens ops]} (counting-ops
                                 {:live-writers (fn [aid] (live-row aid status))}
                                 (final-entries agent-id))]
        (is (= :busy (src/store-decision ops dir)) (str "decision for a live " status))
        (is (= :transcript/store-busy (:error (src/read-dir-with ops dir agent-id)))
            (str "a live " status " writer refuses the read"))
        (is (zero? @opens) (str "make was never called for a live " status " writer"))))))

;; =============================================================================
;; (c) TERMINAL ROW WITH AN OUTSTANDING HANDLE  —  must STAY fail-closed
;;
;; A handle outranks a stale status: the dir is genuinely held, so it is never
;; :free and no second handle may be opened.
;;
;; DIVERGENCE RECORDED: the card predicted :busy here. The shipped contract
;; answers :shared for `registry-holds` — the registry hands back the WRITER'S
;; connection, so the reader shares it and opens no second handle (the card's
;; own acceptance criterion). The non-shareable, pre-registry count
;; (`legacy-holds`) is the one that answers :busy. Both are asserted below.
;; =============================================================================

(deftest c-an-outstanding-handle-outranks-a-stale-terminal-status-test
  (let [dir (str (store-dir! (temp-root) "global" agent-id))]
    (testing "registry-holds positive: held -> never :free; shares the writer's connection"
      (let [{:keys [opens ops]} (counting-ops
                                 {:registry-holds (fn [_] 1)
                                  :live-writers   (fn [aid] (live-row aid :terminated))}
                                 (final-entries agent-id))]
        (is (not= :free (src/store-decision ops dir))
            "a held dir is never free, however stale the writer's status")
        (is (= :shared (src/store-decision ops dir))
            "CARD EXPECTED :busy; the shipped contract is :shared. DIVERGENCE RECORDED: :shared is the safe answer here — make-store reuses the registry's held conn, so no SECOND Datalevin handle is opened.")
        (is (= (final-entries agent-id) (:ok (src/read-dir-with ops dir agent-id))))
        (is (= 1 @opens) "the shared path opens exactly once (no second handle)")))
    (testing "a NON-shareable (pre-registry) handle outranks the stale status -> :busy, make never called"
      (let [{:keys [opens ops]} (counting-ops
                                 {:legacy-holds (fn [_] 1)
                                  :live-writers (fn [aid] (live-row aid :terminated))}
                                 (final-entries agent-id))]
        (is (= :busy (src/store-decision ops dir)))
        (is (= :transcript/store-busy (:error (src/read-dir-with ops dir agent-id))))
        (is (zero? @opens) "make was never called while a non-shareable handle is outstanding")))))

;; =============================================================================
;; (d) CLOSED ARCHIVE  —  terminal row, no handle  ->  :free, opens and reads
;; =============================================================================

(deftest d-a-closed-archive-is-free-and-readable-test
  (let [dir (str (store-dir! (temp-root) "global" agent-id))
        {:keys [opens ops]} (counting-ops
                             {:registry-holds (fn [_] 0)
                              :legacy-holds   (fn [_] 0)
                              :live-writers   (fn [_] [])}
                             (final-entries agent-id))]
    (is (= :free (src/store-decision ops dir)))
    (is (= (final-entries agent-id) (:ok (src/read-dir-with ops dir agent-id))))
    (is (= 1 @opens))))

;; =============================================================================
;; (e) UNKNOWN STATE  —  swarm registry unreadable  —  must STAY fail-closed
;; =============================================================================

(deftest e-an-unreadable-registry-stays-unknown-test
  (let [dir (str (store-dir! (temp-root) "global" agent-id))
        {:keys [opens ops]} (counting-ops
                             {:live-writers (fn [_] nil)}
                             (final-entries agent-id))]
    (is (= :unknown (src/store-decision ops dir)))
    (is (= :transcript/store-unknown (:error (src/read-dir-with ops dir agent-id))))
    (is (zero? @opens) "make was never called when no writer can be ruled out")))

;; =============================================================================
;; (f) AGENT-ID REUSE AMBIGUITY  —  recorded, not silently passed
;;
;; Two sequential runs in the SAME store dir under the SAME agent id. The
;; store is keyed by agent-id alone and the persisted entry schema
;; (hive-agent.loop.transcript.store/transcript-schema) declares NO run or
;; chat-point id attribute, so the reader returns BOTH runs merged and there
;; is no way to select the exact one. `report` then answers the newest run's
;; final while its turn count spans both runs.
;; =============================================================================

;; Real reused runs RESTART their turn counter at 0 (bb-ling :start-turn 0),
;; so turn 0 appears twice and no turn-based split is sound.
(def ^:private run-1
  [{:transcript/agent-id agent-id :transcript/turn 0 :transcript/role :user
    :transcript/content "run 1: first prompt"}
   {:transcript/agent-id agent-id :transcript/turn 1 :transcript/role :assistant
    :transcript/content "FINAL run 1"}])

(def ^:private run-2
  [{:transcript/agent-id agent-id :transcript/turn 0 :transcript/role :user
    :transcript/content "run 2: first prompt"}
   {:transcript/agent-id agent-id :transcript/turn 1 :transcript/role :assistant
    :transcript/content "FINAL run 2"}])

(deftest f-re-used-agent-id-is-ambiguous-and-has-no-run-selector-test
  (let [dir (str (store-dir! (temp-root) "global" agent-id))
        merged (vec (concat run-1 run-2))
        {:keys [ops]} (counting-ops {:live-writers (fn [_] [])} merged)
        res (src/read-dir-with ops dir agent-id)]
    (is (r/ok? res))
    (testing "the reader returns BOTH runs merged: one store dir, one agent id"
      (is (= 4 (count (:ok res))))
      (is (= [0 1 0 1] (mapv :transcript/turn (:ok res)))
          "a reused id RESTARTS its turn counter: turn 0 appears twice")
      (is (= ["FINAL run 1" "FINAL run 2"]
             (mapv :transcript/content (filter #(= :assistant (:transcript/role %)) (:ok res))))))
    (testing "legacy rows carry no run id"
      (is (not-any? #(contains? % :transcript/run-id) (:ok res))))
    (testing "`report` on legacy rows of a reused id is an EXPLICIT ambiguous status, never the newest final passed off as THE run's"
      (let [report (transcript/final-report agent-id (:ok res) {:known-runs ["run-A" "run-B"]})]
        (is (= :transcript/ambiguous-runs (:status report)))
        (is (true? (:incomplete? report)))
        (is (= ["run-A" "run-B"] (:run-ids report)))))
    (testing "asking for one run of legacy rows is unattributed, with no payload: never split on turn 0"
      (let [report (transcript/final-report agent-id (:ok res)
                                            {:run-id "run-A" :known-runs ["run-A" "run-B"]})]
        (is (= :transcript/run-unattributed (:status report)))
        (is (nil? (:final-text report)))
        (is (zero? (:entries report)))))
    (testing "through the public MCP `report`: same explicit status, run_ids listed"
      (let [b (body (transcript/handle-transcript
                     {:source (stub-source (:ok res))
                      :runs   {:list-runs (constantly (r/ok [{:run-id "run-A" :agent-id agent-id}
                                                             {:run-id "run-B" :agent-id agent-id}
                                                             {:run-id "run-Z" :agent-id "other"}]))
                               :run-tip   (constantly (r/ok nil))}}
                     {:command "report" :agent_id agent-id}))]
        (is (= "transcript/ambiguous-runs" (:status b)))
        (is (= ["run-A" "run-B"] (:run-ids b)))))))

;; =============================================================================
;; (j) STAMPED RUNS  —  exact-run readback by :transcript/run-id
;;
;; Rows written after the hive-agent writer stamps :transcript/run-id (the
;; run's chat-point id). Two runs on ONE agent id, turn 0 twice: run_id
;; partitions them exactly; without run_id the answer is explicit.
;; =============================================================================

(defn- stamped [run turn role content]
  {:transcript/agent-id agent-id :transcript/run-id run :transcript/turn turn
   :transcript/role role :transcript/content content})

(def ^:private two-stamped-runs
  [(stamped "run-ONE" 0 :user "one: prompt")
   (stamped "run-ONE" 1 :assistant "one: working")
   (stamped "run-ONE" 2 :assistant "FINAL-ONE")
   (stamped "run-TWO" 0 :user "two: prompt")
   (stamped "run-TWO" 1 :assistant "FINAL-TWO")])

(defn- report-call [entries params]
  (body (transcript/handle-transcript
         {:source (stub-source entries)
          :runs   {:list-runs (constantly (r/ok [{:run-id "run-ONE" :agent-id agent-id}
                                                 {:run-id "run-TWO" :agent-id agent-id}]))
                   :run-tip   (constantly (r/ok nil))}}
         (merge {:command "report" :agent_id agent-id} params))))

(deftest j-stamped-runs-are-read-back-exactly-by-run-id-test
  (testing "run_id selects exactly that run's rows and final"
    (let [one (report-call two-stamped-runs {:run_id "run-ONE"})
          two (report-call two-stamped-runs {:run_id "run-TWO"})]
      (is (= "FINAL-ONE" (:final-text one)))
      (is (= 3 (:entries one)))
      (is (= 2 (:turns one)))
      (is (= "run-ONE" (:run-id one)))
      (is (nil? (:status one)) "a complete exact run carries no status")
      (is (= "FINAL-TWO" (:final-text two)))
      (is (= 2 (:entries two)))
      (is (= 5 (+ (:entries one) (:entries two))) "the two runs partition the store")))
  (testing "without run_id two stamped runs are an explicit ambiguity"
    (let [b (report-call two-stamped-runs {})]
      (is (= "transcript/ambiguous-runs" (:status b)))
      (is (true? (:incomplete? b)))
      (is (= ["run-ONE" "run-TWO"] (:run-ids b)))))
  (testing "a run id nobody recorded is unknown, never the newest final"
    (let [b (report-call two-stamped-runs {:run_id "run-NOPE"})]
      (is (= "transcript/unknown-run" (:status b)))
      (is (nil? (:final-text b)))))
  (testing "stamped rows beside legacy rows are ambiguous without run_id"
    (let [mixed (into [{:transcript/agent-id agent-id :transcript/turn 0
                        :transcript/role :assistant :transcript/content "LEGACY"}]
                      (take 3 two-stamped-runs))]
      (is (= :transcript/ambiguous-runs (:status (transcript/final-report agent-id mixed))))))
  (testing "ONE stamped run, no run_id: an ordinary report, unchanged"
    (let [b (report-call (vec (take 3 two-stamped-runs)) {})]
      (is (= "FINAL-ONE" (:final-text b)))
      (is (nil? (:status b)))
      (is (= "run-ONE" (:final-run-id b)))))
  (testing "legacy rows of a NON-reused id (one recorded run, or none): the old report, unchanged"
    (doseq [known [[] ["run-ONE"]]]
      (let [b (transcript/final-report agent-id (final-entries agent-id) {:known-runs known})]
        (is (= (transcript/final-report agent-id (final-entries agent-id)) b) (pr-str known))
        (is (= "FINAL: the thing is done" (:final-text b)))
        (is (not (contains? b :status)))
        (is (not (contains? b :run-ids)))))))

;; =============================================================================
;; (g) EXPLICIT INCOMPLETE / LOCKED  —  the requirement
;;
;; When a complete final is genuinely unavailable the answer must be an
;; explicit, run-specific unavailable/incomplete status — NOT a silent empty
;; report and NOT store-busy. Today an opened store whose query answers no
;; entries yields a well-formed but empty report (nil final-text, 0 turns,
;; ending \"unknown\"), which is indistinguishable from a real empty run.
;; =============================================================================

(deftest g-an-unavailable-final-must-be-an-explicit-status--RED-test
  (let [res (transcript/handle-transcript {:source (stub-source (r/ok []))}
                                          {:command "report" :agent_id agent-id})
        report (when-not (:isError res) (body res))]
    (is (not (:isError res)))
    (is (or (:isError res)
            (:status report)
            (:incomplete? report)
            (:unavailable report))
        (str "RED: an unavailable final must be an explicit run-specific "
             "unavailable/incomplete status, not a silent empty report; got "
             (pr-str report)))))

;; =============================================================================
;; (h) FIXED-REGISTRATION / DETERMINISTIC COMMAND OWNERSHIP
;;
;; Two live registrations of the tool name `transcript`: hive-mcp CORE
;; (tools.consolidated.transcript) owns `report`; the hive-agent ADDON
;; (hive-agent.transcript.mcp-tools) does not. Whichever registration wins,
;; `report` is unanswerable from the addon. Pinned here from a fixed,
;; explicitly constructed registration set — never the ambient global order.
;; =============================================================================

(def ^:private core-verbs-expected
  "The CORE transcript verb set: the commands the tool's own help lists, plus
   the two accepted aliases. Read from the help response, not from here."
  #{"help" "list" "runs" "find" "search" "digest" "query" "tail" "since"
    "report" "final" "stats" "replay"})

(def ^:private addon-verbs-measured
  "The ADDON's verb set as MEASURED by the operator (2026-11-28T04:21Z):
   `multi operations[{tool:transcript, command:help}]` -> [get list run runs
   search stats]. Recorded, because hive-agent (the addon) is not on the
   public build's classpath. When it IS present, the h3 leg below reads the
   addon's own unknown-command verb list instead of trusting this."
  #{"get" "list" "run" "runs" "search" "stats"})

(defn- core-help
  "The core tool's help response, from a fixed injected source (no store)."
  []
  (body (transcript/handle-transcript {:source (stub-source (r/ok []))}
                                      {:command "help"})))

(deftest h-transcript-command-ownership-is-fixed-registration-test
  (testing "h1: the CORE dispatcher answers `report` for a fixed injected source"
    (let [res (transcript/handle-transcript
               {:source (stub-source (r/ok (final-entries agent-id)))}
               {:command "report" :agent_id agent-id})]
      (is (not (:isError res)))
      (is (not (re-find #"(?i)unknown transcript command" (str (:text res)))))
      (is (= "FINAL: the thing is done" (:final-text (body res))))))

  (testing "h2: the CORE verb set, read from the tool's own help response"
    (let [help   (core-help)
          listed (set (map :command (:commands help)))
          verbs  (conj (into listed #{"search" "final"}) "help")]
      (is (= core-verbs-expected verbs)
          "core's verb set drifted from the fixture's expectation")
      (is (contains? verbs "report") "core owns `report`")
      (is (contains? verbs "final")  "core owns the `final` alias of `report`")
      (doseq [c ["report" "final"]]
        (let [res (transcript/handle-transcript
                   {:source (stub-source (r/ok (final-entries agent-id)))}
                   {:command c :agent_id agent-id})]
          (is (not (re-find #"(?i)unknown transcript command" (str (:text res)))) c)))))

  (testing "h3: the ADDON verb set, if hive-agent is on this classpath"
    (if-let [addon (try (requiring-resolve 'hive-agent.transcript.mcp-tools/handle-transcript)
                        (catch Throwable _ nil))]
      (let [parsed (read-string (:text (addon {:command "__not_a_command__"})))
            verbs  (set (map str (get-in parsed [:details :available])))]
        (is (= addon-verbs-measured verbs)
            "the addon's verb set drifted from the measurement")
        (is (not (contains? verbs "report"))
            "the addon does not own `report`: it answers unknown-command"))
      ;; hive-agent is absent from the public build: h3 is SKIPPED, and said so.
      (is true (str "h3 SKIPPED: hive-agent is not on this classpath, so the "
                    "addon's own verb list cannot be read here. The addon set is "
                    "the operator's measurement: " (pr-str addon-verbs-measured)))))

  (testing "h4: the CONFLICT itself — one name, two verb sets, `report` only in core"
    (let [verbs (conj (into (set (map :command (:commands (core-help)))) #{"search" "final"})
                      "help")]
      (is (contains? verbs "report"))
      (is (not (contains? addon-verbs-measured "report"))
          (str "the same tool name `transcript` resolves to two different verb sets: "
               "core owns `report`, the addon does not, so `report` is unanswerable "
               "whenever the addon registration wins. FOLLOW-UP (card "
               "20261123233139-727c33ff): merge the two registrations or rename the "
               "addon's tool.")))))

;; =============================================================================
;; (i) NO HANDLE-TRUTH PROBE AT ALL  \u2014  must STAY fail-closed
;;
;; A terminal status is evidence that the RUN ended, not that no Datalevin
;; HANDLE is outstanding: `kill!` can mark a row terminal while the agent loop
;; is still draining its last turn. When NO handle-truth probe is present (no
;; shared registry AND no pre-registry counts), the read is BLIND to holds, so
;; a provably-ended row must still answer :busy. Without this, a status filter
;; alone would open a store a live writer holds (analyst finding F(i), F(iv)).
;; =============================================================================

(deftest i-no-handle-probe-at-all-stays-fail-closed-test
  (let [dir (str (store-dir! (temp-root) "global" agent-id))]
    (doseq [terminal [:terminated :dead :zombie]]
      (let [{:keys [opens ops]} (counting-ops
                                 {:live-writers (fn [aid] (live-row aid terminal))}
                                 (final-entries agent-id))]
        (is (= :busy (src/store-decision ops dir))
            (str "with no handle-truth probe, a " terminal " row stays :busy"))
        (is (= :transcript/store-busy (:error (src/read-dir-with ops dir agent-id))))
        (is (zero? @opens)
            (str "make never called for " terminal " while holds are unobservable"))))))
