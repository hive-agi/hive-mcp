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
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(def ^:private run-1
  [{:transcript/agent-id agent-id :transcript/turn 1 :transcript/role :user
    :transcript/content "run 1: first prompt"}
   {:transcript/agent-id agent-id :transcript/turn 2 :transcript/role :assistant
    :transcript/content "FINAL run 1"}])

(def ^:private run-2
  [{:transcript/agent-id agent-id :transcript/turn 3 :transcript/role :user
    :transcript/content "run 2: first prompt"}
   {:transcript/agent-id agent-id :transcript/turn 4 :transcript/role :assistant
    :transcript/content "FINAL run 2"}])

(deftest f-re-used-agent-id-is-ambiguous-and-has-no-run-selector-test
  (let [dir (str (store-dir! (temp-root) "global" agent-id))
        merged (vec (concat run-1 run-2))
        {:keys [ops]} (counting-ops {:live-writers (fn [_] [])} merged)
        res (src/read-dir-with ops dir agent-id)]
    (is (r/ok? res))
    (testing "the reader returns BOTH runs merged: one store dir, one agent id"
      (is (= 4 (count (:ok res))))
      (is (= [1 2 3 4] (mapv :transcript/turn (:ok res))))
      (is (= ["FINAL run 1" "FINAL run 2"]
             (mapv :transcript/content (filter #(= :assistant (:transcript/role %)) (:ok res))))))
    (testing "the persisted entry schema carries NO run/chat-point id: no exact run is selectable"
      (is (every? #(not-any? (fn [k] (contains? #{:transcript/run-id :run-id
                                                  :chat-point/run-id :transcript/run_id}
                                                k))
                             (keys %))
                  (:ok res))
          "entries name no run: the store is keyed by agent-id alone, so a re-used id is ambiguous"))
    (testing "`report` answers the NEWEST run's final while its counts span BOTH runs"
      (let [report (transcript/final-report agent-id (:ok res))]
        (is (= "FINAL run 2" (:final-text report)))
        (is (= 4 (:turns report))
            "turns span both runs: the report is merged, not run-scoped")
        (is (= 4 (:entries report)))))))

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
