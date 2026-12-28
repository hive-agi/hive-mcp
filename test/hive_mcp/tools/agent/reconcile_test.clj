(ns hive-mcp.tools.agent.reconcile-test
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.tools.agent.helpers :as helpers]
            [hive-mcp.tools.agent.reconcile :as reconcile]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.agent.ling.headless-registry :as headless-registry]
            [hive-mcp.agent.ling.terminal-registry :as terminal-registry]
            [hive-addon.terminal :as terminal]
            [hive-spi.addon.headless :as headless]
            [hive-mcp.tools.agent.status :as status]
            [hive-mcp.channel.heard-ledger :as heard]
            [clojure.data.json :as json]
            [hive-spi.editor.services :as svc]
            [hive-mcp.tools.swarm.core :as swarm-core]
            [clojure.string :as str]))

(use-fixtures :each (fn [t] (heard/reset-ledger!) (t) (heard/reset-ledger!)))

(defn- recording-probe
  [answers]
  (let [asked (atom [])]
    {:asked asked
     :probe (reify reconcile/ILivenessEvidence
              (evidence [_ agent-id]
                (swap! asked conj agent-id)
                (get answers agent-id :none)))}))

(defn- orphan [name]
  {:slave/id (str "swarm-" name "-orphan") :slave/name name :slave/status :orphan :slave/depth 1})

(def ^:private live-ds-row
  {:slave/id "td-precompact" :slave/status :working :slave/depth 1})

(deftest phantom-name-prefers-name-then-unwrapped-id
  (is (= "td-grid-hint" (reconcile/phantom-name (orphan "td-grid-hint"))))
  (is (= "td-grid-hint" (reconcile/phantom-name {:slave/id "swarm-td-grid-hint-orphan"})))
  (is (= "plain" (reconcile/phantom-name {:slave/id "plain"}))))

(deftest phantom-of-a-registered-agent-is-dropped
  (let [{:keys [probe asked]} (recording-probe {"td-precompact" :registered})]
    (is (nil? (reconcile/reconcile-row probe (orphan "td-precompact"))))
    (is (= "td-precompact" (first @asked)))))

(deftest orphan-the-hivemind-has-heard-is-unregistered-not-orphan
  (let [{:keys [probe]} (recording-probe {"td-grid-hint" :heard})]
    (is (= :unregistered (:slave/status (reconcile/reconcile-row probe (orphan "td-grid-hint")))))))

(deftest orphan-with-no-evidence-stays-orphan
  (let [{:keys [probe]} (recording-probe {})]
    (is (= :orphan (:slave/status (reconcile/reconcile-row probe (orphan "gone")))))))

(deftest non-orphan-rows-are-never-probed
  (let [{:keys [probe asked]} (recording-probe {})
        row {:slave/id "x" :slave/status :idle}]
    (is (= row (reconcile/reconcile-row probe row)))
    (is (empty? @asked))))

(deftest dead-orphans-hidden-unless-stale-requested
  (let [{:keys [probe]} (recording-probe {"alive" :heard})
        rows [(orphan "gone") (orphan "alive") {:slave/id "reg" :slave/status :idle}]]
    (is (= ["swarm-alive-orphan" "reg"]
           (mapv :slave/id (reconcile/reconcile probe rows {}))))
    (is (= ["swarm-gone-orphan" "swarm-alive-orphan" "reg"]
           (mapv :slave/id (reconcile/reconcile probe rows {:include-stale? true}))))))

(deftest known-agents-adapter-ranks-registry-over-hivemind
  (let [probe (reconcile/->known-agents ["a"] ["a" "b"])]
    (is (= :registered (reconcile/evidence probe "a")))
    (is (= :heard (reconcile/evidence probe "b")))
    (is (= :none (reconcile/evidence probe "c")))))

(deftest status-merge-dedupes-live-ling-with-its-phantom
  (let [probe (reconcile/->known-agents ["td-precompact"] [])
        merged (helpers/merge-with-elisp-lings
                [live-ds-row]
                {:probe probe
                 :elisp-lings [(orphan "td-precompact") (orphan "stale-other-session")]})]
    (is (= ["td-precompact"] (mapv :slave/id merged)))))

(deftest status-merge-shows-dead-orphans-for-diagnostics
  (let [probe (reconcile/->known-agents ["td-precompact"] [])
        merged (helpers/merge-with-elisp-lings
                [live-ds-row]
                {:probe probe
                 :include-stale? true
                 :elisp-lings [(orphan "td-precompact") (orphan "stale-other-session")]})]
    (is (= ["td-precompact" "swarm-stale-other-session-orphan"] (mapv :slave/id merged)))
    (is (= :orphan (:slave/status (second merged))))))

(def ^:private zombie-row
  {:slave/id "cljs-evalforms" :slave/status :zombie :slave/alive? false
   :slave/cwd "/w/cljs" :slave/project-id "hive-cljs"
   :slave/status-changed-at 1759330000000})

(def ^:private elisp-ghost
  {:slave/id "cljs-evalforms" :slave/name "cljs-evalforms"
   :slave/status :working :slave/depth 1 :slave/cwd nil :slave/project-id nil})

(deftest retired-recognises-dead-registry-rows
  (is (reconcile/retired? zombie-row))
  (is (reconcile/retired? {:slave/id "x" :slave/status :idle :slave/alive? false}))
  (is (not (reconcile/retired? {:slave/id "x" :slave/status :working})))
  (is (not (reconcile/retired? nil))))

(deftest elisp-row-of-a-retired-ling-is-orphaned-never-working
  (let [probe (reconcile/->known-agents [] [] {"cljs-evalforms" zombie-row})
        row   (reconcile/reconcile-row probe elisp-ghost)]
    (is (= :orphaned (:slave/status row)))
    (is (= "restored from previous JVM, no live loop" (:slave/orphan-reason row)))
    (is (= "2025-10-01T14:46:40Z" (:slave/last-event-at row)))
    (testing "cwd and project come back from the registry row"
      (is (= "/w/cljs" (:slave/cwd row)))
      (is (= "hive-cljs" (:slave/project-id row))))))

(deftest live-elisp-rows-are-untouched-by-retirement-evidence
  (let [probe (reconcile/->known-agents [] [] {"other" zombie-row})
        row   {:slave/id "alive" :slave/status :working}]
    (is (= row (reconcile/reconcile-row probe row)))))

(deftest a-two-arity-probe-has-no-retirement-evidence
  (is (= elisp-ghost (reconcile/reconcile-row (reconcile/->known-agents [] []) elisp-ghost))))

(deftest status-merge-reports-orphaned-with-reason
  (let [probe  (reconcile/->known-agents ["cljs-evalforms"] [] {"cljs-evalforms" zombie-row})
        merged (helpers/merge-with-elisp-lings
                [live-ds-row]
                {:probe probe :elisp-lings [elisp-ghost]})
        out    (helpers/format-agents merged)
        ghost  (second (:agents out))]
    (is (= ["td-precompact" "cljs-evalforms"] (mapv :id (:agents out))))
    (is (= :orphaned (:status ghost)))
    (is (= "restored from previous JVM, no live loop" (:reason ghost)))
    (is (some? (:last-event-at ghost)))
    (is (= {:working 1 :orphaned 1} (:by-status out)))))

(defn- minutes-ago [n] (- (System/currentTimeMillis) (* n 60000)))

(defn- editor-row
  [id & {:as m}]
  (merge {:slave/id id :slave/name id :slave/status :working :slave/depth 1
          :slave/cwd nil :slave/project-id nil :slave/presets nil}
         m))

(defn- stub-backend
  [status-of]
  (reify headless/IHeadlessBackend
    (headless-id [_] :stub)
    (headless-spawn! [_ _ _] nil)
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ ctx _] (status-of (:id ctx)))
    (headless-kill! [_ _] {:killed? true})
    (headless-interrupt! [_ _] {:success? false :reason :not-supported})))

(defn- stub-terminal
  [id-kw status-of]
  (reify terminal/ITerminalAddon
    (terminal-id [_] id-kw)
    (terminal-spawn! [_ _ _] nil)
    (terminal-dispatch! [_ _ _] true)
    (terminal-status [_ ctx _] (status-of (:id ctx)))
    (terminal-kill! [_ _] {:killed? true})
    (terminal-interrupt! [_ _] {:success? false})))

(defn- with-terminal
  [alive? f]
  (terminal-registry/register-terminal! :tmux (stub-terminal :tmux (constantly {:tmux-alive? alive?})))
  (try (f)
       (finally (terminal-registry/deregister-terminal! :tmux))))

(defn- kept-over
  ([backends rows] (kept-over backends rows []))
  ([backends rows registry]
   (doseq [{id :slave/id} rows :when (nil? (heard/last-heard id))]
     (heard/record! {:agent-id id :event-type :progress} (minutes-ago 90)))
   (with-redefs [queries/get-all-slaves (fn [& _] registry)
                 headless-registry/registered-headless (fn [] (set (keys backends)))
                 headless-registry/get-headless-backend #(get backends %)]
     (mapv :slave/id (reconcile/reconcile (reconcile/live-evidence) rows {})))))

(deftest a-tmux-ling-is-listed-not-hidden
  (let [id    "tmux-ling"
        row   (editor-row id :slave/status :idle :ling/spawn-mode "tmux"
                          :slave/created-at (minutes-ago 45)
                          :slave/last-active-at (minutes-ago 31))
        known (stub-backend (constantly nil))]
    (with-terminal true
      (fn []
        (heard/record! {:agent-id id :event-type :completed :data {:termination :completed}}
                       (minutes-ago 60))
        (is (= [id] (kept-over {:a known} [row]))
            "the end recorded for its predecessor does not hide it")
        (testing "and it never carries the unconfirmed mark"
          (let [probe (assoc (reconcile/->known-agents [] [] {})
                             :loop-fn (constantly :none)
                             :sign-age-fn (constantly (inc reconcile/silence-bound-ms)))]
            (with-redefs [headless-registry/registered-headless (constantly #{:tmux :stub})]
              (is (empty? (filter :slave/unconfirmed? (reconcile/reconcile probe [row] {})))
                  "a mode both registries know is a terminal mode")
              (is (= [true] (map :slave/unconfirmed?
                                 (reconcile/reconcile probe [(assoc row :ling/spawn-mode "stub")] {})))
                  "the same row on a headless mode is marked"))))))))

(deftest a-parked-ling-is-listed-not-hidden
  (let [id  "parked-ling"
        row (editor-row id :slave/status :idle :ling/spawn-mode "stub")
        _   (heard/record! {:agent-id id :event-type :parked
                            :data {:termination :parked :awaiter-id "aw-1"}}
                           (minutes-ago 31))]
    (with-redefs [queries/get-all-slaves (constantly [])
                  headless-registry/registered-headless (constantly #{:stub})
                  headless-registry/get-headless-backend (constantly (stub-backend (constantly nil)))]
      (is (= [id] (mapv :slave/id (reconcile/reconcile (reconcile/live-evidence) [row] {})))
          "a run that ended :parked is not ended: the row stays"))))

(deftest a-coordinator-session-is-listed-not-hidden
  (let [id    "coordinator:89918cd6"
        rows  [(editor-row id :ling/spawn-mode "stub") (editor-row "a-ling" :ling/spawn-mode "stub")]
        known (stub-backend (constantly nil))
        reconciled (fn []
                     (with-redefs [queries/get-all-slaves (constantly [])
                                   headless-registry/registered-headless (constantly #{:stub})
                                   headless-registry/get-headless-backend (constantly known)]
                       (reconcile/reconcile (reconcile/live-evidence) rows {})))]
    (testing "a recorded end hides the ling and never the coordinator"
      (doseq [{sid :slave/id} rows]
        (heard/record! {:agent-id sid :event-type :completed :data {:termination :completed}}
                       (minutes-ago 67)))
      (is (= [id] (mapv :slave/id (reconciled)))))
    (testing "silence marks the ling and never the coordinator"
      (doseq [{sid :slave/id} rows]
        (heard/record! {:agent-id sid :event-type :progress} (minutes-ago 67)))
      (is (= [[id nil] ["a-ling" true]]
             (mapv (juxt :slave/id :slave/unconfirmed?) (reconciled)))))))

(deftest an-id-used-again-after-its-end-is-listed-again
  (let [id  "reused-id"
        row (editor-row id)
        completed {:agent-id id :event-type :completed :data {:termination :completed}}
        probe (fn [rows]
                (with-redefs [queries/get-all-slaves (constantly [])
                              headless-registry/registered-headless (constantly #{:stub})
                              headless-registry/get-headless-backend (constantly (stub-backend (constantly nil)))]
                  (reconcile/reconcile (reconcile/live-evidence) rows {})))]
    (heard/record! completed (minutes-ago 60))
    (is (= [] (probe [row])) "the recorded end hides the row")
    (heard/record! {:agent-id id :event-type :started} (minutes-ago 5))
    (is (= [id] (mapv :slave/id (probe [row])))
        "a start after the end makes the id live again")))

(deftest a-recorded-end-newer-than-the-start-hides-a-row
  (with-redefs [headless-registry/registered-headless  (constantly #{:stub})
                terminal-registry/registered-terminals (constantly #{:tmux})]
    (let [id    "ended-ling"
          row   (editor-row id :ling/spawn-mode "stub" :slave/created-at (minutes-ago 120))
          probe (assoc (reconcile/->known-agents [] [] {})
                       :loop-fn (constantly :none)
                       :end-fn (constantly {:ended-at (minutes-ago 30) :how :completed}))
          kept  (fn [probe row] (mapv :slave/id (reconcile/reconcile probe [row] {})))]
      (is (= [] (kept probe row)))
      (is (= [id] (mapv :slave/id (reconcile/reconcile probe [row] {:include-stale? true}))))
      (testing "an end older than the start is no end of this run"
        (is (= [id] (kept (assoc probe :end-fn (constantly {:ended-at (minutes-ago 150) :how :completed}))
                          row))))
      (testing "no end recorded, no hiding, however long the silence"
        (is (= [id] (kept (assoc probe :end-fn nil) row))))
      (testing "the end counts only when the backend let the ling go"
        (is (= [] (kept (assoc probe :loop-fn (constantly :over)) row)))
        (doseq [answer [:held :unknown nil :something-new]]
          (is (= [id] (kept (assoc probe :loop-fn (constantly answer)) row)) (pr-str answer)))
        (is (= [id] (kept (assoc probe :loop-fn (fn [_] (throw (ex-info "down" {})))) row)))
        (is (= [id] (kept (assoc probe :loop-fn nil) row)) "nobody to ask"))
      (testing "a mode that names no registered headless backend has nobody who can answer"
        (doseq [mode ["tmux" "unmounted"]]
          (is (= [id] (kept probe (assoc row :ling/spawn-mode mode))) mode))))))

(deftest only-a-known-silent-row-carries-the-unconfirmed-mark
  (let [silent (editor-row "es22-mem-o-wg6" :ling/spawn-mode "stub" :slave/status :idle)
        fresh  (editor-row "fresh-ling" :ling/spawn-mode "stub")
        probe  (fn [loop]
                 (assoc (reconcile/->known-agents [] [])
                        :loop-fn (constantly loop)
                        :sign-age-fn (fn [id]
                                       (if (= id "es22-mem-o-wg6")
                                         (inc reconcile/silence-bound-ms)
                                         1000))))
        marks  (fn [probe row] (mapv :slave/unconfirmed? (reconcile/reconcile probe [row] {})))]
    (with-redefs [headless-registry/registered-headless (constantly #{:stub})
                  terminal-registry/registered-terminals (constantly #{})]
      (let [out (reconcile/reconcile (probe :none) [silent fresh] {})]
        (is (= ["fresh-ling" "es22-mem-o-wg6"] (mapv :slave/id out)) "marked rows sort after the others")
        (is (nil? (:slave/unconfirmed? (first out))))
        (is (true? (:slave/unconfirmed? (second out))))
        (is (= (inc reconcile/silence-bound-ms) (:slave/silence-age-ms (second out)))))
      (is (= [nil] (marks (probe :held) silent)) "a backend holds it")
      (is (= [nil] (marks (probe :unknown) silent)) "no backend could answer")
      (is (= [nil] (marks (assoc (probe :none) :awaiter-ids #{"es22-mem-o-wg6"}) silent)) "a live awaiter")
      (is (= [nil] (marks (probe :none) (assoc silent :slave/status :parked))) "a parked row")
      (is (= [nil] (marks (probe :none) (assoc silent :ling/spawn-mode "tmux")))
          "a known mode that is no registered headless backend")
      (is (= [true] (marks (probe :none) (dissoc silent :ling/spawn-mode))) "a mode nobody knows")
      (is (= [true] (marks (probe :none) (assoc silent :ling/spawn-mode "headless")))
          "the abstract mode names no backend"))))

(deftest an-unreadable-registry-is-not-an-empty-one
  (heard/record! {:agent-id "es22-mem-o-wg6" :event-type :progress} (minutes-ago 90))
  (with-redefs [queries/get-all-slaves (fn [& _] (throw (ex-info "down" {})))
                headless-registry/registered-headless (constantly #{:a})
                headless-registry/get-headless-backend (constantly (stub-backend (constantly nil)))]
    (let [row (editor-row "es22-mem-o-wg6" :ling/spawn-mode "a")]
      (is (= [row] (reconcile/reconcile (reconcile/live-evidence) [row] {}))))))

(deftest lookup-is-by-id-first
  (let [id-row  {:slave/id "fix" :slave/name "fix" :slave/status :working
                 :slave/last-active-at (minutes-ago 1)}
        nm-row  {:slave/id "swarm-fix-1" :slave/name "fix" :slave/status :idle
                 :slave/last-active-at 0}
        e-row   (editor-row "fix" :ling/spawn-mode "stub")]
    (doseq [order [[id-row nm-row] [nm-row id-row]]]
      (with-redefs [queries/get-all-slaves (constantly order)
                    headless-registry/registered-headless (constantly #{:stub})
                    headless-registry/get-headless-backend (constantly (stub-backend (constantly nil)))]
        (let [ev (reconcile/live-evidence)
              out (reconcile/reconcile ev [e-row] {})]
          (is (= ["fix"] (mapv :slave/id out)))
          (is (nil? (:slave/unconfirmed? (first out)))
              "the name collision of the other row never hides or marks fix"))))))

(deftest the-name-of-a-retired-row-never-stands-for-a-live-id
  (let [live    {:slave/id "fix" :slave/name "fix" :slave/status :working :slave/alive? true}
        retired {:slave/id "swarm-fix-1" :slave/name "fix" :slave/status :zombie :slave/alive? false}
        statuses (fn [registry row]
                   (with-redefs [queries/get-all-slaves (constantly registry)
                                 headless-registry/registered-headless (constantly #{})]
                     (mapv :slave/status (reconcile/reconcile (reconcile/live-evidence) [row] {}))))]
    (doseq [registry [[live retired] [retired live]]]
      (is (= [:working] (statuses registry (editor-row "fix"))))
      (is (= [:working] (statuses (mapv #(if (= % retired) (assoc % :slave/name "old") %) registry)
                                  (editor-row "fix" :slave/name "old")))
          "nor does the editor's own name for the row"))
    (is (= [:orphaned] (statuses [retired] (editor-row "fix")))
        "with no live row the retired one still answers for its name")))

(defn- marked-from-editor
  "{id marked?} of the rows the status merge keeps when the editor's list-lings
   answers `lings` ([id spawn-mode] pairs) as JSON, over the stale `registry`
   rows. `asked` collects the ids the one headless backend, :stub, is asked for."
  [lings registry asked]
  (with-redefs [swarm-core/swarm-addon-available? (constantly true)
                svc/invoke (fn [& _]
                             {:success true
                              :result (json/write-str
                                       (for [[id mode] lings]
                                         {:slave-id id :name id :presets nil :cwd nil
                                          :status "working" :spawn-mode mode :buffer nil}))})
                queries/get-all-slaves (constantly registry)
                reconcile/live-awaiter-ids (constantly #{"waiting"})
                headless-registry/registered-headless (constantly #{:stub})
                headless-registry/get-headless-backend
                {:stub (stub-backend (fn [id] (swap! asked conj id) nil))}
                terminal-registry/registered-terminals (constantly #{:vterm :tmux})]
    (into {} (map (juxt :slave/id (comp boolean :slave/unconfirmed?)))
          (helpers/merge-with-elisp-lings []))))

(deftest the-mark-works-on-the-raw-answer-of-the-editor
  (let [lings    [["stale-headless" "headless"] ["nobody-knows" "headless"] ["no-mode" nil]
                  ["coordinator:abc" "headless"] ["waiting" "headless"] ["parked" "headless"]
                  ["in-tmux" "headless"] ["in-vterm" "vterm"] ["fresh" "headless"]]
        registry [{:slave/id "stale-headless" :ling/spawn-mode :stub :slave/status :idle}
                  {:slave/id "parked" :ling/spawn-mode :stub :slave/status :parked}
                  {:slave/id "in-tmux" :ling/spawn-mode :tmux :slave/status :idle}]
        asked    (atom [])]
    (doseq [[id] lings]
      (heard/record! {:agent-id id :event-type :progress} (minutes-ago (if (= id "fresh") 1 40))))
    (is (= {"stale-headless" true "nobody-knows" true "no-mode" true
            "coordinator:abc" false "waiting" false "parked" false
            "in-tmux" false "in-vterm" false "fresh" false}
           (marked-from-editor lings registry asked)))
    (is (= #{"stale-headless" "nobody-knows" "no-mode"} (set @asked))
        "a backend is asked only for a row that could get the mark")))

(deftest an-id-never-heard-is-silent-since-the-ledger-began
  (let [marked? (fn [since]
                  (with-redefs-fn {(ns-resolve 'hive-mcp.channel.heard-ledger 'listening-since) since}
                    #(get (marked-from-editor [["unheard" "headless"]] [] (atom [])) "unheard")))]
    (is (true? (marked? (minutes-ago 31))))
    (is (false? (marked? (minutes-ago 29))))))

(deftest all-backend-questions-of-one-status-call-share-one-bound
  (let [rows   (mapv #(editor-row (str "ghost-" %) :ling/spawn-mode "stub") (range 12))
        ages   (atom {})
        answer (promise)
        start  (System/currentTimeMillis)]
    (doseq [{id :slave/id} rows]
      (heard/record! {:agent-id id :event-type :progress} (minutes-ago 40)))
    (with-redefs [queries/get-all-slaves (constantly [])
                  headless-registry/registered-headless (constantly #{:stub})
                  headless-registry/get-headless-backend
                  (constantly (stub-backend (fn [_] @answer)))]
      (let [ev  (reconcile/live-evidence)
            age (:sign-age-fn ev)
            out (try
                  (reconcile/reconcile
                   (assoc ev :sign-age-fn (fn [id] (swap! ages update id (fnil inc 0)) (age id)))
                   rows {})
                  (finally (deliver answer nil)))]
        (is (= (mapv :slave/id rows) (mapv :slave/id out)))
        (is (not-any? :slave/unconfirmed? out) "no answer in time, no mark")
        (is (< (- (System/currentTimeMillis) start) 3000) "12 rows at 500 ms each took 6 s")
        (is (= #{1} (set (vals @ages))) "the age is computed once per row")))))

(defn- status-response
  [{:keys [fresh stale backends rows]} params]
  (with-redefs [queries/get-all-slaves (fn [& {:keys [include-stale?]}]
                                         (if include-stale? (concat fresh stale) fresh))
                queries/get-slave (constantly nil)
                headless-registry/registered-headless (fn [] (set (keys backends)))
                headless-registry/get-headless-backend #(get backends %)
                terminal-registry/registered-terminals (constantly #{:tmux})
                helpers/query-elisp-lings (constantly rows)]
    (status/handle-status params)))

(defn- status-answer
  [world params]
  (json/read-str (:text (status-response world params)) :key-fn keyword))

(defn- listed [answer] (mapv :id (:agents answer)))

(deftest status-says-what-it-hid-and-when-an-id-ended
  (let [id     "ended-ling"
        row    (editor-row id :ling/spawn-mode "stub")
        _      (heard/record! {:agent-id id :event-type :completed
                               :data {:termination :completed}}
                              (minutes-ago 30))
        world  {:backends {:stub (stub-backend (constantly nil))}
                :rows [row (editor-row "kept" :ling/spawn-mode "stub")]}]
    (let [answer (status-answer world {})]
      (is (= ["kept"] (listed answer)))
      (is (= {:count 1 :ids [id]} (select-keys (:hidden answer) [:count :ids])))
      (is (re-find #"include_stale=true" (str (get-in answer [:hidden :note])))))
    (testing "an agent_id whose run ended says that it ended, and when"
      (let [resp (status-response world {:agent_id id})
            text (str (:text resp))]
        (is (:isError resp))
        (is (re-find #"ended" text))
        (is (re-find #"completed" text))
        (is (not (re-find #"Agent not found" text)))))
    (testing "nothing hidden, nothing said"
      (let [all (status-answer world {:include_stale true})]
        (is (= #{"kept" id} (set (listed all))))
        (is (not (contains? all :hidden)))))
    (testing "unknown id is still not found"
      (is (re-find #"Agent not found" (str (:text (status-response world {:agent_id "nope"}))))))))

(deftest an-id-the-list-keeps-is-never-said-to-have-ended
  (let [ids   ["coordinator:abc" "waiting" "still-running" "a-ling"]
        world {:rows [] :backends {:stub (stub-backend {"still-running" {:slave/status :running}})}}
        text  (fn [id] (str (:text (status-response world {:agent_id id}))))]
    (doseq [id ids]
      (heard/record! {:agent-id id :event-type :completed :data {:termination :completed}}
                     (minutes-ago 30)))
    (with-redefs [reconcile/live-awaiter-ids (constantly #{"waiting"})]
      (is (= {"coordinator:abc" false "waiting" false "still-running" false "a-ling" true}
             (into {} (map (juxt identity #(str/includes? (text %) " ended "))) ids))))))

(deftest status-marks-a-silent-unknown-row-unconfirmed-after-the-others
  (let [silent (editor-row "ghost-row" :ling/spawn-mode "stub" :slave/status :idle)
        fresh  (editor-row "live-row" :ling/spawn-mode "stub")
        _      (heard/record! {:agent-id "ghost-row" :event-type :progress} (minutes-ago 40))
        _      (heard/record! {:agent-id "live-row" :event-type :progress} (minutes-ago 1))
        answer (status-answer {:backends {:stub (stub-backend (constantly nil))}
                               :rows [silent fresh]} {})]
    (is (= ["live-row" "ghost-row"] (listed answer)))
    (let [[live ghost] (:agents answer)]
      (is (nil? (:unconfirmed live)))
      (is (true? (:unconfirmed ghost)))
      (is (number? (:age-ms ghost))))))
