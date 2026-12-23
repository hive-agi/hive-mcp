(ns hive-mcp.tools.agent.reconcile-test
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.tools.agent.helpers :as helpers]
            [hive-mcp.tools.agent.reconcile :as reconcile]
            [hive-mcp.tools.swarm.core :as swarm-core]
            [hive-spi.editor.services :as svc]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.agent.ling.headless-registry :as headless-registry]
            [hive-spi.addon.headless :as headless]
            [hive-mcp.tools.agent.status :as status]
            [hive-mcp.nats.bridge :as bridge]
            [clojure.data.json :as json]
            [hive-mcp.channel.heard-ledger :as heard]))

(use-fixtures :each (fn [t] (heard/reset-ledger!) (t) (heard/reset-ledger!)))

(defn- recording-probe
  "Stub ILivenessEvidence answering from `answers`, recording every id asked."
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
  (testing "the card's case: live DS row plus elisp phantom yields one row"
    (let [probe (reconcile/->known-agents ["td-precompact"] [])
          merged (helpers/merge-with-elisp-lings
                  [live-ds-row]
                  {:probe probe
                   :elisp-lings [(orphan "td-precompact") (orphan "stale-other-session")]})]
      (is (= ["td-precompact"] (mapv :slave/id merged))))))

(deftest status-merge-shows-dead-orphans-for-diagnostics
  (let [probe (reconcile/->known-agents ["td-precompact"] [])
        merged (helpers/merge-with-elisp-lings
                [live-ds-row]
                {:probe probe
                 :include-stale? true
                 :elisp-lings [(orphan "td-precompact") (orphan "stale-other-session")]})]
    (is (= ["td-precompact" "swarm-stale-other-session-orphan"] (mapv :slave/id merged)))
    (is (= :orphan (:slave/status (second merged))))))

;; =============================================================================
;; Ghosts restored from a previous JVM
;; =============================================================================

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

(deftest status-merge-reports-ghosts-as-orphaned-with-reason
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

;; =============================================================================
;; Ghosts only the editor remembers
;; =============================================================================

(def ^:private editor-ghost
  "The row Emacs lists for an id it only ever heard shout."
  {:slave/id "es22-mem-o-wg6" :slave/name "es22-mem-o-wg6"
   :slave/status :working :slave/depth 1 :slave/cwd nil :slave/project-id nil
   :slave/presets nil :slave/buffer nil})

(defn- minutes-ago [n] (- (System/currentTimeMillis) (* n 60000)))

(defn- ghost-probe
  "A probe that knows the ghost was last heard long ago, and looks sessions up
   with `loop-fn`."
  [loop-fn]
  (assoc (reconcile/->known-agents [] ["es22-mem-o-wg6"])
         :loop-fn loop-fn
         :sign-age-fn (constantly (inc reconcile/silence-bound-ms))))

(deftest a-ghost-only-the-editor-remembers-is-hidden-unless-stale-requested
  (let [probe (ghost-probe (constantly nil))
        real  {:slave/id "vterm-ling" :slave/status :idle :slave/cwd "/w" :slave/buffer nil}
        idle  (assoc editor-ghost :slave/status :idle)]
    (is (= [real] (reconcile/reconcile probe [editor-ghost real] {})))
    (is (= [] (reconcile/reconcile probe [idle] {})) "an idle ghost is a ghost too")
    (is (= [editor-ghost real]
           (reconcile/reconcile probe [editor-ghost real] {:include-stale? true})))
    (testing "through the status merge"
      (is (= ["td-precompact"]
             (mapv :slave/id (helpers/merge-with-elisp-lings
                              [live-ds-row]
                              {:probe probe :elisp-lings [editor-ghost]})))))))

(deftest an-editor-row-with-any-sign-of-life-or-doubt-stays
  (let [no-loop (ghost-probe (constantly nil))]
    (doseq [[why probe row]
            [["a live loop"          (ghost-probe #{"es22-mem-o-wg6"}) editor-ghost]
             ["loop port unresolved" (ghost-probe nil) editor-ghost]
             ["loop port throws"     (ghost-probe (fn [_] (throw (ex-info "boom" {})))) editor-ghost]
             ["heard at the bound"   (assoc no-loop :sign-age-fn (constantly reconcile/silence-bound-ms)) editor-ghost]
             ["no sign known"        (assoc no-loop :sign-age-fn (constantly nil)) editor-ghost]
             ["signs unreadable"     (assoc no-loop :sign-age-fn nil) editor-ghost]
             ["signs throw"          (assoc no-loop :sign-age-fn (fn [_] (throw (ex-info "boom" {})))) editor-ghost]
             ["buffer not reported"  no-loop (dissoc editor-ghost :slave/buffer)]
             ["a buffer"             no-loop (assoc editor-ghost :slave/buffer "*swarm-x*")]
             ["buffer false"         no-loop (assoc editor-ghost :slave/buffer false)]
             ["buffer {}"            no-loop (assoc editor-ghost :slave/buffer {})]
             ["a cwd"                no-loop (assoc editor-ghost :slave/cwd "/w")]]]
      (is (= [row] (reconcile/reconcile probe [row] {})) why))))

(defn- merged-from-editor
  "Ids the status merge keeps when the editor's list-lings answers `json-text`,
   with every op sent to the editor recorded in `ops`."
  [ops json-text]
  (with-redefs [swarm-core/swarm-addon-available? (constantly true)
                svc/invoke (fn [_ _ op _]
                             (swap! ops conj op)
                             {:success true :result json-text})]
    (mapv :slave/id (helpers/merge-with-elisp-lings [] {:probe (ghost-probe (constantly nil))}))))

(deftest list-lings-carries-the-evidence-in-one-editor-call
  ;; The JSON is what Emacs' json-encode writes for these rows; hive-emacs'
  ;; own list-lings test pins the same text on its side.
  (let [ops (atom [])
        row #(str "[{\"slave-id\":\"es22-mem-o-wg6\",\"name\":\"es22-mem-o-wg6\",\"presets\":null,"
                  "\"cwd\":null,\"status\":\"working\"" % "}]")]
    (testing "present and null: dropped"
      (is (= [] (merged-from-editor ops (row ",\"spawn-mode\":\"headless\",\"buffer\":null")))))
    (is (= [{:op :swarm/list-lings}] @ops) "nothing else is asked of the editor")
    (testing "present with a value: kept"
      (is (= ["es22-mem-o-wg6"]
             (merged-from-editor ops (row ",\"spawn-mode\":\"claude\",\"buffer\":\"*swarm-es22-mem-o-wg6*\"")))))
    (testing "absent, as every older hive-emacs answers: kept"
      (is (= ["es22-mem-o-wg6"] (merged-from-editor ops (row "")))))))

(defn- stub-backend
  "IHeadlessBackend answering `(status-of id)`. hive-agent's adapter answers
   nil for an id it holds no session for, and a status map (:running, :done,
   ...) for a session it holds, finished ones included."
  [status-of]
  (reify headless/IHeadlessBackend
    (headless-id [_] :stub)
    (headless-spawn! [_ _ _] nil)
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ ctx _] (status-of (:id ctx)))
    (headless-kill! [_ _] {:killed? true})
    (headless-interrupt! [_ _] {:success? false :reason :not-supported})))

(defn- kept-over
  "Ids of `rows` status keeps over `live-evidence`, with `backends`
   ({id backend}) as the registered headless backends and `registry` (default:
   none) as the registry rows. Each id of `rows` was last heard 90 minutes ago
   unless the heard ledger holds it already."
  ([backends rows] (kept-over backends rows []))
  ([backends rows registry]
   (doseq [{id :slave/id} rows :when (nil? (heard/last-heard id))]
     (heard/record! {:agent-id id} (minutes-ago 90)))
   (with-redefs [queries/get-all-slaves (fn [& _] registry)
                 headless-registry/registered-headless (fn [] (set (keys backends)))
                 headless-registry/get-headless-backend #(get backends %)]
     (mapv :slave/id (reconcile/reconcile (reconcile/live-evidence) rows {})))))

(deftest only-a-no-from-every-backend-hides-a-row
  (let [unknown (stub-backend (constantly nil))
        running (stub-backend (fn [id] {:slave/id id :slave/status :running}))
        done    (stub-backend (fn [id] {:slave/id id :slave/status :done}))
        broken  (stub-backend (fn [_] (throw (ex-info "boom" {}))))
        failing (stub-backend (fn [_] (throw (AssertionError. "boom"))))
        kept    ["es22-mem-o-wg6"]]
    (is (= [] (kept-over {:a unknown :b unknown} [editor-ghost])))
    (is (= kept (kept-over {} [editor-ghost])) "no backend registered")
    (is (= kept (kept-over {:a unknown :b running} [editor-ghost])) "a live session")
    (is (= kept (kept-over {:a done} [editor-ghost])) "a finished session still held")
    (is (= kept (kept-over {:a unknown :b broken} [editor-ghost])) "one could not answer")
    (is (= kept (kept-over {:a failing} [editor-ghost])) "an Error is no answer either")))

(deftest backends-are-asked-only-about-candidate-rows
  (let [asked (atom [])
        spy   (stub-backend (fn [id] (swap! asked conj id) nil))]
    (kept-over {:a spy} [(assoc editor-ghost :slave/id "has-cwd" :slave/cwd "/w")
                         (assoc editor-ghost :slave/id "has-buffer" :slave/buffer "*swarm-x*")
                         (dissoc (assoc editor-ghost :slave/id "old-editor") :slave/buffer)
                         (orphan "gone")])
    (is (= [] @asked))
    (kept-over {:a spy} [editor-ghost])
    (is (= ["es22-mem-o-wg6"] @asked))))

(deftest an-unreadable-registry-is-not-an-empty-one
  (heard/record! {:agent-id "es22-mem-o-wg6"} (minutes-ago 90))
  (with-redefs [queries/get-all-slaves (fn [& _] (throw (ex-info "down" {})))
                headless-registry/registered-headless (constantly #{:a})
                headless-registry/get-headless-backend (constantly (stub-backend (constantly nil)))]
    (is (= [editor-ghost]
           (reconcile/reconcile (reconcile/live-evidence) [editor-ghost] {})))))

(deftest only-a-known-old-sign-of-life-is-silence
  (let [backends {:a (stub-backend (constantly nil))}
        id       "es22-mem-o-wg6"
        row      {:slave/id id :slave/status :idle :slave/last-active-at (minutes-ago 90)}
        kept?    (fn [event at registry]
                   (heard/reset-ledger!)
                   (when event (heard/record! (assoc event :agent-id id) at))
                   (with-redefs [queries/get-all-slaves (fn [& _] registry)
                                 headless-registry/registered-headless (constantly #{:a})
                                 headless-registry/get-headless-backend backends]
                     (boolean (seq (reconcile/reconcile (reconcile/live-evidence) [editor-ghost] {})))))]
    (is (kept? nil nil []) "never heard by this process: unknown, not silent")
    (is (kept? {} (minutes-ago 5) []) "heard lately")
    (is (not (kept? {} (minutes-ago 90) [])))
    (is (kept? {:via :nats-inbound} (minutes-ago 90) []) "it runs in another process")
    (is (not (kept? nil nil [row])) "the registry row's last activity is a sign too")
    (is (kept? {} (minutes-ago 5) [row]) "the later sign counts")
    (is (kept? {} (minutes-ago 90) [(assoc row :slave/last-active-at (minutes-ago 5))]))
    (is (kept? nil nil [(dissoc row :slave/last-active-at)]) "a row without an activity time")
    (doseq [status [:working :blocked :spawning nil]]
      (is (kept? {} (minutes-ago 90) [(assoc row :slave/status status)])
          (str "registry status " status)))))

(deftest the-backends-share-one-time-budget
  (with-redefs [reconcile/backend-bound-ms 200]
    (let [slow  (stub-backend (fn [_] (Thread/sleep 90) nil))
          rows  (mapv #(assoc editor-ghost :slave/id (str "ghost-" %)) (range 25))
          start (System/currentTimeMillis)
          kept  (kept-over {:a slow} rows)
          spent (- (System/currentTimeMillis) start)]
      (is (< spent 1500) "25 rows at 90 ms each would take 2250 ms")
      (is (< 20 (count kept) 26) "rows not asked about in time stay")
      (is (= "ghost-24" (peek kept))))))

;; =============================================================================
;; The whole answer of `agent status`
;; =============================================================================

(defn- status-answer
  "What `agent status` answers over a registry of `fresh` and `stale` rows,
   `backends` ({id backend}) and the editor's `rows`."
  [{:keys [fresh stale backends rows]} params]
  (with-redefs [queries/get-all-slaves (fn [& {:keys [include-stale?]}]
                                         (if include-stale? (concat fresh stale) fresh))
                headless-registry/registered-headless (fn [] (set (keys backends)))
                headless-registry/get-headless-backend #(get backends %)
                helpers/query-elisp-lings (constantly rows)]
    (json/read-str (:text (status/handle-status params)) :key-fn keyword)))

(defn- listed [answer] (mapv :id (:agents answer)))

(deftest a-stale-registry-row-does-not-keep-a-ghost
  (let [stale-row (fn [id] {:slave/id id :slave/name id :slave/status :idle :slave/depth 1
                            :slave/alive? true :slave/last-active-at 0})
        live      (assoc editor-ghost :slave/id "lead-selforg" :slave/name "lead-selforg")
        holds     (fn [& ids] (stub-backend #(when ((set ids) %) {:slave/id % :slave/status :running})))
        world     {:stale [(stale-row "es22-mem-o-wg6") (stale-row "lead-selforg")]
                   :rows  [editor-ghost live]}]
    (testing "a live ling whose row went stale stays, whichever backend holds it"
      (is (= ["lead-selforg"]
             (listed (status-answer (assoc world :backends {:a (holds "lead-selforg") :b (holds)}) {}))))
      (is (= ["lead-selforg"]
             (listed (status-answer (assoc world :backends {:a (holds) :b (holds "lead-selforg")}) {})))))
    (testing "both stay while no backend can answer"
      (is (= ["es22-mem-o-wg6" "lead-selforg"] (listed (status-answer world {})))))))

(deftest a-ling-heard-over-the-backbone-is-never-hidden
  (let [id  "ling-in-another-jvm"
        row (assoc editor-ghost :slave/id id :slave/name id)]
    (#'bridge/handle-shout-fanout! {:agent-id id :event-type :progress :message "turn 3"})
    (is (= [id] (listed (status-answer {:backends {:a (stub-backend (constantly nil))} :rows [row]} {}))))))

(deftest status-says-what-it-hid
  (heard/record! {:agent-id "es22-mem-o-wg6"} (minutes-ago 90))
  (let [world {:backends {:a (stub-backend (constantly nil))}
               :rows [editor-ghost (assoc editor-ghost :slave/id "kept" :slave/cwd "/w")]}]
    (doseq [params [{} {:type "ling"}]
            :let [answer (status-answer world params)]]
      (is (= ["kept"] (listed answer)))
      (is (= 1 (:count answer)) "count is what is listed")
      (is (= {:count 1 :ids ["es22-mem-o-wg6"]} (select-keys (:hidden answer) [:count :ids])))
      (is (re-find #"include_stale=true" (str (get-in answer [:hidden :note])))))
    (testing "nothing hidden, nothing said"
      (let [all (status-answer world {:include_stale true})]
        (is (= ["es22-mem-o-wg6" "kept"] (listed all)))
        (is (not (contains? all :hidden))))
      (is (not (contains? (status-answer (assoc world :rows []) {}) :hidden))))))
