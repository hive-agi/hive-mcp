(ns hive-mcp.tools.agent.reconcile-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.agent.helpers :as helpers]
            [hive-mcp.tools.agent.reconcile :as reconcile]
            [hive-mcp.tools.swarm.core :as swarm-core]
            [hive-spi.editor.services :as svc]
            [hive-mcp.swarm.datascript.queries :as queries]
            [hive-mcp.agent.ling.headless-registry :as headless-registry]
            [hive-spi.addon.headless :as headless]
            [hive-mcp.hivemind.state :as hm-state]))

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

(defn- ghost-probe
  "A probe that heard the ghost, but not lately, and looks sessions up with
   `loop-fn`."
  [loop-fn]
  (assoc (reconcile/->known-agents [] ["es22-mem-o-wg6"])
         :loop-fn loop-fn
         :shout-age-fn (constantly nil)))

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
             ["buffer not reported"  no-loop (dissoc editor-ghost :slave/buffer)]
             ["a buffer"             no-loop (assoc editor-ghost :slave/buffer "*swarm-x*")]
             ["buffer false"         no-loop (assoc editor-ghost :slave/buffer false)]
             ["buffer {}"            no-loop (assoc editor-ghost :slave/buffer {})]
             ["a cwd"                no-loop (assoc editor-ghost :slave/cwd "/w")]
             ["a registry row"       (assoc no-loop :registered #{"es22-mem-o-wg6"}) editor-ghost]]]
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
  "Ids of `rows` status keeps over `live-evidence`, with an empty registry,
   `backends` ({id backend}) as the registered headless backends and `ring`
   (default: empty) as the hivemind shout ring."
  ([backends rows] (kept-over backends rows {}))
  ([backends rows ring]
   (with-redefs [queries/get-all-slaves (fn [& _] [])
                 hm-state/current-agent-registry (fn [] (when ring {:atom (atom ring)}))
                 headless-registry/registered-headless (fn [] (set (keys backends)))
                 headless-registry/get-headless-backend #(get backends %)]
     (mapv :slave/id (reconcile/reconcile (reconcile/live-evidence) rows {})))))

(deftest only-a-no-from-every-backend-hides-a-row
  (let [unknown (stub-backend (constantly nil))
        running (stub-backend (fn [id] {:slave/id id :slave/status :running}))
        done    (stub-backend (fn [id] {:slave/id id :slave/status :done}))
        broken  (stub-backend (fn [_] (throw (ex-info "boom" {}))))
        kept    ["es22-mem-o-wg6"]]
    (is (= [] (kept-over {:a unknown :b unknown} [editor-ghost])))
    (is (= kept (kept-over {} [editor-ghost])) "no backend registered")
    (is (= kept (kept-over {:a unknown :b running} [editor-ghost])) "a live session")
    (is (= kept (kept-over {:a done} [editor-ghost])) "a finished session still held")
    (is (= kept (kept-over {:a unknown :b broken} [editor-ghost])) "one could not answer")))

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
  (with-redefs [queries/get-all-slaves (fn [& _] (throw (ex-info "down" {})))
                hm-state/current-agent-registry (constantly {:atom (atom {})})
                headless-registry/registered-headless (constantly #{:a})
                headless-registry/get-headless-backend (constantly (stub-backend (constantly nil)))]
    (is (= [editor-ghost]
           (reconcile/reconcile (reconcile/live-evidence) [editor-ghost] {})))))

(deftest an-id-heard-within-the-bound-is-kept
  (let [bound 1800000
        kept? (fn [shout-age-fn]
                (seq (reconcile/reconcile
                      (assoc (ghost-probe (constantly nil)) :shout-age-fn shout-age-fn)
                      [editor-ghost] {})))]
    (is (kept? (constantly 0)))
    (is (kept? (constantly bound)) "exactly 30 minutes ago is still within")
    (is (not (kept? (constantly (inc bound)))))
    (is (not (kept? (constantly nil))) "absent from a readable ring")
    (is (kept? nil) "no ring to read")
    (is (kept? (fn [_] (throw (ex-info "boom" {})))) "the ring cannot be read")))

(deftest silence-is-read-from-the-last-message-of-the-shout-ring
  (let [backends {:a (stub-backend (constantly nil))}
        ago      #(- (System/currentTimeMillis) (* % 60000))
        ring     (fn [& messages] {"es22-mem-o-wg6" {:data {:messages (vec messages)}}})
        kept     ["es22-mem-o-wg6"]]
    (is (= kept (kept-over backends [editor-ghost] (ring {:timestamp (ago 90)} {:timestamp (ago 5)}))))
    (is (= [] (kept-over backends [editor-ghost] (ring {:timestamp (ago 95)} {:timestamp (ago 90)}))))
    (is (= [] (kept-over backends [editor-ghost] {"other" {:data {:messages [{:timestamp (ago 1)}]}}})))
    (is (= kept (kept-over backends [editor-ghost] nil)) "no shout ring in this JVM")
    (is (= kept (kept-over backends [editor-ghost] (ring {:message "no timestamp"}))))
    (is (= kept (kept-over backends [editor-ghost] (ring))) "an entry without messages")))
