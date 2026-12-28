;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>

(ns hive-mcp.server.routes.observe-middleware-test
  "Contract tests for the post-call tool observer seam.

   Observers are the legacy single key `:tool/observe` plus every extension
   under the `tool.observe` namespace (`:tool.observe/carto-flow`, ...).

   The seam is SOFT: with no observer registered a call behaves exactly as it
   did before the layer existed. With any registered, every finished call is
   reported once to EACH, and an observer can neither change nor break the
   call, nor stop another observer."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [malli.core :as m]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.server.routes.middleware :as mw]))

(defn- observer-keys
  "Every registered key the seam reads: the legacy key and the family."
  []
  (into [mw/tool-observe-ext-key]
        (map first)
        (ext/extensions-in-namespace mw/tool-observe-ext-ns)))

(defn- reset-observers!
  "The registry is the injected state: drop exactly the observer keys."
  []
  (doseq [k (observer-keys)] (ext/deregister! k)))

(use-fixtures :each
  (fn [t]
    (reset-observers!)
    (try (t) (finally (reset-observers!)))))

(defn- with-observer*
  "Register `f` as the legacy observer extension for the duration of `body-fn`."
  [f body-fn]
  (ext/register! mw/tool-observe-ext-key f)
  (body-fn))

(def ^:private ran [{:type "text" :text "ran"}])

(deftest with-no-observer-registered-the-call-is-untouched
  (let [calls (atom [])
        h (mw/wrap-handler-observe (fn [args] (swap! calls conj args) ran) "memory")]
    (is (= ran (h {:command "add"})))
    (is (= [{:command "add"}] @calls))))

(deftest a-finished-call-is-reported-once-with-its-outcome
  (let [seen (atom [])]
    (with-observer*
      (fn [observation] (swap! seen conj observation))
      (fn []
        (let [h (mw/wrap-handler-observe (fn [_] ran) "project")
              out (h {:command "kanban update" :_caller_id "coordinator:1"
                      :directory "/tmp/x"})]
          (is (= ran out) "the result is returned unchanged")
          (is (= 1 (count @seen)))
          (let [o (first @seen)]
            (is (= "project" (:tool o)))
            (is (= "kanban update" (:command o))
                "the whole command string, not only its first word")
            (is (= :ok (:outcome o)))
            (is (= ran (:result o)))
            (is (= "coordinator:1" (:caller-id o)))
            (is (integer? (:at o)))
            (is (= {:command "kanban update" :_caller_id "coordinator:1"
                    :directory "/tmp/x"}
                   (:input o)))))))))

(deftest a-call-without-a-command-reports-nil-command
  (let [seen (atom [])]
    (with-observer*
      (fn [observation] (swap! seen conj observation))
      (fn []
        ((mw/wrap-handler-observe (fn [_] ran) "bash") {:x 1})
        (is (nil? (:command (first @seen))))))))

(deftest a-throwing-handler-is-reported-and-rethrown
  (let [seen (atom [])
        boom (ex-info "boom" {:k 1})]
    (with-observer*
      (fn [observation] (swap! seen conj observation))
      (fn []
        (let [h (mw/wrap-handler-observe (fn [_] (throw boom)) "memory")]
          (is (identical? boom
                          (try (h {:command "add"}) nil
                               (catch clojure.lang.ExceptionInfo e e)))
              "the handler's own exception reaches the caller")
          (is (= 1 (count @seen)))
          (is (= :error (:outcome (first @seen))))
          (is (identical? boom (:error (first @seen)))))))))

(deftest a-throwing-observer-cannot-break-the-call
  (with-observer*
    (fn [_] (throw (ex-info "observer is broken" {})))
    (fn []
      (let [h (mw/wrap-handler-observe (fn [_] ran) "memory")]
        (is (= ran (h {:command "add"})))))))

;; -----------------------------------------------------------------------------
;; Fan-out
;; -----------------------------------------------------------------------------

(deftest the-registry-lists-extensions-by-key-namespace
  (ext/register! :tool.observe/b identity)
  (ext/register! :tool.observe/a identity)
  (ext/register! :tool.observed/other identity)
  (ext/register! :tool/observe identity)
  (try
    (is (= [:tool.observe/a :tool.observe/b]
           (mapv first (ext/extensions-in-namespace "tool.observe")))
        "exact namespace match, sorted by key; :tool/observe and tool.observed do not match")
    (finally
      (doseq [k [:tool.observe/a :tool.observe/b :tool.observed/other]]
        (ext/deregister! k)))))

(deftest every-observer-receives-the-observation
  (let [legacy (atom [])
        flow   (atom [])
        other  (atom [])]
    (ext/register! mw/tool-observe-ext-key #(swap! legacy conj %))
    (ext/register! :tool.observe/carto-flow #(swap! flow conj %))
    (ext/register! :tool.observe/other #(swap! other conj %))
    (let [h (mw/wrap-handler-observe (fn [_] ran) "bash")
          out (h {:command "ls"})]
      (is (= ran out))
      (is (= 1 (count @legacy)))
      (is (= 1 (count @flow)))
      (is (= 1 (count @other)))
      (is (= (first @legacy) (first @flow) (first @other))
          "all observers get the same observation"))))

(deftest two-family-observers-both-receive-without-the-legacy-key
  (let [a (atom 0) b (atom 0)]
    (ext/register! :tool.observe/a (fn [_] (swap! a inc)))
    (ext/register! :tool.observe/b (fn [_] (swap! b inc)))
    (is (= ran ((mw/wrap-handler-observe (fn [_] ran) "memory") {:command "add"})))
    (is (= [1 1] [@a @b]))))

(deftest a-throwing-observer-does-not-stop-the-others-or-the-result
  (let [after (atom [])
        legacy (atom [])]
    ;; keys sort :tool.observe/a < :tool.observe/z, so the thrower runs between
    ;; the legacy observer and the one after it
    (ext/register! mw/tool-observe-ext-key #(swap! legacy conj %))
    (ext/register! :tool.observe/a (fn [_] (throw (ex-info "broken observer" {}))))
    (ext/register! :tool.observe/z #(swap! after conj %))
    (is (= ran ((mw/wrap-handler-observe (fn [_] ran) "memory") {:command "add"}))
        "the tool result is unaffected")
    (is (= 1 (count @legacy)) "the observer before the thrower ran")
    (is (= 1 (count @after)) "the observer after the thrower still ran")))

(deftest a-throwing-observer-does-not-hide-the-handlers-own-exception
  (let [seen (atom [])
        boom (ex-info "boom" {})]
    (ext/register! :tool.observe/a (fn [_] (throw (ex-info "broken observer" {}))))
    (ext/register! :tool.observe/z #(swap! seen conj %))
    (is (identical? boom
                    (try ((mw/wrap-handler-observe (fn [_] (throw boom)) "memory") {})
                         nil
                         (catch clojure.lang.ExceptionInfo e e))))
    (is (= [:error] (map :outcome @seen)))))

(deftest emit-observation-reports-how-many-observers-ran
  (is (= 0 (mw/emit-observation! {:tool "x"})))
  (ext/register! mw/tool-observe-ext-key (fn [_] nil))
  (ext/register! :tool.observe/a (fn [_] (throw (ex-info "x" {}))))
  (is (= 2 (mw/emit-observation! {:tool "x"}))
      "a thrower still counts: it was called"))

;; -----------------------------------------------------------------------------
;; :started-at and the schema
;; -----------------------------------------------------------------------------

(deftest started-at-is-taken-before-the-handler-and-not-after-at
  (let [seen (atom [])
        before (System/currentTimeMillis)]
    (ext/register! :tool.observe/a #(swap! seen conj %))
    ((mw/wrap-handler-observe (fn [_] (Thread/sleep 25) ran) "bash") {:command "sleep"})
    (let [{:keys [started-at at]} (first @seen)]
      (is (integer? started-at))
      (is (<= before started-at at) "started-at <= at")
      (is (>= (- at started-at) 20) "the handler's runtime is inside the interval"))))

(deftest the-observation-conforms-to-the-schema
  (let [seen (atom [])]
    (ext/register! :tool.observe/a #(swap! seen conj %))
    (let [ok  (mw/wrap-handler-observe (fn [_] ran) "project")
          bad (mw/wrap-handler-observe (fn [_] (throw (ex-info "boom" {}))) "bash")]
      (ok {:command "kanban list" :_caller_id "coordinator:1" :directory "/tmp"})
      (try (bad {:command "ls"}) (catch Exception _ nil))
      (is (= 2 (count @seen)))
      (doseq [o @seen]
        (is (m/validate mw/ToolObservation o)
            (pr-str (m/explain mw/ToolObservation o)))))))

(deftest the-schema-requires-started-at
  (let [o (mw/tool-observation "bash" {:command "ls"} 5 10 {:outcome :ok :result ran})]
    (is (m/validate mw/ToolObservation o))
    (is (= 5 (:started-at o)))
    (is (= 10 (:at o)))
    (is (not (m/validate mw/ToolObservation (dissoc o :started-at))))
    (is (not (m/validate mw/ToolObservation (assoc o :outcome :weird))))))

(deftest the-four-arity-observation-has-a-zero-duration
  (let [o (mw/tool-observation "bash" {:command "ls"} 7 {:outcome :ok :result ran})]
    (is (= 7 (:at o) (:started-at o)))
    (is (m/validate mw/ToolObservation o))))
