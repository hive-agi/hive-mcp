(ns hive-mcp.vectordb.resilience-test
  "Protocol-level tests for the cross-store resilience seam.

   No real backend required — every test uses a `reify` of
   `IMemoryStoreLiveness` so we can assert the orchestration contract
   (catch transient → kick → await → retry once) without a milvus,
   qdrant or chroma instance.

   Reload-safety: this ns assumes the protocol surface is loaded; it
   never re-`defprotocol`s anything itself."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-spi.memory.ports :as ports]
            [hive-spi.memory.registry :as registry]
            [hive-mcp.resilience.store :as resilience]
            [hive-test.golden :refer [deftest-golden]]
            [hive-mcp.test-support.registry-isolation :as registry-isolation]
            [hive-mcp.vectordb.resilience :as vr]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Reified IMemoryStore + IMemoryStoreLiveness stubs
;; =============================================================================

(defn- minimal-imemstore
  "The IMemoryStore protocol has 16 required methods; the resilience
   layer only ever touches the IMemoryStoreLiveness surface, so we
   reify the rest with constant returns just so `register-store!`'s
   `satisfies?` precondition is satisfied."
  []
  (reify ports/IMemoryStore
    (connect! [_ _] {:success? true})
    (disconnect! [_] {:success? true})
    (connected? [_] true)
    (health-check [_] {:healthy? true :backend "stub"})
    (add-entry! [_ _])
    (get-entry [_ _])
    (update-entry! [_ _ _])
    (delete-entry! [_ _])
    (query-entries [_ _])
    (search-similar [_ _ _])
    (supports-semantic-search? [_] false)
    (cleanup-expired! [_])
    (entries-expiring-soon [_ _ _])
    (find-duplicate [_ _ _ _])
    (store-status [_] {:backend "stub"})
    (reset-store! [_] true)))

;; LiveStub is a plain defrecord; we attach IMemoryStoreLiveness via
;; `extend` (not `extend-type` or `reify`) so the protocol impl lands in
;; the protocol's :impls map by class identity rather than by host-
;; interface inheritance. In long-running REPLs where multiple protocol
;; generations coexist, `satisfies?` against a reify can return false
;; because the reify's interface class and the protocol's :on-interface
;; class are different objects with the same name. `extend` sidesteps
;; that entirely.

(defrecord LiveStub [calls-atom probe-result kick-effect await-result])

;; The registry's `register-store!` requires an IMemoryStore. The resilience
;; seam only calls the liveness methods, so the rest are constant returns.
(extend LiveStub
  ports/IMemoryStore
  {:connect!                  (fn [_ _] {:success? true})
   :disconnect!               (fn [_] {:success? true})
   :connected?                (fn [_] true)
   :health-check              (fn [_] {:healthy? true :backend "stub"})
   :add-entry!                (fn [_ _])
   :get-entry                 (fn [_ _])
   :update-entry!             (fn [_ _ _])
   :delete-entry!             (fn [_ _])
   :query-entries             (fn [_ _])
   :search-similar            (fn [_ _ _])
   :supports-semantic-search? (fn [_] false)
   :cleanup-expired!          (fn [_])
   :entries-expiring-soon     (fn [_ _ _])
   :find-duplicate            (fn [_ _ _ _])
   :store-status              (fn [_] {:backend "stub"})
   :reset-store!              (fn [_] true)})

(extend LiveStub
  ports/IMemoryStoreLiveness
  {:-probe!
   (fn [this]
     (swap! (:calls-atom this) conj :probe!)
     (:probe-result this))
   :-kick-reconnect!
   (fn [this]
     (swap! (:calls-atom this) conj :kick-reconnect!)
     (when-let [eff (:kick-effect this)] (eff))
     nil)
   :-await-reconnect!
   (fn [this budget-ms]
     (swap! (:calls-atom this) conj [:await-reconnect! budget-ms])
     (:await-result this))})

(defn- live-stub
  "Build a LiveStub with the given orchestration knobs. Records each
   liveness-method invocation into `calls-atom` for assertions."
  [calls-atom & {:keys [probe-result kick-effect await-result]
                 :or {probe-result true
                      await-result true}}]
  (->LiveStub calls-atom probe-result kick-effect await-result))

;; =============================================================================
;; Fixtures — isolate registry mutation
;; =============================================================================

(defn- put-store! [k store]
  (registry/register-store! k store))

(defn- registry-fixture
  "Run each test against an empty store registry. Refuses a running addon
   server before any write, empties the slot map and puts the exact prior one
   back in one atomic swap; the global reset-registry! is never called."
  [t]
  (registry-isolation/with-restored-store-registry
    (fn []
      (registry-isolation/restore-stores! {})
      (t))))

(use-fixtures :each registry-fixture)

(deftest registry-fixture-cannot-clobber-a-live-registry
  ;; Test isolation (card 20260629165759-7b9fd43c): the fixture called the
  ;; global reset-registry! before and after every test and re-registered the
  ;; prior stores one by one, with no addon-server refusal.
  (is (= registry-isolation/isolated-fixture-report
         (registry-isolation/fixture-isolation-report registry-fixture))))

;; =============================================================================
;; transient-failure? — pure classification
;; =============================================================================

(deftest transient-failure?-detects-IOException
  (testing "java.io.IOException at any depth in the cause chain"
    (let [io   (java.io.IOException. "connect timed out")
          wrap (java.util.concurrent.ExecutionException. "wrap" io)]
      (is (true? (resilience/transient-failure? io)))
      (is (true? (resilience/transient-failure? wrap))))))

(deftest transient-failure?-detects-cause-io-ex-data
  (testing "ex-info with {:cause :io} ex-data — the HTTP transport tag"
    (let [t (ex-info "boom" {:cause :io})]
      (is (true? (resilience/transient-failure? t))))))

(deftest transient-failure?-detects-message-markers
  (testing "any of the cross-store transient markers in the message"
    (doseq [marker ["selector manager closed" "UNAVAILABLE"
                    "Connection reset" "Keepalive failed"]]
      (is (true? (resilience/transient-failure? (Exception. marker)))
          (str "marker not detected: " marker)))))

(deftest transient-failure?-rejects-fatal
  (testing "non-transient errors stay fatal"
    (is (false? (resilience/transient-failure?
                 (IllegalArgumentException. "schema mismatch"))))
    (is (false? (resilience/transient-failure?
                 (ex-info "auth failed" {:cause :auth}))))))

;; =============================================================================
;; kick-and-wait! — protocol dispatch
;; =============================================================================

(deftest kick-and-wait!-no-store-returns-false
  (testing "no registered store → no-op + false (graceful)"
    (is (false? (resilience/kick-and-wait! 100)))))

(deftest kick-and-wait!-non-liveness-store-returns-false
  (testing "store without IMemoryStoreLiveness → no-op + false"
    (put-store! :default (minimal-imemstore))
    (is (false? (resilience/kick-and-wait! 100)))))

(deftest kick-and-wait!-dispatches-via-protocol
  (testing "liveness-extending store → kick + await sequence"
    (let [calls (atom [])]
      (put-store! :default (live-stub calls :await-result true))
      (is (true? (resilience/kick-and-wait! 500)))
      (is (= [:kick-reconnect! [:await-reconnect! 500]] @calls)
          "kick-and-wait! must call -kick-reconnect! then -await-reconnect!"))))

(deftest kick-and-wait!-propagates-await-result
  (testing "await=false → kick-and-wait! reports false"
    (let [calls (atom [])]
      (put-store! :default (live-stub calls :await-result false))
      (is (false? (resilience/kick-and-wait! 100))))))

;; =============================================================================
;; call-with-resilience — orchestration contract
;; =============================================================================

(deftest call-with-resilience-passes-success-through
  (testing "happy path: f returns ok, no kick, single call"
    (let [calls (atom [])]
      (put-store! :default (live-stub calls))
      (is (= 42 (resilience/call-with-resilience (constantly 42))))
      (is (empty? @calls)
          "no liveness method should be touched on a successful call"))))

(deftest call-with-resilience-rethrows-fatal
  (testing "non-transient error: re-throws unchanged, no kick"
    (let [calls (atom [])]
      (put-store! :default (live-stub calls))
      (is (thrown? IllegalArgumentException
                   (resilience/call-with-resilience
                    (fn [] (throw (IllegalArgumentException. "fatal"))))))
      (is (empty? @calls)
          "fatal exceptions must NOT trigger the heal loop"))))

(deftest call-with-resilience-retries-once-on-transient
  (testing "transient → kick + await + retry once; second attempt's value wins"
    (let [calls    (atom [])
          attempts (atom 0)
          f        (fn []
                     (swap! attempts inc)
                     (if (= 1 @attempts)
                       (throw (java.io.IOException. "selector manager closed"))
                       :recovered))]
      (put-store! :default (live-stub calls :await-result true))
      (is (= :recovered (resilience/call-with-resilience f 200)))
      (is (= 2 @attempts) "f called exactly twice (initial + retry)")
      (is (= [:kick-reconnect! [:await-reconnect! 200]] @calls)
          "kick + await dispatched on the transient path"))))

(deftest call-with-resilience-rethrows-when-retry-also-fails
  (testing "transient that recurs after heal → second throw propagates"
    (let [calls (atom [])]
      (put-store! :default (live-stub calls :await-result false))
      (is (thrown-with-msg? java.io.IOException #"still dead"
            (resilience/call-with-resilience
             (fn [] (throw (java.io.IOException. "still dead")))
             100))))))

;; The DEPRECATED facade names (hive-mcp.vectordb.resilience), driven through
;; the same LiveStub port: every call-through and both macros, with the
;; liveness calls each path made.
(deftest-golden facade-call-throughs-golden
  "test/golden/hive-mcp/vectordb/resilience-facade.edn"
  (let [calls (atom [])
        _     (put-store! :default (live-stub calls :await-result true))
        run   (fn [thunk] (reset! calls []) {:out (thunk) :calls @calls})
        flaky (fn [] (let [n (atom 0)]
                       (fn [] (if (= 1 (swap! n inc))
                                (throw (java.io.IOException. "Connection reset"))
                                :recovered))))]
    {:budget       vr/default-budget-ms
     :transient?   (mapv vr/transient-failure? [(java.io.IOException. "x")
                                                (ex-info "t" {:cause :io})
                                                (IllegalStateException. "schema")])
     :kick         (run #(vr/kick-and-wait! 250))
     :ok           (run #(vr/call-with-resilience (constantly 7)))
     :retried      (run #(vr/call-with-resilience (flaky) 300))
     :result-ok    (run #(vr/call-with-resilience-result (constantly 8)))
     :result-retry (run #(vr/call-with-resilience-result (flaky) 300))
     :macro        (run #(vr/with-resilience (+ 1 2)))
     :macro-result (run #(vr/with-resilience-result :v))}))
