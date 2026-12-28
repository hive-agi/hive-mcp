(ns hive-mcp.tools.kanban.owner-liveness-test
  "hive-mcp answers a coordinator owner's liveness behind hive-spi.worktree
   IOwnerLiveness, through claim/token-live? (card 20261207132400-2f38aa6b).
   Before this adapter the slot held only the Noop, so a worktree owned by a
   running coordinator read :unknown. A coordinator is :dead only when its
   token names session records and none of their processes runs; a token
   this host cannot measure is :unknown, never :dead. Owners that are not a
   coordinator session are asked of the adapter installed before this one."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.tools.kanban.owner-liveness :as ol]
            [hive-spi.worktree :as wt]
            [hive-spi.worktree.registry :as wreg]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- restore-slot [f]
  (let [had? (wreg/liveness-set?)
        old  (wreg/get-liveness)]
    (try (f)
         (finally (if had? (wreg/set-liveness! old) (wreg/clear-liveness!))))))

(use-fixtures :each restore-slot)

(def ^:private records
  [{:pid 4101 :session-id "aaaa1111-0000-4000-8000-000000000001"}
   {:pid 4102 :session-id "bbbb2222-0000-4000-8000-000000000002"}])

(def ^:private ports
  {:session-records (constantly records)
   :pid-alive?      #(contains? #{4101 7001} %)})

(defn- prev-answering [m]
  (reify wt/IOwnerLiveness
    (owner-status [_ owner] (get m owner :unknown))))

;; ---------------------------------------------------------------------------
;; The pure decision
;; ---------------------------------------------------------------------------

(deftest coordinator-status-reads-the-session-records
  (let [st #(ol/coordinator-status % records (:pid-alive? ports))]
    (is (= :live (st "coordinator:aaaa1111")) "a session whose process runs")
    (is (= :live (st "coordinator:aaaa1111-hive")) "a project suffix names the same session")
    (is (= :live (st "coordinator:4101")) "a pid token whose process runs")
    (is (= :dead (st "coordinator:bbbb2222")) "named by a record, its process is gone")
    (is (= :unknown (st "coordinator:cccc3333"))
        "a token no record names is not seen: unknown, where token-live? says false")
    (is (= :unknown (st "coordinator")) "the lane without a session cannot be measured")
    (is (= :unknown (st "ling-abc")) "not a coordinator id")
    (is (= :unknown (st nil)))
    (is (= :unknown (st "  ")))))

(deftest a-host-with-no-session-records-is-never-dead
  (let [st #(ol/coordinator-status % nil (:pid-alive? ports))]
    (is (= :live (st "coordinator:7001")) "a running pid is still measured")
    (is (= :unknown (st "coordinator:7002"))
        "a gone pid may be a session that moved to another process")
    (is (= :unknown (st "coordinator:aaaa1111")))))

(deftest a-session-that-moved-to-a-live-process-is-live
  ;; Review 20261207160614-7aadb009 B1: coordinator:4102 is the pid its
  ;; session ran under; the session resumed under pid 4101 (alive) and the
  ;; stale record of 4102 is still on disk. The owner is judged by SESSION.
  (let [sid     "bbbb2222-0000-4000-8000-000000000002"
        records [{:pid 4102 :session-id sid} {:pid 4101 :session-id sid}]]
    (is (= :live (ol/coordinator-status "coordinator:4102" records #{4101})))
    (is (= :live (ol/coordinator-status "coordinator:bbbb2222" records #{4101})))
    (testing "dead only when no process of any session the token names runs"
      (is (= :dead (ol/coordinator-status "coordinator:4102" records #{}))))))

(deftest a-missing-pid-port-is-unknown-never-dead
  ;; Review B2: :pid-alive? is optional in claim/LivenessPorts; a missing
  ;; fact is :unknown.
  (let [sid  "bbbb2222-0000-4000-8000-000000000002"
        impl (ol/liveness {:session-records (constantly [{:pid 4101 :session-id sid}])}
                          wreg/noop-liveness)]
    (is (= :unknown (wt/owner-status impl "coordinator:bbbb2222")))
    (is (= :unknown (wt/owner-status impl "coordinator:4101")))
    (is (= :unknown (wt/owner-status (ol/liveness {} wreg/noop-liveness) "coordinator:bbbb2222"))
        "no ports at all")))

;; ---------------------------------------------------------------------------
;; The adapter against the contract's cases
;; ---------------------------------------------------------------------------

(deftest the-adapter-conforms
  (let [impl    (ol/liveness ports wreg/noop-liveness)
        results (wt/conformance impl {:live "coordinator:aaaa1111"
                                      :dead "coordinator:bbbb2222"})]
    (is (every? :ok? results) (pr-str (remove :ok? results)))
    (is (= #{:status/never-throws :status/in-vocabulary :status/nil-owner-is-unknown
             :status/unseen-owner-is-unknown :fixture/live :fixture/dead}
           (set (map :case results))))))

(deftest a-failing-port-is-unknown-not-a-throw
  (let [impl (ol/liveness {:session-records #(throw (ex-info "disk" {}))
                           :pid-alive?      (constantly true)}
                          wreg/noop-liveness)]
    (is (= :unknown (wt/owner-status impl "coordinator:aaaa1111")))
    (is (every? :ok? (wt/conformance impl)))))

(deftest other-owners-go-to-the-previous-adapter
  (let [prev (prev-answering {"ling-p" :parked "ling-l" :live "coordinator:cccc3333" :dead})
        impl (ol/liveness ports prev)]
    (is (= :parked (wt/owner-status impl "ling-p")) "a ling is the ling registry's to answer")
    (is (= :live (wt/owner-status impl "ling-l")))
    (is (= :dead (wt/owner-status impl "coordinator:cccc3333"))
        "a coordinator this host cannot see is asked of the previous adapter")
    (is (= :live (wt/owner-status impl "coordinator:aaaa1111"))
        "what this adapter measures it answers itself")
    (testing "a previous adapter that throws or leaks a foreign value is :unknown"
      (is (= :unknown (wt/owner-status (ol/liveness ports (reify wt/IOwnerLiveness
                                                             (owner-status [_ _] (throw (ex-info "x" {})))))
                                       "ling-x")))
      (is (= :unknown (wt/owner-status (ol/liveness ports (prev-answering {"ling-x" :gone}))
                                       "ling-x"))))))

;; ---------------------------------------------------------------------------
;; Installation into the hive-spi slot
;; ---------------------------------------------------------------------------

(deftest install-answers-through-the-registry-facade
  (wreg/clear-liveness!)
  (is (= :unknown (wreg/owner-status "coordinator:aaaa1111")) "before: the Noop")
  (ol/install! ports)
  (is (wreg/liveness-set?))
  (is (= :live (wreg/owner-status "coordinator:aaaa1111")))
  (is (= :dead (wreg/owner-status "coordinator:bbbb2222")))
  (is (= :unknown (wreg/owner-status "ling-never-seen"))))

(deftest install-keeps-the-adapter-installed-before-it
  (wreg/set-liveness! (prev-answering {"ling-p" :parked}))
  (ol/install! ports)
  (is (= :parked (wreg/owner-status "ling-p")))
  (is (= :live (wreg/owner-status "coordinator:aaaa1111"))))

;; ---------------------------------------------------------------------------
;; Install order (review B4): the swarm addon's ling adapter may be installed
;; before or after this one. The answers must not depend on the order, and a
;; re-install under a wrapping adapter must not add a second copy.
;; ---------------------------------------------------------------------------

(defrecord ^:private FakeLing [prev]
  wt/IOwnerLiveness
  (owner-status [_ owner]
    (if (= "ling-p" owner) :parked (wt/owner-status prev owner))))

(defn- chain [x] (take-while some? (iterate :prev x)))

(def ^:private probe-owners
  ["ling-p" "coordinator:aaaa1111" "coordinator:bbbb2222" "coordinator:cccc3333" "ling-x" nil])

(defn- answers [] (mapv wreg/owner-status probe-owners))

(deftest the-answers-do-not-depend-on-the-install-order
  (wreg/clear-liveness!)
  (ol/install! ports)
  (wreg/set-liveness! (->FakeLing (wreg/get-liveness)))
  (let [coordinator-first (answers)]
    (wreg/clear-liveness!)
    (wreg/set-liveness! (->FakeLing wreg/noop-liveness))
    (ol/install! ports)
    (is (= coordinator-first (answers)))
    (is (= [:parked :live :dead :unknown :unknown :unknown] coordinator-first))))

(deftest a-reinstall-under-a-wrapping-adapter-does-not-stack
  (wreg/clear-liveness!)
  (ol/install! ports)
  (wreg/set-liveness! (->FakeLing (wreg/get-liveness)))
  (ol/install! ports)
  (ol/install! ports)
  (is (= 1 (count (filter ol/adapter? (chain (wreg/get-liveness)))))
      "one coordinator adapter in the chain, whatever wraps it")
  (is (= :parked (wreg/owner-status "ling-p")))
  (is (= :live (wreg/owner-status "coordinator:aaaa1111"))))

(deftest a-second-install-does-not-stack
  (wreg/set-liveness! (prev-answering {"ling-p" :parked}))
  (ol/install! ports)
  (ol/install! ports)
  (let [installed (wreg/get-liveness)]
    (is (ol/adapter? installed))
    (is (not (ol/adapter? (:prev installed)))
        "the re-install wraps what was there before the first, not itself")
    (is (= :parked (wreg/owner-status "ling-p")))))
