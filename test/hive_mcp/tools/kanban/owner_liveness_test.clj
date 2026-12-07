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
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(deftest a-second-install-does-not-stack
  (wreg/set-liveness! (prev-answering {"ling-p" :parked}))
  (ol/install! ports)
  (ol/install! ports)
  (let [installed (wreg/get-liveness)]
    (is (ol/adapter? installed))
    (is (not (ol/adapter? (:prev installed)))
        "the re-install wraps what was there before the first, not itself")
    (is (= :parked (wreg/owner-status "ling-p")))))
