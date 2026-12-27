(ns hive-mcp.plan.plans-test
  "Tests for hive-mcp.plan.plans.

   Focus: the `get-or-create-collection` private fn and its
   `cache-and-return-collection!` helper, which DRYs the
   dimension-mismatch recreate branch and the fresh-create branch.

   AXIOM COMPLIANCE:
   - Tests run via nREPL, NOT bash.
   - Provider-side chroma calls are stubbed with `with-redefs`; no
     network / Chroma server required."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-mcp.plan.plans :as plans]
            [hive-mcp.embeddings.active :as active]
            [hive-spi.embeddings.ports :as ports]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; ======================================================================;; Fixtures
;; ======================================================================
(defn reset-cache-fixture [f]
  (plans/reset-collection-cache!)
  (f)
  (plans/reset-collection-cache!))

(use-fixtures :each reset-cache-fixture)

;; ======================================================================;; Private fn accessors (tests need to poke at private helpers)
;; ======================================================================
(def get-or-create-collection
  #'hive-mcp.plan.plans/get-or-create-collection)

(def cache-and-return-collection!
  #'hive-mcp.plan.plans/cache-and-return-collection!)

(def try-get-existing-collection
  #'hive-mcp.plan.plans/try-get-existing-collection)

(def create-collection-with-dimension
  #'hive-mcp.plan.plans/create-collection-with-dimension)

(def delete-collection!
  #'hive-mcp.plan.plans/delete-collection!)

(def collection-cache
  #'hive-mcp.plan.plans/collection-cache)

(defn- stub-provider
  "An EmbeddingProvider stub reporting DIM.

   The vector methods refuse: the collection path must not embed anything
   while deciding a dimension, so a call here is a defect, not a default."
  [dim]
  (reify ports/EmbeddingProvider
    (embed-text [_ _]
      (throw (ex-info "stub-provider: embed-text is not part of this path" {})))
    (embed-batch [_ _]
      (throw (ex-info "stub-provider: embed-batch is not part of this path" {})))
    (embedding-dimension [_] dim)))

;; ======================================================================;; cache-and-return-collection! helper
;; ======================================================================
(deftest cache-and-return-collection!-test
  (testing "caches collection and returns it (action :created)"
    (plans/reset-collection-cache!)
    (let [fake-coll {:id "fake-coll" :metadata {:dimension 768}}
          returned  (cache-and-return-collection! fake-coll 768 :created)]
      (is (= fake-coll returned) "returns the collection unchanged")
      (is (= fake-coll @@collection-cache) "caches the collection")))

  (testing "action :recreated also caches and returns"
    (plans/reset-collection-cache!)
    (let [fake-coll {:id "re-coll" :metadata {:dimension 4096}}
          returned  (cache-and-return-collection! fake-coll 4096 :recreated)]
      (is (= fake-coll returned))
      (is (= fake-coll @@collection-cache)))))

;; ======================================================================;; get-or-create-collection dispatch
;; ======================================================================
(deftest get-or-create-collection-cache-hit-test
  (testing "when cache hit, returns cached value WITHOUT calling provider"
    (let [cached      {:id "cached" :metadata {:dimension 768}}
          called-prov (atom false)
          called-ext  (atom false)
          called-crt  (atom false)]
      (reset! @collection-cache cached)
      (with-redefs [active/get-provider-for                        (fn [_] (reset! called-prov true) (stub-provider 768))
                    hive-mcp.plan.plans/try-get-existing-collection (fn [] (reset! called-ext true) nil)
                    hive-mcp.plan.plans/create-collection-with-dimension (fn [_] (reset! called-crt true) nil)]
        (is (= cached (get-or-create-collection)))
        (is (false? @called-prov) "provider not consulted")
        (is (false? @called-ext)  "existing-collection not consulted")
        (is (false? @called-crt)  "create-collection not called")))))

(deftest get-or-create-collection-fresh-create-test
  (testing "no cache, no existing collection -> fresh create path"
    (plans/reset-collection-cache!)
    (let [fresh       {:id "fresh" :metadata {:dimension 4096}}
          create-args (atom nil)]
      (with-redefs [active/get-provider-for                             (fn [_] (stub-provider 4096))
                    hive-mcp.plan.plans/try-get-existing-collection     (fn [] nil)
                    hive-mcp.plan.plans/create-collection-with-dimension (fn [dim]
                                                                           (reset! create-args dim)
                                                                           fresh)
                    hive-mcp.plan.plans/delete-collection!              (fn [] (throw (ex-info "should not delete" {})))]
        (let [result (get-or-create-collection)]
          (is (= fresh result) "returns newly created collection")
          (is (= 4096 @create-args) "create called with required dim")
          (is (= fresh @@collection-cache) "collection cached (via helper)"))))))

(deftest get-or-create-collection-dim-mismatch-recreate-test
  (testing "no cache, existing with wrong dim -> delete + recreate path"
    (plans/reset-collection-cache!)
    (let [stale        {:id "stale" :metadata {:dimension 768}}
          fresh        {:id "fresh" :metadata {:dimension 4096}}
          called-del   (atom false)
          create-args  (atom nil)
          ext-calls    (atom 0)]
      (with-redefs [active/get-provider-for                             (fn [_] (stub-provider 4096))
                    hive-mcp.plan.plans/try-get-existing-collection     (fn []
                                                                          (swap! ext-calls inc)
                                                                          stale)
                    hive-mcp.plan.plans/delete-collection!              (fn []
                                                                          (reset! called-del true)
                                                                          true)
                    hive-mcp.plan.plans/create-collection-with-dimension (fn [dim]
                                                                           (reset! create-args dim)
                                                                           fresh)]
        (let [result (get-or-create-collection)]
          (is (= fresh result)                  "returns NEW collection, not stale")
          (is (true? @called-del)               "delete-collection! was called")
          (is (= 4096 @create-args)             "create called with new dim")
          (is (= fresh @@collection-cache)      "new collection cached (via helper)"))))))

(deftest get-or-create-collection-dim-match-reuse-test
  (testing "no cache, existing with matching dim -> reuse path (no recreate)"
    (plans/reset-collection-cache!)
    (let [existing   {:id "existing" :metadata {:dimension 4096}}
          called-crt (atom false)
          called-del (atom false)]
      (with-redefs [active/get-provider-for                             (fn [_] (stub-provider 4096))
                    hive-mcp.plan.plans/try-get-existing-collection     (fn [] existing)
                    hive-mcp.plan.plans/delete-collection!              (fn [] (reset! called-del true) true)
                    hive-mcp.plan.plans/create-collection-with-dimension (fn [_] (reset! called-crt true) nil)]
        (let [result (get-or-create-collection)]
          (is (= existing result)               "returns existing collection")
          (is (false? @called-crt)              "no create when dim matches")
          (is (false? @called-del)              "no delete when dim matches")
          (is (= existing @@collection-cache)   "existing collection cached"))))))

(deftest reindex-plans!-test
  (testing "plans are indexed, non-plans and failures are skipped, not fatal"
    (let [indexed (atom [])]
      (with-redefs [plans/index-plan! (fn [e]
                                        (if (= "bad" (:id e))
                                          (throw (ex-info "boom" {}))
                                          (swap! indexed conj (:id e))))]
        (is (= {:indexed 2 :skipped 2}
               (plans/reindex-plans!
                [{:id "p1" :type "plan" :content "1. a"}
                 {:id "p2" :type "plan" :content "1. b"}
                 {:id "n1" :type "note"}
                 {:id "bad" :type "plan" :content "1. c"}])))
        (is (= ["p1" "p2"] @indexed)
            "only successful plans were indexed")))))
(deftest transition-status-test
  (testing "the machine advances one edge at a time"
    (is (true? (:ok? (plans/transition-status "draft" "active"))))
    (is (true? (:ok? (plans/transition-status "active" "completed"))))
    (is (= :advanced (:reason (plans/transition-status "draft" "active")))))
  (testing "idempotent re-application is a noop, not a failure"
    (is (true? (:ok? (plans/transition-status "active" "active"))))
    (is (= :noop (:reason (plans/transition-status "active" "active")))))
  (testing "anything can be superseded"
    (is (true? (:ok? (plans/transition-status "draft" "superseded"))))
    (is (true? (:ok? (plans/transition-status "completed" "superseded")))))
  (testing "terminal states do not reopen"
    (is (false? (:ok? (plans/transition-status "completed" "active"))))
    (is (= :illegal-transition (:reason (plans/transition-status "completed" "active")))))
  (testing "unknown status is refused"
    (is (false? (:ok? (plans/transition-status "draft" "bogus"))))
    (is (= :invalid-status (:reason (plans/transition-status "draft" "bogus")))))
  (testing "a missing stored status reads as draft"
    (is (= "draft" (:from (plans/transition-status nil "active"))))))
