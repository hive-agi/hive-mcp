(ns hive-mcp.server.owner-liveness-boot-test
  "Where the coordinator owner-liveness adapter is installed at boot (review
   20261207160614-7aadb009 B4). resources/hive/system.edn has no edge
   between :hive/events and :hive/extensions, so their relative order is
   not fixed: the base, desktop, k8s-headless and bare profiles init
   :hive/extensions first, k8s-minimal inits :hive/events first. The install
   therefore does not ride on either key's order: it runs from the
   :hive/extensions key itself, before the extension loader mounts any addon
   (load-extensions!, on both boot paths: the Integrant key and nrepl-init!),
   and in the :discover :none branch that mounts no addon. An addon adapter
   installed at mount (the swarm addon's ling adapter) is then the OUTER one.
   The answers do not depend on that order as long as the outer adapter
   defers every coordinator id: see owner-liveness-test
   the-answers-do-not-depend-on-the-install-order."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.server.init :as init]
            [hive-mcp.system.layer3]
            [hive-mcp.tools.kanban.owner-liveness :as ol]
            [hive-spi.worktree :as wt]
            [hive-spi.worktree.registry :as wreg]
            [integrant.core :as ig]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- calls-during [f]
  (let [calls (atom [])]
    (with-redefs [init/install-owner-liveness! (fn [] (swap! calls conj :install) nil)
                  init/verify-memory-store!    (fn [] nil)]
      (with-redefs-fn {(requiring-resolve 'hive-mcp.extensions.loader/load-extensions!)
                       (fn [& _] (swap! calls conj :loader) [])}
        f))
    @calls))

(deftest the-adapter-is-installed-before-any-addon-mounts
  (is (= [:install :loader] (calls-during init/load-extensions!))))

(deftest init-events-no-longer-installs-it
  ;; installing it there ran after the addons under Integrant's order
  (let [calls (atom [])]
    (with-redefs [init/install-owner-liveness! (fn [] (swap! calls conj :install) nil)]
      (init/init-events!))
    (is (= [] @calls))))

;; ---------------------------------------------------------------------------
;; Through the Integrant key, composed with an outer addon adapter
;; ---------------------------------------------------------------------------

(defn- restore-slot [f]
  (let [had? (wreg/liveness-set?)
        old  (wreg/get-liveness)]
    (try (f)
         (finally (if had? (wreg/set-liveness! old) (wreg/clear-liveness!))))))

(use-fixtures :each restore-slot)

(def ^:private ports
  {:session-records (constantly [{:pid 4101 :session-id "aaaa1111-0000-4000-8000-000000000001"}
                                 {:pid 4102 :session-id "bbbb2222-0000-4000-8000-000000000002"}])
   :pid-alive?      #(contains? #{4101} %)})

(defrecord FakeLing [rows defer-coordinators? prev]
  wt/IOwnerLiveness
  (owner-status [_ owner]
    (let [coordinator? (and (string? owner) (str/starts-with? owner "coordinator"))]
      (if (and coordinator? defer-coordinators?)
        (wt/owner-status prev owner)
        (get rows owner (wt/owner-status prev owner))))))

(def ^:private ling-rows
  {"ling-p" :parked "coordinator:aaaa1111" :dead "coordinator:bbbb2222" :parked})

(defn- chain [x] (take-while some? (iterate :prev x)))

(def ^:private probe-owners
  ["ling-p" "coordinator:aaaa1111" "coordinator:bbbb2222" "coordinator:cccc3333" "ling-x" nil])

(defn- boot-extensions!
  "The :hive/extensions key with addon discovery off, then the installed
   coordinator adapter re-pointed at the test ports where it sits."
  []
  (ig/init-key :hive/extensions {:discover :none})
  (is (= 1 (count (filter ol/adapter? (chain (wreg/get-liveness)))))
      "the :hive/extensions key installed the coordinator adapter")
  (ol/install! ports))

(defn- answers-in-order [defer?]
  (let [mount-ling! #(wreg/set-liveness! (->FakeLing ling-rows defer? (wreg/get-liveness)))]
    (wreg/clear-liveness!)
    (boot-extensions!)
    (mount-ling!)
    (let [a {:chain   (mapv type (chain (wreg/get-liveness)))
             :answers (mapv wreg/owner-status probe-owners)}]
      (wreg/clear-liveness!)
      (mount-ling!)
      (boot-extensions!)
      {:a a :b {:answers (mapv wreg/owner-status probe-owners)}})))

(deftest the-extensions-key-installs-the-coordinator-adapter-inner
  (let [{:keys [a b]} (answers-in-order true)]
    (testing "boot order: the addon adapter mounted after the key wraps the coordinator adapter"
      (is (= [FakeLing (type (ol/liveness)) (type wreg/noop-liveness)] (:chain a))))
    (testing "an outer adapter that defers every coordinator id, even one it has a row for"
      (is (= [:parked :live :dead :unknown :unknown :unknown] (:answers a)))
      (is (= (:answers a) (:answers b)) "both install orders give the same answers"))))

(deftest an-outer-adapter-that-answers-coordinators-breaks-the-boot-order
  ;; the contract the outer adapter must keep: its rows for a coordinator id
  ;; would shadow the coordinator adapter below it
  (let [{:keys [a b]} (answers-in-order false)]
    (is (= [:parked :dead :parked] (subvec (:answers a) 0 3)))
    (is (not= (:answers a) (:answers b)))))
