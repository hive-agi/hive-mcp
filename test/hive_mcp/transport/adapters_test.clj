(ns hive-mcp.transport.adapters-test
  "Every shipped port can be served: its namespace is named, it loads, and it
   registers each adapter of the shipped chain that core provides. Boot loads
   them before the registry binds."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.config.core :as config]
            [hive-mcp.config.doctor :as doctor]
            [hive-mcp.config.merge :as merge]
            [hive-mcp.system.layer3]
            [hive-mcp.test.stub.log-capture :refer [with-captured-logs]]
            [hive-mcp.tools.hive-project :as hive-project]
            [hive-mcp.transport.adapters :as adapters]
            [hive-mcp.transport.registry :as reg]
            [integrant.core :as ig]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each (fn [f] (reg/clear!) (try (f) (finally (reg/clear!)))))

(def ^:private shipped (dissoc merge/default-transports :defaults))

(def ^:private addon-adapters
  "Shipped chain entries that an addon provides, so core alone answers nil."
  #{[:task-dispatch :hive-agent-swarm]})

(deftest every-shipped-port-names-its-namespace
  (is (= (set (keys shipped)) (set (keys adapters/port-namespaces)))
      "a port added to the shipped chains needs a namespace here, or it ships dead"))

(deftest every-shipped-adapter-is-registered-after-the-load
  (let [report (adapters/load-adapters!)]
    (is (= #{:loaded} (set (vals report))) (pr-str report))
    (doseq [[port {:keys [chain]}] shipped
            adapter chain
            :when (not (contains? addon-adapters [port adapter]))]
      (is (some? (reg/open-adapter port adapter)) (str port " " adapter)))
    (testing "bound from the shipped config, no port is unserved without an editor"
      (reg/rebind! merge/default-transports)
      (is (= [] (adapters/unserved-ports (reg/status) doctor/editor-adapters false))))))

(deftest the-addon-adapters-belong-to-shipped-chains
  (is (set/subset? addon-adapters
                   (set (for [[port {:keys [chain]}] shipped a chain] [port a])))))

(deftest a-namespace-that-does-not-load-costs-its-own-port-only
  ;; captured, not printed: the CI log gate reads the message of this load
  ;; failure as a test namespace that did not load
  (with-captured-logs sink
    (let [report (adapters/load-adapters! '{:repl  hive-mcp.transport.repl
                                            :ghost hive-mcp.transport.no-such-namespace})]
      (is (= :loaded (:repl report)))
      (is (string? (:ghost report)))
      (is (= [["transport adapters of" :ghost "did not load from" 'hive-mcp.transport.no-such-namespace]]
             (mapv :vargs (filter #(= :warn (:level %)) @sink)))
          "the log names the port, in the words `config doctor` tells to look for"))))

(deftest boot-loads-the-adapters-before-it-binds-the-chains
  (let [calls (atom [])
        note  (fn [k answer] (fn [& _] (swap! calls conj k) answer))]
    (with-redefs [config/load-global-config!                  (note :config {})
                  adapters/load-adapters!                     (note :adapters {})
                  reg/install!                                (note :bind {:bound {} :probes {}})
                  hive-project/scan-and-generate-missing!     (note :scan {})]
      (is (= :running (:status (ig/init-key :hive/config {})))))
    (is (= [:config :adapters :bind :scan] @calls))))

(defmethod reg/open-adapter [:unserved-test :plain] [_ _] (fn [_] {:ok 1}))
(defmethod reg/open-adapter [:unserved-test :emacs] [_ _] (fn [_] {:ok 1}))

(defn- unserved [chain editor-up?]
  (reg/rebind! {:unserved-test {:chain chain}})
  (->> (adapters/unserved-ports (reg/status) doctor/editor-adapters editor-up?)
       (filterv #(= :unserved-test (:port %)))))

(deftest a-port-is-unserved-when-no-registered-adapter-can-run
  (testing "nothing registered"
    (is (= [{:port :unserved-test :chain [:missing] :registered []}] (unserved [:missing] true))))
  (testing "only an editor adapter registered: served while an editor runs"
    (is (= [{:port :unserved-test :chain [:missing :emacs] :registered [:emacs]}]
           (unserved [:missing :emacs] false)))
    (is (= [] (unserved [:missing :emacs] true))))
  (testing "one editor-free adapter registered is enough"
    (is (= [] (unserved [:emacs :plain] false))))
  (testing "a port with no chain is switched off, not broken"
    (is (= [] (unserved [] false)))))
