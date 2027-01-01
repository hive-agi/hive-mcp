(ns hive-mcp.swarm.bootstrap.bootstrap-contract-test
  "Contract facets for the swarm bootstrap tree: the factory's source
   resolution and the NoopBootstrap and DatahikeBootstrap shims. The Datahike store lives in a temp
   directory owned and released by the test; the config port is an injected
   fn. Also the coverage gate for src/hive_mcp/swarm/bootstrap."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.swarm.addon-gate :as gate]
            [hive-mcp.swarm.bootstrap.datahike :as dh]
            [hive-mcp.swarm.bootstrap.factory :as factory]
            [hive-mcp.swarm.bootstrap.noop :as noop]
            [hive-mcp.swarm.bootstrap.protocol :as bp]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-test.golden :as golden]
            [hive-test.mutation :as mut]
            [malli.core :as m]
            [malli.generator :as mg]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- kind
  "Which implementation a bootstrap is, by its class name. NullBootstrap is the
   in-tree :none null object used when no durable backend is on the classpath;
   NoopBootstrap is the addon's."
  [bs]
  (let [n (.getName (class bs))]
    (cond (.endsWith n "NoopBootstrap") :noop
          (.endsWith n "NullBootstrap") :null
          (.endsWith n "DatahikeBootstrap") :datahike
          :else :emacs)))

(defn- database-exists?
  "hive-agent's datahike driver, late-bound: the hive-mcp compat shim over it
   was deleted (HAD-1), and only the addon-present tests call this."
  [cfg]
  ((requiring-resolve 'hive-agent.swarm.bootstrap.datahike-driver/database-exists?) cfg))

(defn- temp-path []
  (str (System/getProperty "java.io.tmpdir") "/m21-bootstrap-" (random-uuid)))

(defn- routing
  "Source resolution: explicit arg, then config, then the shipped default —
   :datahike when the durable backend is on the classpath, else :none (never
   :emacs, which is opt-in through config). An unknown or throwing source
   never escapes. The classpath probe is PINNED off (addon-available? false),
   so the golden is the same on a host with and without the addon."
  []
  (let [path (temp-path)
        pin  {:addon-available? false}
        built {:explicit-none     (factory/make-bootstrap (assoc pin :source :none) (constantly "datahike"))
               :string-source     (factory/make-bootstrap (assoc pin :source "none") (constantly nil))
               :config-none       (factory/make-bootstrap pin (fn [& _] "none"))
               :config-throws     (factory/make-bootstrap pin (fn [& _] (throw (ex-info "cfg" {}))))
               :default-headless  (factory/make-bootstrap pin (constantly nil))
               :unknown-source    (factory/make-bootstrap (assoc pin :source :bogus) (constantly nil))
               :datahike          (factory/make-bootstrap (assoc pin :source :datahike :db-path path)
                                                          (constantly nil))
               :emacs-opt-in      (factory/make-bootstrap (assoc pin :source :emacs) (constantly nil))}]
    (into (sorted-map) (map (fn [[k v]] [k (kind v)])) built)))

(golden/deftest-golden factory-routing-golden
  "test/golden/hive-mcp/swarm/bootstrap/factory-routing.edn"
  (routing))

(mut/deftest-mutations make-bootstrap-mutants-caught
  hive-mcp.swarm.bootstrap.factory/make-bootstrap
  ;; The mutant replaces the var, so it builds through the original captured
  ;; here: through the var it would call itself until the stack ran out.
  (let [original factory/make-bootstrap]
    [["always-null" (fn [_ _] (factory/->NullBootstrap))]
     ["ignores-explicit" (fn [_ config-fn]
                           (if (= "none" (try (config-fn :swarm-sync :source) (catch Exception _ nil)))
                             (factory/->NullBootstrap)
                             (original {:source :datahike :addon-available? false}
                                       (constantly nil))))]])
  (fn []
    (let [r (routing)]
      (is (= :null (:explicit-none r)))
      (is (= :null (:default-headless r)))
      (is (= :datahike (:datahike r))))))

(deftest default-source-is-datahike-when-the-addon-is-present-test
  (testing "the shipped default is :datahike with a durable backend, :none without — never :emacs"
    (is (= :datahike (factory/default-source true)))
    (is (= :none (factory/default-source false)))
    (is (= :datahike (kind (factory/make-bootstrap {:addon-available? true} (constantly nil))))
        "with the durable backend present the default builds the datahike bootstrap")
    (is (= :null (kind (factory/make-bootstrap {:addon-available? false} (constantly nil))))
        "with no durable backend the default builds the null bootstrap, not the emacs one")
    (is (= :emacs (kind (factory/make-bootstrap {:source :emacs :addon-available? false}
                                               (constantly nil))))
        ":emacs stays opt-in")))

(deftest null-bootstrap-keeps-nothing-test
  (let [bs (factory/make-bootstrap {:source :none :addon-available? false} (constantly nil))]
    (is (m/validate bp/Bootstrap bs))
    (is (= [] (factory/load-slaves bs)))
    (is (identical? bs (factory/snapshot-slave! bs "s1" {:name "s1"})))
    (is (identical? bs (factory/forget-slave! bs "s1")))
    (is (nil? (factory/close! bs)))))

(deftest every-built-bootstrap-satisfies-the-port-test
  (doseq [bs [(noop/make-noop-bootstrap)
              (noop/->NoopBootstrap)
              (noop/map->NoopBootstrap {:extra 1})
              (dh/make-datahike-bootstrap {:db-path (temp-path)})
              (factory/make-bootstrap {} (constantly nil))]]
    (is (m/validate bp/Bootstrap bs))))

(deftest noop-bootstrap-keeps-nothing-test
  (let [bs (noop/make-noop-bootstrap)]
    (is (= [] (factory/load-slaves bs)))
    (is (identical? bs (factory/snapshot-slave! bs "s1" {:name "s1"})))
    (is (identical? bs (factory/forget-slave! bs "s1")))
    (is (nil? (factory/close! bs)))
    (is (= [] (factory/load-slaves bs)) "a snapshot is discarded")))

(deftest datahike-bootstrap-round-trip-test
  (let [path (temp-path)
        bs   (dh/make-datahike-bootstrap {:db-path path})
        cfg  (:cfg bs)]
    (try
      (is (m/validate dh/Config cfg))
      (is (false? (database-exists? cfg)) "construction is lazy")
      (factory/snapshot-slave! bs "s1" {:name "one" :status :idle :depth 1 :cwd "/w"})
      (factory/snapshot-slave! bs "s2" {:name "two"})
      (factory/forget-slave! bs "s2")
      (let [rows (factory/load-slaves bs)]
        (is (every? #(m/validate bp/SlaveRow %) rows))
        ;; The datahike load hands back the row's :snapshot-at
        ;; (hive-agent 7a9cd1a); its value is the snapshot clock's.
        (is (every? #(inst? (:snapshot-at %)) rows))
        (is (= [{:slave-id "s1" :name "one" :status :idle :depth 1 :cwd "/w"}]
               (mapv #(dissoc % :snapshot-at) rows))))
      (is (true? (database-exists? cfg)))
      (finally
        (factory/close! bs)
        (doseq [f (reverse (file-seq (io/file path)))] (io/delete-file f true))))))

(deftest datahike-record-constructors-test
  (let [cfg (:cfg (dh/make-datahike-bootstrap {:db-path (temp-path)}))]
    (is (m/validate bp/Bootstrap (dh/->DatahikeBootstrap (atom nil) cfg)))
    (is (m/validate bp/Bootstrap (dh/map->DatahikeBootstrap {:conn-atom (atom nil) :cfg cfg})))
    (is (= "data/swarm/datahike" (get-in (dh/make-datahike-bootstrap) [:cfg :store :path])))))

;; NoopBootstrap and DatahikeBootstrap are hive-agent records behind compat
;; shims: without the addon only the shims' addon-missing behaviour is
;; observable, so the tests that build them run only with the addon (see
;; test-ns-hook). The port itself is exercised offline through this stub.
(defrecord StubBootstrap [rows]
  bp/ISwarmBootstrap
  (-load-slaves [_] (vec (vals @rows)))
  (-snapshot-slave! [this id data] (swap! rows assoc id (assoc data :slave-id id)) this)
  (-forget-slave! [this id] (swap! rows dissoc id) this)
  (-close! [_] nil))

(deftest factory-re-exports-drive-any-port-impl-test
  (testing "load/snapshot/forget/close go through the port, whatever implements it"
    (let [bs (->StubBootstrap (atom (sorted-map)))]
      (is (m/validate bp/Bootstrap bs))
      (is (identical? bs (factory/snapshot-slave! bs "s1" {:name "one"})))
      (is (identical? bs (factory/snapshot-slave! bs "s2" {:name "two"})))
      (is (identical? bs (factory/forget-slave! bs "s2")))
      (is (= [{:slave-id "s1" :name "one"}] (factory/load-slaves bs)))
      (is (every? #(m/validate bp/SlaveRow %) (factory/load-slaves bs)))
      (is (nil? (factory/close! bs))))))

(deftest factory-without-the-addon-test
  (testing "the :emacs source is built in hive-mcp and needs no addon"
    (is (= :null (kind (factory/make-bootstrap {:addon-available? false} (constantly nil))))
        "with no addon the shipped default is :none, never :emacs")
    (is (= :emacs (kind (factory/make-bootstrap {:source :emacs} (constantly nil))))
        ":emacs is still buildable, opt-in")
    (is (m/validate bp/Bootstrap (factory/make-bootstrap {:source :emacs} (constantly nil)))))
  (when-not (gate/present?)
    (testing "every source the addon builds raises :swarm/addon-missing"
      (is (gate/addon-missing? #(factory/make-bootstrap {:source :none} (constantly nil))))
      (is (gate/addon-missing? #(factory/make-bootstrap {:source :bogus} (constantly nil))))
      (is (gate/addon-missing? #(factory/make-bootstrap {:source :datahike :db-path (temp-path)}
                                                        (constantly nil))))
      (is (gate/addon-missing? #(noop/make-noop-bootstrap)))
      (is (gate/addon-missing? #(dh/make-datahike-bootstrap {:db-path (temp-path)}))))))

(deftest bootstrap-schemas-generate-test
  (doseq [s [bp/Bootstrap bp/SlaveRow dh/ConnAtom dh/Config factory/ConfigFn]]
    (is (seq (mg/sample s {:size 3})) (pr-str (m/form s)))))

(deftest every-bootstrap-contract-generates-both-sides-test
  (doseq [ns-sym '[hive-mcp.swarm.bootstrap.noop hive-mcp.swarm.bootstrap.datahike
                   hive-mcp.swarm.bootstrap.factory]
          [fn-sym {:keys [schema]}] (get (m/function-schemas) ns-sym)
          :let [s (m/schema schema)]
          arity (if (= :function (m/type s)) (m/children s) [s])
          side (take 2 (m/children arity))]
    (is (seq (mg/sample side {:size 2 :seed 7})) (str ns-sym "/" fn-sym))))

(def ^:private offline?
  "The tests that never build a hive-agent bootstrap."
  (gate/offline #{"factory-re-exports-drive-any-port-impl-test" "factory-without-the-addon-test"
                  "bootstrap-schemas-generate-test"
                  "every-bootstrap-contract-generates-both-sides-test"
                  "swarm-bootstrap-contracts-gate"}
                []))

(defn test-ns-hook [] (gate/run 'hive-mcp.swarm.bootstrap.bootstrap-contract-test offline?))

(deftest-contract-coverage swarm-bootstrap-contracts-gate
  {:paths ["src/hive_mcp/swarm/bootstrap"]
   :exempt {}})
