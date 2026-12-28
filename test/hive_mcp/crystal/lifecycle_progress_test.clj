(ns hive-mcp.crystal.lifecycle-progress-test
  "run-lifecycle-ops! carries the progress keys a lifecycle addon reports
   (:scanned :remaining :done? :cursor) into its result and its log line,
   without reading them, and keeps every existing stat key set unchanged.

   Doubles: recording extensions registered under :ch/a … :ch/e and a
   recording timbre appender. No with-redefs."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-mcp.crystal.synthesis :as synthesis]
            [hive-mcp.extensions.registry :as ext]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private ch-keys [:ch/a :ch/b :ch/c :ch/d :ch/e])

(defn- run-with
  "Register one recording double per :ch key answering `reports`, run
   run-lifecycle-ops! under a recording appender, and answer
   {:result :calls :logs}."
  [reports]
  (let [calls (atom [])
        logs  (atom [])]
    (doseq [k ch-keys]
      (ext/register! k (fn [arg]
                         (swap! calls conj [k arg])
                         (get reports k {}))))
    (try
      (log/with-merged-config
        {:min-level :trace
         :appenders {:recording {:enabled? true
                                 :min-level :trace
                                 :fn (fn [data]
                                       (swap! logs conj (force (:msg_ data))))}}}
        {:result (synthesis/run-lifecycle-ops! "proj-x" "/tmp/proj-x")
         :calls @calls
         :logs @logs})
      (finally
        (doseq [k ch-keys] (ext/deregister! k))))))

(def ^:private promotion-report
  {:promoted 1 :skipped 2 :below 3 :errors 0 :evaluated 6
   :scanned 250 :remaining 9750 :done? false :cursor [1700000000000 42]})

(def ^:private decay-report
  {:decayed 4 :pruned 1 :fresh 0 :errors 0 :evaluated 5
   :scanned 6567 :remaining 0 :done? true :cursor nil})

(def ^:private reports
  {:ch/a promotion-report
   :ch/b decay-report
   :ch/c {:promoted 2 :candidates 10 :total-scanned 50
          :entries [{:id "m1" :content "private memory body"}]}
   :ch/d {:decayed 3 :expired 1 :total-scanned 20 :error nil}
   :ch/e {:files-captured 5}})

(deftest progress-keys-pass-through
  (let [{:keys [result calls]} (run-with reports)]
    (testing "every branch was dispatched once"
      (is (= (set ch-keys) (set (map first calls)))))
    (testing "the bounded branches keep the progress keys verbatim"
      (is (= {:promoted 1 :skipped 2 :below 3 :evaluated 6
              :scanned 250 :remaining 9750 :done? false
              :cursor [1700000000000 42]}
             (:promotion-stats result)))
      (is (= {:decayed 4 :pruned 1 :fresh 0 :evaluated 5
              :scanned 6567 :remaining 0 :done? true :cursor nil}
             (:decay-stats result))))
    (testing "branches that report no progress keep their old key sets"
      (is (= #{:promoted :candidates :total-scanned} (set (keys (:xpoll-stats result)))))
      (is (= #{:decayed :expired :total-scanned :error} (set (keys (:memory-decay-stats result)))))
      (is (= #{:files-captured} (set (keys (:file-provenance-stats result))))))
    (testing "addon internals stay out of the result"
      (is (not (contains? (:xpoll-stats result) :entries)))
      (is (not (contains? (:promotion-stats result) :errors)))
      (is (not (contains? (:decay-stats result) :errors))))
    (testing "the top-level key set is still exactly lifecycle-stat-keys"
      (is (= (set synthesis/lifecycle-stat-keys) (set (keys result)))))
    (testing "the result satisfies the published contract"
      (is (m/validate synthesis/LifecycleStats result)))))

(deftest progress-keys-reach-the-log-line
  (testing "one progress line names the scope and every reporting branch"
    (let [{:keys [logs]} (run-with reports)
          lines (filter #(str/starts-with? % "lifecycle progress") logs)]
      (is (= 1 (count lines)))
      (is (str/includes? (first lines) "proj-x"))
      (is (str/includes? (first lines) ":promotion-stats"))
      (is (str/includes? (first lines) ":remaining 9750"))
      (is (str/includes? (first lines) ":decay-stats"))
      (is (str/includes? (first lines) ":done? true"))
      (is (not (str/includes? (first lines) ":xpoll-stats")))))
  (testing "no progress reported, no progress line"
    (let [{:keys [logs]} (run-with (assoc reports
                                          :ch/a {:promoted 0 :skipped 0 :below 0 :evaluated 0}
                                          :ch/b {:decayed 0 :pruned 0 :fresh 0 :evaluated 0}))]
      (is (empty? (filter #(str/starts-with? % "lifecycle progress") logs))))))

(deftest progress-survives-a-failed-sibling
  (testing "a branch that throws keeps its error keys; the others keep progress"
    (doseq [k ch-keys]
      (ext/register! k (fn [_arg]
                         (if (= k :ch/c)
                           (throw (ex-info "HTTP Error" {}))
                           (get reports k {})))))
    (try
      (let [result (synthesis/run-lifecycle-ops! "proj-x" "/tmp/proj-x")]
        (is (= "HTTP Error" (:error (:xpoll-stats result))))
        (is (= 9750 (:remaining (:promotion-stats result))))
        (is (true? (:done? (:decay-stats result)))))
      (finally
        (doseq [k ch-keys] (ext/deregister! k))))))

(deftest lifecycle-progress-is-pure-projection
  (is (= {} (synthesis/lifecycle-progress nil)))
  (is (= {} (synthesis/lifecycle-progress {:xpoll-stats {:promoted 1}})))
  (is (= {:decay-stats {:scanned 3 :done? false}}
         (synthesis/lifecycle-progress
          {:decay-stats {:decayed 1 :scanned 3 :done? false}
           :xpoll-stats {:promoted 1}})))
  (testing "values are copied, not interpreted"
    (is (= {:a {:cursor :anything :remaining "?"}}
           (synthesis/lifecycle-progress {:a {:cursor :anything :remaining "?"}}))))
  (testing "keys come from the declared, extensible set"
    (is (= [:scanned :remaining :done? :cursor] synthesis/lifecycle-progress-keys))))
