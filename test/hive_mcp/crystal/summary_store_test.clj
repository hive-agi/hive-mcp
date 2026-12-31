(ns hive-mcp.crystal.summary-store-test
  "A wrap whose embedding fails keeps its summary and names the cause."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.crystal.core :as crystal]
            [hive-mcp.crystal.synthesis :as synthesis]
            [hive-mcp.tools.consolidated.session :as session]
            [hive-mcp.tools.memory.crud.deferred :as deferred]
            [hive-mcp.vectordb.facade :as facade]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each
  (fn [t]
    (let [dir (str (java.nio.file.Files/createTempDirectory
                    "wrap-outbox" (make-array java.nio.file.attribute.FileAttribute 0)))]
      (try (binding [deferred/*queue-dir* dir] (t))
           (finally (run! io/delete-file (reverse (file-seq (io/file dir)))))))))

(def ^:private harvested
  {:progress-notes [{:content "Did X" :tags ["scope:project:p"]}]
   :completed-tasks [] :git-commits [] :directory "/tmp/wrap-outbox"
   :memory-ids-created [] :memory-ids-accessed []
   :session-timing {:session-start "s" :session-end "e" :duration-minutes 1}
   :summary {:progress-count 1}})

(defn- embed-fails [_]
  (throw (ex-info "embed-for-entry failed" {:result {:error :embedder/gate-timeout}})))

(defn- wrap! [index-fn delegated?]
  (with-redefs [synthesis/run-lifecycle-ops! (fn [& _] {})
                facade/index-memory-entry! index-fn
                facade/update-entry! (fn [& _] (throw (ex-info "not in the store" {})))
                crystal/synthesis-delegated? (constantly delegated?)
                crystal/mechanical-session-summary (constantly {:content "MECHANICAL" :tags ["wrap"]})
                crystal/summarize-session-progress (constantly {:content "SYNTHESIS" :tags ["wrap"]})]
    (synthesis/synthesize harvested)))

(deftest a-failed-embed-parks-the-summary
  (let [r (wrap! embed-fails false)
        parked (deferred/lookup (:summary-id r))]
    (is (nil? (:error r)) "the wrap did not fail")
    (is (= :embedder/gate-timeout (get-in r [:embedding-deferred :error])) "the cause is named")
    (is (str/includes? (str (:content parked)) "SYNTHESIS"))
    (is (= "p" (:project-id parked)))
    (is (some #{"pending-reembed"} (:tags parked)))
    (testing "wrap-status carries it"
      (let [out (session/wrap-outcome {:text (json/write-str r)})]
        (is (= (:summary-id r) (:summary-id out)))
        (is (= "gate-timeout" (get-in out [:embedding-deferred :error])))))))

(deftest a-parked-mechanical-summary-is-still-upgraded
  (let [r (wrap! embed-fails true)
        parked (deferred/lookup (:summary-id r))]
    (is (true? (get-in r [:synthesis :upgraded?])))
    (is (str/includes? (str (:content parked)) "SYNTHESIS"))
    (is (not (some #{"wrap-mechanical"} (:tags parked))))))

(deftest other-outcomes-are-unchanged
  (testing "a stored summary is not parked"
    (let [r (wrap! (constantly "stored-1") false)]
      (is (= "stored-1" (:summary-id r)))
      (is (not (contains? r :embedding-deferred)))
      (is (empty? (deferred/pending-ids)))))
  (testing "a store refusal is still an error"
    (let [r (wrap! (fn [_] (throw (ex-info "store down" {:error :boundary/x}))) false)]
      (is (= "store down" (:error r)))
      (is (nil? (:summary-id r)))
      (is (empty? (deferred/pending-ids))))))
