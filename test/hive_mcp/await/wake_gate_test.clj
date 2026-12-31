(ns hive-mcp.await.wake-gate-test
  "A wake that finds no place waits: the extension :await/wake-gate holds it back
   without spending an attempt, and it starts by itself once the gate lets it."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.await.ports :as ports]
            [hive-mcp.await.registry :as registry]
            [hive-mcp.await.sources.manual :as manual]
            [hive-mcp.extensions.registry :as ext]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private places
  ;; {:free n :started [ling-id]}: a parent with `n` places left.
  (atom nil))

(defmethod ports/open-resumer :gated-stub
  [{:keys [ling-id]}]
  (fn [_req]
    (swap! places #(-> % (update :free dec) (update :started conj ling-id)))
    {:spawned (str ling-id "-wg1")}))

(defn- gate [_owner]
  (when-not (pos? (:free @places)) "no place is free"))

(use-fixtures :each
  (fn [t]
    (let [prior (ext/get-extension :await/wake-gate)]
      (reset! places {:free 0 :started []})
      (ext/register! :await/wake-gate gate)
      (try (t)
           (finally
             (if prior
               (ext/register! :await/wake-gate prior)
               (ext/deregister! :await/wake-gate)))))))

(defn- wait-until [pred]
  (let [end (+ (System/currentTimeMillis) 10000)]
    (loop []
      (or (pred)
          (when (< (System/currentTimeMillis) end)
            (Thread/sleep 10)
            (recur))))))

(defn- with-registry [f]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "await-gate" (make-array java.nio.file.attribute.FileAttribute 0)))
        reg (assoc (registry/make-registry (str (io/file dir "registry.edn")) {:max-attempts 2})
                   :ask-again-ms 20)]
    (try (registry/init! reg)
         (f reg)
         (finally (registry/shutdown! reg)))))

(defn- park-and-fire! [reg ids]
  (doseq [id ids]
    (registry/create! reg {:id id :owner {:kind :gated-stub :ling-id id}
                           :subscription {:type :manual}})
    (registry/arm! reg id (str "run-" id)))
  (doseq [id ids] (manual/fire! {} id)))

(defn- statuses [reg ids]
  (frequencies (map #(:status (registry/lookup reg %)) ids)))

(deftest twenty-wakes-at-once-with-five-places-five-start-and-fifteen-wait
  (with-registry
    (fn [reg]
      (let [ids (mapv #(str "g" %) (range 20))]
        (swap! places assoc :free 5)
        (park-and-fire! reg ids)
        (is (wait-until #(= {:woken 5 :waking 15} (statuses reg ids))))
        (Thread/sleep 300)
        (testing "they asked many times more than :max-attempts, and none gave up"
          (is (= {:woken 5 :waking 15} (statuses reg ids)))
          (is (= 5 (count (:started @places))))
          (doseq [id ids
                  :let [a (registry/lookup reg id)]
                  :when (= :waking (:status a))]
            (is (= 0 (:attempt a)))
            (is (= {:ok? false :waiting "no place is free"} (registry/resume-result reg id)))))
        (testing "each starts once when places come free"
          (swap! places assoc :free 15)
          (is (wait-until #(= {:woken 20} (statuses reg ids))))
          (is (= (sort ids) (sort (:started @places)))))))))

(deftest a-cancelled-wake-does-not-ask-again
  (with-registry
    (fn [reg]
      (park-and-fire! reg ["c1"])
      (is (wait-until #(:waiting (registry/resume-result reg "c1"))))
      (registry/cancel! reg "c1")
      (swap! places assoc :free 1)
      (Thread/sleep 200)
      (is (= [] (:started @places)))
      (is (= :cancelled (:status (registry/lookup reg "c1")))))))

(deftest a-gate-that-throws-holds-no-wake-back
  (ext/register! :await/wake-gate (fn [_] (throw (ex-info "registry down" {}))))
  (with-registry
    (fn [reg]
      (park-and-fire! reg ["t1"])
      (is (wait-until #(= :woken (:status (registry/lookup reg "t1"))))))))
