(ns hive-mcp.await.wake-gate-test
  "A wake that finds no place waits: the extension :await/wake-gate holds it back
   without spending an attempt, and it starts by itself once the gate lets it. When
   somebody resumes the run by hand meanwhile, the wait ends with that ling."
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

(def ^:private held
  ;; {:asked promise :answer promise :tries n}: the resumer :held-stub delivers the
  ;; first and then answers what the second brings.
  (atom nil))

(defn- hold! [answer]
  (reset! held {:asked (promise) :answer answer :tries 0}))

(defmethod ports/open-resumer :held-stub
  [_owner]
  (fn [_req]
    (let [{:keys [asked answer]} (swap! held update :tries inc)]
      (deliver asked true)
      (deref answer 10000 {:success false}))))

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

(defn- with-registry
  ([f] (with-registry 20 f))
  ([ask-again-ms f]
   (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                       "await-gate" (make-array java.nio.file.attribute.FileAttribute 0)))
         reg (assoc (registry/make-registry (str (io/file dir "registry.edn")) {:max-attempts 2})
                    :ask-again-ms ask-again-ms)]
     (try (registry/init! reg)
          (f reg)
          (finally (registry/shutdown! reg))))))

(defn- park-and-fire!
  ([reg ids] (park-and-fire! reg :gated-stub ids))
  ([reg kind ids]
   (doseq [id ids]
     (registry/create! reg {:id id :owner {:kind kind :ling-id id}
                            :subscription {:type :manual}})
     (registry/arm! reg id (str "run-" id)))
   (doseq [id ids] (manual/fire! {} id))))

(defn- waits? [reg id] (:waiting (registry/resume-result reg id)))

(defn- end-of [reg id] ((juxt :status :successor) (registry/lookup reg id)))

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
      (is (wait-until #(waits? reg "c1")))
      (registry/cancel! reg "c1")
      (swap! places assoc :free 1)
      (Thread/sleep 200)
      (is (= [] (:started @places)))
      (is (= :cancelled (:status (registry/lookup reg "c1")))))))

(deftest a-run-resumed-by-hand-while-its-wake-waits-gets-no-second-successor
  (let [late (atom [])
        sink @registry/late-forward-sink]
    (reset! registry/late-forward-sink
            (fn [successor entries] (swap! late conj [successor (mapv :prompt entries)])))
    (try
      (with-registry
        (fn [reg]
          (park-and-fire! reg ["h1" "h2"])
          (is (wait-until #(and (waits? reg "h1") (waits? reg "h2"))))
          (registry/record-forward! reg "h1" {:prompt "kept while it waited" :at 1})
          (is (= ["h1"] (registry/supersede! reg "run-h1" "by-hand")))
          (is (= [:woken "by-hand"] (end-of reg "h1")))
          (is (= :woken (get-in (registry/read-awaiters (:path reg)) ["h1" :status])))
          (is (= [["by-hand" ["kept while it waited"]]] @late))
          (testing "only the other run gets a successor once there are places"
            (swap! places assoc :free 2)
            (is (wait-until #(= [:woken "h2-wg1"] (end-of reg "h2"))))
            (Thread/sleep 100)
            (is (= ["h2"] (:started @places)))
            (is (nil? (registry/resume-result reg "h1")) "and the first waits for nothing"))))
      (finally (reset! registry/late-forward-sink sink)))))

(deftest an-attempt-that-runs-while-its-run-is-resumed-by-hand-is-the-last-one
  (doseq [[id answer successor] [["k1" {:success false} "by-hand"]
                                 ["k2" {:spawned "k2-wg1"} "k2-wg1"]]]
    (testing (str "it answers " answer)
      (swap! places assoc :free 1)
      (hold! (promise))
      (with-registry
        (fn [reg]
          (park-and-fire! reg :held-stub [id])
          (is (deref (:asked @held) 10000 false))
          (is (= [] (registry/supersede! reg (str "run-" id) "by-hand")))
          (is (= [:waking nil] (end-of reg id)) "it may still start its ling")
          (deliver (:answer @held) answer)
          (is (wait-until #(= [:woken successor] (end-of reg id))))
          (Thread/sleep 400)
          (is (= 1 (:tries @held)) "no other attempt after the first pause"))))))

(deftest a-wake-that-gave-up-ends-when-its-run-is-resumed-by-hand
  (swap! places assoc :free 1)
  (hold! (doto (promise) (deliver {:success false})))
  (with-registry
    (fn [reg]
      (park-and-fire! reg :held-stub ["g1"])
      (is (wait-until #(:give-up? (registry/resume-result reg "g1"))))
      (is (= ["g1"] (registry/supersede! reg "run-g1" "by-hand")))
      (is (= [:woken "by-hand"] (end-of reg "g1")))
      (is (= {:ok? false :error "not waking"} (registry/resume! reg "g1"))))))

(deftest a-wake-and-a-resume-by-hand-at-the-same-moment
  (with-registry 600000
    (fn [reg]
      (doseq [id (map #(str "c" %) (range 50))]
        (reset! places {:free 0 :started []})
        (park-and-fire! reg [id])
        (is (wait-until #(waits? reg id)))
        (swap! places assoc :free 1)
        (let [go    (promise)
              wake  (future @go (registry/resume! reg id))
              ended (future @go (registry/supersede! reg (str "run-" id) "by-hand"))]
          (deliver go true)
          @wake
          (is (= (if (seq @ended) [[:woken "by-hand"] []] [[:woken (str id "-wg1")] [id]])
                 [(end-of reg id) (:started @places)])
              "either the wait ended before the wake began, or the wake started its ling"))))))

(deftest a-gate-that-throws-holds-no-wake-back
  (ext/register! :await/wake-gate (fn [_] (throw (ex-info "registry down" {}))))
  (with-registry
    (fn [reg]
      (park-and-fire! reg ["t1"])
      (is (wait-until #(= :woken (:status (registry/lookup reg "t1"))))))))
