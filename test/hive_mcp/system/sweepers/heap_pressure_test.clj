(ns hive-mcp.system.sweepers.heap-pressure-test
  "That the heap-pressure sweep only pays for a Full GC when one is warranted.

   The policy is the whole point of this sweep: `System.gc` is stop-the-world,
   so a sweep that collects too eagerly is worse than no sweep at all. These
   tests therefore pin BOTH directions - that a wasteful heap is collected and
   that a merely large one is left alone - and drive the coordinator's own
   `run-due-sweeps!` for the same reason the async-result tests do: asserting
   registration proves only that a name sits in a map."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.protocols.lifecycle :as lifecycle]
            [hive-mcp.system.registry :as reg]
            [hive-mcp.system.sweep-coordinator :as sc]
            [hive-mcp.system.sweepers.heap-pressure :as sweeper])
  (:import [java.lang.management ManagementFactory]
           [javax.management MBeanAttributeInfo MBeanServer MBeanServerFactory ObjectName]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private run-due-sweeps! @#'sc/run-due-sweeps!)
(def ^:private last-run-at @#'sc/last-run-at)
(def ^:private run-counts @#'sc/run-counts)

(def ^:private sweep-name "system/heap-pressure")

(defn- gb [n] (long (* n 1024 1024 1024)))

(defn- isolate-registry
  "Run `f` with ONLY the sweep under test registered, then restore.

   `run-due-sweeps!` walks the global registry, so without this the test would
   also fire the headless watchdog and the async-result reclaim."
  [f]
  (let [saved (vec (reg/registered-sweeps))]
    (doseq [s saved] (reg/unregister-sweep! (lifecycle/sweep-name s)))
    (reset! last-run-at {})
    (reset! run-counts {})
    (try
      (f)
      (finally
        (doseq [s saved] (reg/unregister-sweep! (lifecycle/sweep-name s)))
        (reset! last-run-at {})
        (reset! run-counts {})
        (doseq [s saved] (reg/register-sweep! s))))))

(defn- isolate-stats
  "Run `f` against fresh sweep stats, then put the counts back.

   `stats` is a defonce atom so that a hot reload keeps the counts; a test that
   swaps it would otherwise leak its counts into the next test."
  [f]
  (let [saved @sweeper/stats]
    (reset! sweeper/stats sweeper/initial-stats)
    (try (f) (finally (reset! sweeper/stats saved)))))

(use-fixtures :each isolate-registry isolate-stats)

(defn- fixed-heap
  "A snapshot-fn returning `committed`/`used` unchanged, for the no-op cases."
  [committed used]
  (fn [] {:committed committed :used used :max (gb 16)}))

(defn- shrinking-heap
  "A snapshot-fn that reports `before` until `collected?` flips, then `after`.

   Stands in for a real Full GC: the sweep's only evidence that collecting
   worked is that the second snapshot committed less than the first."
  [before after collected?]
  (fn [] (if @collected? after before)))

;; ---------------------------------------------------------------- policy

(deftest the-measured-coordinator-heap-is-worth-collecting
  ;; The live shape that motivated this namespace: 8.80 GB committed to hold
  ;; 3.03 GB of live data (pid 3407495, 2026-09-16).
  (is (sweeper/worth-collecting? {:committed 9448928051 :used 3253453619})))

(deftest a-heap-wasting-less-than-the-floor-is-left-alone
  (is (not (sweeper/worth-collecting? {:committed (gb 5) :used (gb 4)}))
      "1 GB of waste does not justify a stop-the-world pause"))

(deftest a-large-heap-that-is-genuinely-full-is-left-alone
  ;; 2 GB of waste clears `min-waste-bytes` on its own. The ratio test is the
  ;; only thing standing between this heap and a pointless Full GC.
  (is (>= (sweeper/reclaimable {:committed (gb 12) :used (gb 10)})
          sweeper/min-waste-bytes)
      "precondition: absolute waste alone would have passed")
  (is (not (sweeper/worth-collecting? {:committed (gb 12) :used (gb 10)}))
      "but collecting a heap that is 83% live would return almost nothing"))

(deftest reclaimable-never-goes-negative
  (is (zero? (sweeper/reclaimable {:committed (gb 1) :used (gb 2)}))
      "used above committed is nonsense, not a negative reclaim")
  (is (zero? (sweeper/reclaimable {}))
      "and a snapshot missing both keys reads as nothing to reclaim"))

;; ---------------------------------------------------------------- sweep!

(deftest a-heap-under-no-pressure-is-not-collected-at-all
  (let [collected? (atom false)
        sweep (sweeper/->HeapPressureSweep (fixed-heap (gb 5) (gb 4))
                                           #(reset! collected? true))
        result (lifecycle/sweep! sweep {})]
    (is (false? @collected?) "System.gc must not be called on a healthy heap")
    (is (= {:swept 0 :errors []} result))))

(deftest a-wasteful-heap-is-collected-and-the-return-reported
  (let [collected? (atom false)
        sweep (sweeper/->HeapPressureSweep
               (shrinking-heap {:committed (gb 9) :used (gb 3)}
                               {:committed (gb 4) :used (gb 3)}
                               collected?)
               #(reset! collected? true))
        result (lifecycle/sweep! sweep {})]
    (is (true? @collected?))
    (is (= 5120 (:swept result)) "5 GB returned, reported in MB")
    (is (= [] (:errors result)))))

(deftest a-collection-that-returns-nothing-is-still-a-clean-sweep
  ;; -XX:+DisableExplicitGC makes System.gc a nop. The sweep logs a warning
  ;; naming it, but must not report a phantom error or a negative reclaim.
  (let [sweep (sweeper/->HeapPressureSweep (fixed-heap (gb 9) (gb 3))
                                           (fn [] nil))
        result (lifecycle/sweep! sweep {})]
    (is (= {:swept 0 :errors []} result))))

(deftest a-throwing-snapshot-is-reported-rather-than-swallowed
  (let [sweep (sweeper/->HeapPressureSweep
               (fn [] (throw (ex-info "no MXBean" {})))
               (fn [] nil))
        {:keys [swept errors]} (lifecycle/sweep! sweep {})]
    (is (zero? swept))
    (is (= 1 (count errors)))
    (is (= sweep-name (:sweep (first errors))))
    (is (re-find #"no MXBean" (:error (first errors)))
        "the message survives, or the report cannot be acted on")))

;; ---------------------------------------------------------------- wiring

(deftest the-coordinator-runs-this-sweep-on-its-own-name-and-interval
  (let [collected? (atom false)]
    (reg/register-sweep!
     (sweeper/->HeapPressureSweep
      (shrinking-heap {:committed (gb 9) :used (gb 3)}
                      {:committed (gb 4) :used (gb 3)}
                      collected?)
      #(reset! collected? true)))
    (testing "one tick fires it"
      (run-due-sweeps!)
      (is (true? @collected?))
      (is (= 1 (get @run-counts sweep-name))))
    (testing "and the interval, not the heartbeat, limits how often"
      (run-due-sweeps!)
      (run-due-sweeps!)
      (is (= 1 (get @run-counts sweep-name))))))

(deftest the-interval-is-slower-than-the-other-sweeps
  ;; Not a style assertion: this interval is also the floor on how often a
  ;; stop-the-world pause can be provoked, so shortening it is a decision
  ;; that has to be made deliberately.
  (is (= 600 (lifecycle/sweep-interval-s (sweeper/->HeapPressureSweep nil nil))))
  (is (> sweeper/sweep-interval-s 300)))

;; ---------------------------------------------------------------- stats
;;
;; The coordinator discards sweep!'s return value, so these counters are the
;; only record of what the sweep did. They are what the MBean below serves.

(deftest stats-start-at-zero-and-carry-the-policy
  (is (= {:checks 0 :collections 0 :noop-collections 0 :errors 0
          :returned-mb-total 0 :last-collection nil
          :interval-s 600 :min-waste-mb 2048 :min-waste-ratio 1.5}
         @sweeper/stats)))

(deftest every-sweep-counts-a-check-and-a-healthy-heap-nothing-else
  (let [sweep (sweeper/->HeapPressureSweep (fixed-heap (gb 5) (gb 4)) (fn [] nil))]
    (lifecycle/sweep! sweep {})
    (lifecycle/sweep! sweep {})
    (is (= 2 (:checks @sweeper/stats)))
    (is (zero? (:collections @sweeper/stats)))
    (is (zero? (:noop-collections @sweeper/stats)))
    (is (nil? (:last-collection @sweeper/stats)))))

(deftest a-collection-is-counted-and-recorded
  (let [collected? (atom false)
        sweep (sweeper/->HeapPressureSweep
               (shrinking-heap {:committed (gb 9) :used (gb 3)}
                               {:committed (gb 4) :used (gb 3)}
                               collected?)
               #(reset! collected? true))
        t0 (System/currentTimeMillis)]
    (lifecycle/sweep! sweep {})
    (let [{:keys [checks collections noop-collections errors returned-mb-total
                  last-collection]} @sweeper/stats]
      (is (= 1 checks))
      (is (= 1 collections))
      (is (zero? noop-collections))
      (is (zero? errors))
      (is (= 5120 returned-mb-total))
      (is (= {:committed-mb-before 9216 :committed-mb-after 4096
              :used-mb-before 3072 :returned-mb 5120}
             (dissoc last-collection :at)))
      (is (<= t0 (:at last-collection) (System/currentTimeMillis))
          "at is the epoch ms the collection was taken"))))

(deftest a-collection-that-returns-nothing-is-a-noop-collection
  ;; -XX:+DisableExplicitGC: System.gc was called and nothing came back. It
  ;; still counts as a collection taken, and as a noop one.
  (let [sweep (sweeper/->HeapPressureSweep (fixed-heap (gb 9) (gb 3)) (fn [] nil))]
    (lifecycle/sweep! sweep {})
    (let [{:keys [checks collections noop-collections returned-mb-total
                  last-collection]} @sweeper/stats]
      (is (= 1 checks))
      (is (= 1 collections))
      (is (= 1 noop-collections))
      (is (zero? returned-mb-total))
      (is (= 0 (:returned-mb last-collection)))
      (is (= 9216 (:committed-mb-before last-collection) (:committed-mb-after last-collection))))))

(deftest a-throwing-sweep-counts-an-error
  (let [sweep (sweeper/->HeapPressureSweep (fn [] (throw (ex-info "boom" {}))) (fn [] nil))]
    (lifecycle/sweep! sweep {})
    (is (= 1 (:checks @sweeper/stats)))
    (is (= 1 (:errors @sweeper/stats)))
    (is (zero? (:collections @sweeper/stats)))))

;; ---------------------------------------------------------------- MBean

(def ^:private register-mbean! @#'sweeper/register-mbean!)

(def ^:private bean-name (ObjectName. "hive-mcp:type=Sweep,name=heap-pressure"))

(defn- fresh-server
  "A private MBeanServer, so a test never touches the platform one's bean."
  ^MBeanServer []
  (MBeanServerFactory/newMBeanServer))

(deftest the-object-name-is-the-one-part-b-queries
  (is (= bean-name sweeper/mbean-name))
  (is (.apply (ObjectName. "*:type=Sweep,*") sweeper/mbean-name)
      "hive-observability queries *:type=Sweep,*"))

(deftest the-bean-answers-the-stats-as-plain-attributes
  (let [server (fresh-server)
        sweep (sweeper/->HeapPressureSweep (fixed-heap (gb 9) (gb 3)) (fn [] nil))]
    (register-mbean! server)
    (testing "before any collection the last-collection attributes are null"
      (is (= 0 (.getAttribute server bean-name "checks")))
      (is (nil? (.getAttribute server bean-name "last-collection-at"))))
    (lifecycle/sweep! sweep {})
    (testing "the bean reads the atom live, not a copy taken at registration"
      (is (= 1 (.getAttribute server bean-name "checks")))
      (is (= 1 (.getAttribute server bean-name "collections")))
      (is (= 1 (.getAttribute server bean-name "noop-collections")))
      (is (= 0 (.getAttribute server bean-name "errors")))
      (is (= 0 (.getAttribute server bean-name "returned-mb-total")))
      (is (= 600 (.getAttribute server bean-name "interval-s")))
      (is (= 2048 (.getAttribute server bean-name "min-waste-mb")))
      (is (= 1.5 (.getAttribute server bean-name "min-waste-ratio")))
      (is (pos? (.getAttribute server bean-name "last-collection-at")))
      (is (= 9216 (.getAttribute server bean-name "last-collection-committed-mb-before")))
      (is (= 9216 (.getAttribute server bean-name "last-collection-committed-mb-after")))
      (is (= 3072 (.getAttribute server bean-name "last-collection-used-mb-before")))
      (is (= 0 (.getAttribute server bean-name "last-collection-returned-mb"))))
    (testing "the attributes are plain JDK types, so any JMX client reads them"
      (let [infos (.getAttributes (.getMBeanInfo server bean-name))
            types (into {} (map (fn [^MBeanAttributeInfo i] [(.getName i) (.getType i)])) infos)]
        (is (= {"checks" "java.lang.Long"
                "collections" "java.lang.Long"
                "noop-collections" "java.lang.Long"
                "errors" "java.lang.Long"
                "returned-mb-total" "java.lang.Long"
                "interval-s" "java.lang.Long"
                "min-waste-mb" "java.lang.Long"
                "min-waste-ratio" "java.lang.Double"
                "last-collection-at" "java.lang.Long"
                "last-collection-committed-mb-before" "java.lang.Long"
                "last-collection-committed-mb-after" "java.lang.Long"
                "last-collection-used-mb-before" "java.lang.Long"
                "last-collection-returned-mb" "java.lang.Long"}
               types))
        (is (every? #(and (.isReadable ^MBeanAttributeInfo %)
                          (not (.isWritable ^MBeanAttributeInfo %)))
                    infos)
            "read-only: nothing outside the sweep may move a counter")
        (is (every? #(instance? (Class/forName (get types %)) (or (.getAttribute server bean-name %) 0))
                    (keys types)))))
    (testing "getAttributes answers several at once"
      (is (= 2 (count (.getAttributes server bean-name (into-array String ["checks" "errors"]))))))))

(deftest registering-twice-leaves-exactly-one-bean
  ;; The ns re-registers at every load; a hot reload must replace the bean,
  ;; not fail on InstanceAlreadyExistsException or leave a stale one.
  (let [server (fresh-server)]
    (register-mbean! server)
    (register-mbean! server)
    (is (= 1 (count (.queryNames server (ObjectName. "*:type=Sweep,*") nil))))
    (is (.isRegistered server bean-name))))

(deftest loading-the-namespace-registers-the-bean-on-the-platform-server
  (is (.isRegistered (ManagementFactory/getPlatformMBeanServer) bean-name)))
