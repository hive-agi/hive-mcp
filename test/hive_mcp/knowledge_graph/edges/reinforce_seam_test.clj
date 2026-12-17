(ns hive-mcp.knowledge-graph.edges.reinforce-seam-test
  "Test that the :kg.edges/reinforce extension seam fires on every
   reinforcement and not on novel edges."
  (:require [clojure.test :refer [deftest is]]
            [hive-mcp.knowledge-graph.edges.m14-support :as m14]
            [hive-mcp.knowledge-graph.edges.promotion :as promotion]
            [hive-mcp.knowledge-graph.edges.queries :as queries]
            [hive-mcp.extensions.registry :as ext]))

(defn count-reinforce-calls
  "Return a vector (registered-fn, seen-calls-atom) that tracks every
   invocation of the seam."
  []
  (let [calls (atom [])]
    [(fn [& args]
       (swap! calls conj args)
       nil)
     calls]))

(deftest reinforce-seam-fires-once-per-reinforcement
  (m14/in-fresh-store
   (fn []
     (let [[handler calls] (count-reinforce-calls)]
       (ext/register! :kg.edges/reinforce handler)
       (try
         ;; Create a pair, record-co-access! once -> should create edge (0.3)
         (promotion/record-co-access! ["a" "b"] {:scope "test"})
         (is (zero? (count @calls))
             "No reinforce call on a new edge")

         ;; Second call -> reinforce existing edge (0.3 -> 0.4)
         (promotion/record-co-access! ["a" "b"] {:scope "test"})
         (is (= 1 (count @calls))
             "One reinforce call on first reinforcement")

         ;; Third call -> reinforce again (0.4 -> 0.5)
         (promotion/record-co-access! ["a" "b"] {:scope "test"})
         (is (= 2 (count @calls))
             "Second reinforce call on second reinforcement")

         ;; Check the payload shape
         (let [payload (ffirst @calls)]
           (is (map? payload) "Payload is a map")
           (is (contains? payload :edge-id) "Payload has :edge-id")
           (is (contains? payload :from) "Payload has :from")
           (is (contains? payload :to) "Payload has :to")
           (is (contains? payload :relation) "Payload has :relation")
           (is (= :co-accessed (:relation payload)) "Relation is :co-accessed")
           (is (contains? payload :confidence) "Payload has :confidence")
           (is (contains? payload :previous-confidence) "Payload has :previous-confidence")
           (is (contains? payload :scope) "Payload has :scope")
           (is (= "test" (:scope payload)) "Scope is preserved"))
         (finally
           (ext/deregister! :kg.edges/reinforce)))))))

(deftest reinforce-seam-payload-confidence-increases
  (m14/in-fresh-store
   (fn []
     (let [[handler calls] (count-reinforce-calls)]
       (ext/register! :kg.edges/reinforce handler)
       (try
         ;; First create then reinforce
         (promotion/record-co-access! ["a" "b"] {:scope "test"})
         (promotion/record-co-access! ["a" "b"] {:scope "test"})
         (let [first-payload (ffirst @calls)]

           ;; previous-confidence is the original 0.3, confidence is 0.4
           (is (= 0.3 (:previous-confidence first-payload))
               "previous-confidence is the old value")
           (is (= 0.4 (:confidence first-payload))
               "confidence is the incremented value")

           ;; Second reinforce
           (promotion/record-co-access! ["a" "b"] {:scope "test"})
           (let [second-payload (first (nth @calls 1))]
             (is (= 0.4 (:previous-confidence second-payload))
                 "previous-confidence is the previous value on second reinforce")
             (is (= 0.5 (:confidence second-payload))
                 "confidence increments again")))
         (finally
           (ext/deregister! :kg.edges/reinforce)))))))

(deftest a-failing-extension-does-not-fail-the-co-access-write
  (m14/in-fresh-store
   (fn []
     (ext/register! :kg.edges/reinforce
                    (fn [_] (throw (ex-info "extension failure" {}))))
     (try
       (promotion/record-co-access! ["a" "b"] {:scope "test"})
       (is (= 1 (promotion/record-co-access! ["a" "b"] {:scope "test"}))
           "The reinforcement is still counted")
       (is (= 0.4 (:kg-edge/confidence
                   (first (queries/get-edges-by-relation :co-accessed))))
           "The edge keeps its reinforced confidence")
       (finally
         (ext/deregister! :kg.edges/reinforce))))))

(deftest reinforce-seam-noop-when-no-handler-registered
  ;; Default behaviour UNCHANGED: normal operation without a handler
  (m14/in-fresh-store
   (fn []
     (let [result (promotion/record-co-access! ["a" "b"] {:scope "test"})]
       ;; First call: creates a new edge (n=1)
       (is (= 1 result) "First call creates 1 edge"))

     ;; Second call: reinforces
     (let [result (promotion/record-co-access! ["a" "b"] {:scope "test"})]
       (is (= 1 result) "Second call reinforces 1 edge"))

     ;; Read back: we should have one :co-accessed edge
     (let [edges (queries/get-edges-by-relation :co-accessed)]
       (is (= 1 (count edges)) "One co-access edge exists without handler")))))