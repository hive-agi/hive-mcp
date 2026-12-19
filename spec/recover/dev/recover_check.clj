(ns recover-check
  "REPL helpers for the OOM-RECOVER spec module: read the generated DomainSpec
   and run what hive-domain derives from it. Nothing here restates a guard, a
   law or a decision; every value comes from the generated spec."
  (:require [hive-domain.check-machine :as check-machine]
            [hive-domain.core :as domain]
            [hive-domain.module :as module]
            [hive-domain.stateful :as stateful]
            [hive-domain.transition :as transition]))

(defn spec
  "The generated DomainSpec, read as data from its emitted file."
  []
  (module/read-spec (module/describe ".")))

(defn checked
  "`hive-domain.core/check` of the generated spec: {:valid? :domain :errors}."
  []
  (domain/check (spec)))

(defn machine-summary
  "Per machine: state-domain size, transitions, invariants, liveness, the
   check-machine violations and its report."
  [domain]
  (into (sorted-map)
        (map (fn [[id m]]
               [id {:states (count (:state-domain m))
                    :transitions (vec (sort (keys (:transitions m))))
                    :invariants (:invariants m)
                    :liveness (:liveness m)}]))
        (:machines domain)))

(defn reachable
  "Breadth-first reachable states of machine `id` from its initial state,
   stepping every transition over its input domain with
   `hive-domain.transition/step` (the same interpreter the runtime uses)."
  [domain id]
  (let [{:keys [initial transitions]} (get-in domain [:machines id])
        moves (for [[_ t] transitions] [t (transition/domain-index t)])]
    (loop [seen #{initial} frontier [initial]]
      (if (empty? frontier)
        seen
        (let [next-states (for [s frontier
                                [t idx] moves
                                input (:input-domain t)
                                :let [n (transition/step t idx s input)]
                                :when (and n (not (contains? seen n)))]
                            n)
              fresh (vec (distinct next-states))]
          (recur (into seen fresh) fresh))))))

(defn invariant-gap
  "States of the invariant domain that are not reachable: the slack between
   the invariant set and the reachable set (step-3 closes it)."
  [domain id]
  (let [r (reachable domain id)]
    {:reachable (count r)
     :invariant-states (count (get-in domain [:machines id :state-domain]))
     :unreachable (count (remove r (get-in domain [:machines id :state-domain])))}))

(defn compiled-machine
  "The compiled machine of `id` (all facets), for the stateful lowering."
  [domain id]
  (get-in (domain/compile-domain domain) [:machines id]))

(defn stateful-machine
  "hive-test.stateful plain Machine derived by hive-domain.stateful/machine."
  [domain id]
  (stateful/machine (compiled-machine domain id)))

(comment
  (def d (:domain (checked)))
  (machine-summary d)
  (check-machine/violations d)
  (check-machine/report d)
  (invariant-gap d :hive.recover.v1/supervisor))
