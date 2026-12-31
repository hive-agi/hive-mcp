(ns hive-mcp.await.by-hand
  "Wake bounded context: what a resume by hand does to the awaiters of the run it
   resumes, so that the run gets one successor, whoever starts it.

   The run is reserved before the ling is spawned: while :by-hand is on an
   awaiter, no attempt of its wake starts. The reservation ends with the wait
   (`supersede`), when the ling started, or alone (`unreserve`), when it did not.
   An attempt that runs already refuses the reservation.

   Pure over the state map of hive-mcp.await.registry: {:awaiters {id awaiter}
   :in-flight {id true} ...}. The registry executes and persists."
  (:require [hive-mcp.await.domain :as domain]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def State
  "The part of the registry's state map that is read here."
  [:map
   [:awaiters [:map-of :string domain/Awaiter]]
   [:in-flight {:optional true} [:maybe [:map-of :string :any]]]])

(defn- continues?
  "Can awaiter `a` still start a successor of the parked run `run-id`?"
  [a run-id]
  (and (contains? #{:armed :waking} (:status a))
       (= run-id (some-> (get-in a [:owner :run-id]) str))))

(defn waiting-for
  "The awaiters in `st` that can still start a successor of the run `run-id`."
  [st run-id]
  (filterv #(continues? % run-id) (vals (:awaiters st))))

(m/=> waiting-for [:=> [:cat State :string] [:vector domain/Awaiter]])

(defn refusal
  "Why the run `run-id` cannot be resumed by hand right now, or nil."
  [st run-id]
  (some (fn [{:keys [id by-hand]}]
          (cond
            (contains? (:in-flight st) id)
            (str "The wake of awaiter " id " starts a successor of run " run-id " right now."
                 " Look at `swarm await list`: resume the run by hand only when that attempt failed.")

            by-hand
            (str "Run " run-id " is being resumed by hand already, as "
                 (or (:ling by-hand) "a ling with no name yet") " (awaiter " id ").")))
        (waiting-for st run-id)))

(m/=> refusal [:=> [:cat State :string] [:maybe :string]])

(defn- on-each
  "`st` with `(f st id)` applied for every awaiter of the run `run-id`."
  [st run-id f]
  (reduce f st (map :id (waiting-for st run-id))))

(defn reserve
  "`st` with the run `run-id` reserved for the ling `ling` (nil: a name not known
   yet); `st` itself when `refusal` says why not."
  [st run-id ling]
  (if (refusal st run-id)
    st
    (on-each st run-id #(assoc-in %1 [:awaiters %2 :by-hand] {:ling (not-empty ling)}))))

(m/=> reserve [:=> [:cat State :string [:maybe :string]] State])

(defn unreserve
  "`st` with the run `run-id` given back to its awaiters."
  [st run-id]
  (on-each st run-id #(update-in %1 [:awaiters %2] dissoc :by-hand)))

(m/=> unreserve [:=> [:cat State :string] State])

(defn supersede
  "`st` after somebody resumed the run `run-id` by hand as the ling `successor`:
   its awaiters are woken by that ling. One whose attempt is in flight keeps its
   status and notes the ling, for the case that the attempt fails."
  [st run-id successor]
  (on-each st run-id
           (fn [st id]
             (if (contains? (:in-flight st) id)
               (assoc-in st [:awaiters id :by-hand] {:ling successor})
               (-> (update-in st [:awaiters id] domain/mark-woken successor)
                   (update :resumers dissoc id)
                   (update :resumes dissoc id))))))

(m/=> supersede [:=> [:cat State :string :string] State])

(defn after-restart
  "The awaiter `a` as a host that starts again takes it over: woken by the ling
   that was resuming its run by hand when the host stopped, else unchanged."
  ;; Whether that ling came to run is unknown. A second successor would be worse
  ;; than a run that somebody has to resume once more.
  [{:keys [by-hand] :as a}]
  (cond-> a
    (and by-hand (domain/live? a)) (domain/mark-woken (:ling by-hand))))

(m/=> after-restart [:=> [:cat domain/Awaiter] domain/Awaiter])
