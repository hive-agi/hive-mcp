(ns hive-mcp.await.forward
  "Forward an `agent dispatch` sent to a parked ling's old id to its successor.

   A ling that parks (a 429 park, `swarm await`) leaves the swarm; when its
   awaiter wakes it is resumed under a NEW id (hive-mcp.await.lineage). A
   dispatch addressed to the old id in between used to fail as `Agent not
   found`, or, sent just before the park, was lost. Now, while the awaiter of
   a parked ling is live:

     :record    the awaiter is :armed (or :waking, its resume running): the
                dispatch is kept on the awaiter (:forwarded, persisted) and
                the wake prompt hands it to the successor;
     :redirect  the awaiter already woke and recorded its :successor: the
                dispatch is delivered to that ling live;
     :full      the awaiter holds `domain/max-forwarded` entries already.

   `route` is pure over the awaiters; `forward!` executes it against a
   registry. Dispatches that arrive after the resume prompt was built are
   re-delivered to the successor through `late-deliver!`, installed as the
   registry's late-forward-sink when this namespace loads."
  (:require [hive-dsl.result :as r]
            [hive-mcp.await.domain :as domain]
            [hive-mcp.await.ports :as ports]
            [hive-mcp.await.registry :as registry]
            [hive-mcp.transport.delivery :as delivery]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- owned-by
  "The run-owner awaiters of `awaiters` (owner kind in
   `ports/deferred-owner-kinds`) whose owner is the ling `id`, newest first.
   Pure."
  [awaiters id]
  (->> awaiters
       (filter #(and (contains? ports/deferred-owner-kinds (get-in % [:owner :kind]))
                     (= (str id) (some-> (get-in % [:owner :ling-id]) str))))
       (sort-by (juxt #(or (:created %) 0) :id))
       reverse))

(defn route
  "What to do with a dispatch to ling `id` given `awaiters`: nil (not a
   parked ling: deliver normally), {:op :record :awaiter-id a}, {:op :full
   :awaiter-id a} or {:op :redirect :to successor :awaiter-id a}. A :pending
   awaiter means the ling is still running, so it routes nothing. Pure."
  [awaiters id]
  (let [mine (owned-by awaiters id)]
    (if-let [live (first (filter #(contains? #{:armed :waking} (:status %)) mine))]
      {:op (if (domain/can-forward? live) :record :full) :awaiter-id (:id live)}
      (when-let [woken (first (filter #(and (= :woken (:status %)) (seq (:successor %))) mine))]
        ;; resumed by hand under its own name: the ling itself is live again
        (when-not (= (str id) (:successor woken))
          {:op :redirect :to (:successor woken) :awaiter-id (:id woken)})))))

(m/=> route [:=> [:cat [:sequential :map] :any]
             [:maybe [:map [:op [:enum :record :full :redirect]]
                      [:awaiter-id :string] [:to {:optional true} :string]]]])

(defn- entry
  "The domain/Forwarded for dispatch `params` at `now`. Pure."
  [{:keys [prompt files priority]} now]
  (cond-> {:prompt (str prompt) :at (long now)}
    (seq files)      (assoc :files (vec files))
    (some? priority) (assoc :priority (name priority))))

(defn forward!
  "Route the dispatch `params` ({:agent_id :prompt :files :priority}) for a
   parked ling and execute it against registry `reg`. Answers nil when the
   target is not a parked ling (the caller delivers normally), else a map
   {:op :recorded | :full | :redirect, :awaiter-id, :to?}. A :redirect carries
   the successor; the caller delivers to it. Never throws."
  [reg {:keys [agent_id] :as params}]
  (try
    (when-let [{:keys [op awaiter-id to]} (route (registry/awaiters reg) agent_id)]
      (case op
        :redirect {:op :redirect :awaiter-id awaiter-id :to to}
        :full     {:op :full :awaiter-id awaiter-id}
        :record   (if (registry/record-forward! reg awaiter-id (entry params (System/currentTimeMillis)))
                    {:op :recorded :awaiter-id awaiter-id}
                    ;; the awaiter left :armed/:waking between route and record
                    (forward! reg params))))
    (catch Throwable t
      (log/warn t "await: forwarding a dispatch failed" {:agent_id agent_id})
      nil)))

(m/=> forward! [:=> [:cat :map :map]
                [:maybe [:map [:op [:enum :recorded :full :redirect]] [:awaiter-id :string]]]])

(defn late-deliver!
  "Deliver `entries` (domain/Forwarded) to the live successor ling
   `successor`, one dispatch each, through the :delivery chain. Used for the
   dispatches that arrived while the wake was in flight. Answers the number
   delivered."
  [successor entries]
  (count
   (filter true?
           (for [{:keys [prompt]} entries]
             (let [res (delivery/deliver! {:to successor :message prompt
                                           :params {:agent_id successor :prompt prompt}})]
               (when-not (r/ok? res)
                 (log/warn "await: a forwarded dispatch could not reach the successor"
                           {:successor successor :error (:error res)}))
               (r/ok? res))))))

(m/=> late-deliver! [:=> [:cat :string [:sequential :map]] :int])

(reset! registry/late-forward-sink late-deliver!)
