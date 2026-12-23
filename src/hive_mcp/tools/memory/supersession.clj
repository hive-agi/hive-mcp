(ns hive-mcp.tools.memory.supersession
  "Which search hits a newer entry supersedes, and what is left without them.

   An edge NEW --:supersedes--> OLD hides OLD when NEW is live and visible to
   the caller and the edge is not part of a cycle. The graph and the store are
   reached through the functions the caller hands in; nothing here does IO."
  (:require [clojure.string :as str]
            [hive-mcp.dns.result :refer [rescue]]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def NewerIds
  "{old-id #{new-id ..}}: the entries that directly supersede each old one."
  [:map-of :string [:set :string]])

(def Report
  "What a search answers about superseded entries.
     :filtered     they were left out, :left-out of them while filling the limit
     :included     the caller asked for them
     :unavailable  the graph or the store did not answer; nothing was left out"
  [:map {:closed true}
   [:status [:enum :filtered :included :unavailable]]
   [:left-out {:optional true} nat-int?]
   [:cycles {:optional true} [:vector [:vector :string]]]
   [:warnings {:optional true} [:vector :string]]])

(defn newer-closure
  "Every supersedes edge above IDS, as NewerIds. NEWER-OF answers the direct
   ones for a set of ids and is called once per level of the longest chain. An
   id is asked once, so a cycle ends."
  [newer-of ids]
  (loop [frontier (set ids) asked #{} graph {}]
    (if (empty? frontier)
      graph
      (let [found (newer-of frontier)
            asked (into asked frontier)]
        (recur (into #{} (comp cat (remove asked)) (vals found))
               asked
               (merge graph found))))))

(defn- above
  "Ids reached from ID by going to newer entries; ID itself only on a cycle."
  [graph id]
  (loop [todo (get graph id #{}) seen #{}]
    (if-let [n (first todo)]
      (let [seen (conj seen n)]
        (recur (into (disj todo n) (remove seen) (get graph n)) seen))
      seen)))

(defn superseding
  "The edges of GRAPH that can hide one of IDS, as {:newer NewerIds}, and the
   :cycles IDS are part of, each a sorted vector of ids. An edge between two
   members of one cycle is in :cycles, never in :newer."
  [graph ids]
  (reduce (fn [acc id]
            (let [up     (above graph id)
                  cycle? (contains? up id)
                  ring   (if cycle?
                           (into #{} (filter #(contains? (above graph %) id)) up)
                           #{})
                  newer  (into #{} (remove ring) (get graph id))]
              (cond-> acc
                cycle?      (update :cycles conj (vec (sort ring)))
                (seq newer) (assoc-in [:newer id] newer))))
          {:newer {} :cycles (sorted-set)}
          (filter #(contains? graph %) (distinct ids))))

(defn expired?
  "True when ENTRY has an :expires that is not after NOW. A value that cannot
   be read counts as expired: it does not confirm a live entry."
  [entry now]
  (let [expires (str (:expires entry))]
    (and (not (str/blank? expires))
         (let [^java.time.Instant at
               (rescue nil (.toInstant (java.time.ZonedDateTime/parse expires)))]
           (not (and at (.isAfter at ^java.time.Instant now)))))))

(defn judge
  "Which of :ids are superseded, as {:hidden #{id} :cycles [[id ..]]
   :unconfirmed? bool}.

     :newer-of     fn of a set of ids -> NewerIds, one graph read
     :known        entries the store already answered for this caller
     :fetch        fn of ids -> {:entries [..] :incomplete? bool}, one store
                   read; called only for newer entries that are not in :known
     :project-ids  the projects the caller sees, nil for all
     :now          java.time.Instant

   A newer entry that is absent, expired or outside :project-ids hides nothing.
   :unconfirmed? says the store could not answer for all of them."
  [{:keys [ids newer-of known fetch project-ids now]}]
  (let [{:keys [newer cycles]} (superseding (newer-closure newer-of ids) ids)
        wanted    (into #{} cat (vals newer))
        known     (filterv #(contains? wanted (:id %)) known)
        missing   (vec (reduce disj wanted (map :id known)))
        {:keys [entries incomplete?]} (when (seq missing) (fetch missing))
        visible?  (if (nil? project-ids)
                    (constantly true)
                    (comp (set project-ids) :project-id))
        live      (into #{}
                        (comp (remove #(expired? % now)) (map :id))
                        (concat known (filter visible? entries)))]
    {:hidden       (into #{} (keep (fn [[old news]] (when (some live news) old))) newer)
     :cycles       (vec cycles)
     :unconfirmed? (boolean incomplete?)}))

(defn fill
  "The first LIMIT hits of RANKED whose id is not in HIDDEN, as {:kept [hit ..]
   :left-out n}, n counting the hidden ones passed over on the way."
  [ranked hidden limit]
  (reduce (fn [acc hit]
            (cond
              (>= (count (:kept acc)) limit) (reduced acc)
              (contains? hidden (:id hit))   (update acc :left-out inc)
              :else                          (update acc :kept conj hit)))
          {:kept [] :left-out 0}
          ranked))

(def ^:private Now
  [:fn {:gen/elements [(java.time.Instant/parse "2026-12-23T00:00:00Z")]}
   #(instance? java.time.Instant %)])

(def ^:private NewerOf
  [:fn {:gen/elements [(constantly {})]} ifn?])

(def ^:private Hit
  [:map [:id :string]])

(m/=> newer-closure [:=> [:cat NewerOf [:or [:sequential :string] [:set :string]]] NewerIds])
(m/=> superseding [:=> [:cat NewerIds [:sequential :string]]
                   [:map [:newer NewerIds] [:cycles [:set [:vector :string]]]]])
(m/=> expired? [:=> [:cat [:map [:expires {:optional true} [:maybe :string]]] Now] :boolean])
(m/=> judge [:=> [:cat [:map
                        [:ids [:sequential :string]]
                        [:newer-of NewerOf]
                        [:known {:optional true} [:maybe [:sequential :map]]]
                        [:fetch NewerOf]
                        [:project-ids {:optional true} [:maybe [:sequential :string]]]
                        [:now Now]]]
             [:map
              [:hidden [:set :string]]
              [:cycles [:vector [:vector :string]]]
              [:unconfirmed? :boolean]]])
(m/=> fill [:=> [:cat [:sequential Hit] [:set :string] nat-int?]
            [:map [:kept [:vector Hit]] [:left-out nat-int?]]])
