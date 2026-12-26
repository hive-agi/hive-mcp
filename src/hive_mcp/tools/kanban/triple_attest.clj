(ns hive-mcp.tools.kanban.triple-attest
  "Who wrote a card's evidence tags (review nit N2 of card 20261210141039-6b6414ec).

   A card's content keeps `:evidence-by` {evidence-tag writer}. An update
   that adds an evidence tag records its writer in the same commit; one that
   removes the tag drops the record. A tag fact counts as evidence only when
   a writer is on record for it and that writer is not the card's claimant:
   a claimant cannot attest its own work. Evidence memories (`check:C sha:S`,
   the run spine) are judged in hive-mcp.tools.kanban.triple and need no
   writer."
  (:require [clojure.string :as str]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.transitions :as kt]
            [malli.core :as m]
            [hive-mcp.resilience.swallow :as swallow]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn evidence-writers
  "The content's record {evidence-tag writer}, string keys."
  [content]
  (let [rec (kt/content-val content :evidence-by nil)]
    (if (map? rec)
      (into {} (map (fn [[k v]] [(if (keyword? k) (subs (str k) 1) (str k)) (some-> v str)])) rec)
      {})))

(defn slave-row
  "The swarm registry row of `id` (the lineage read), or nil. Never throws.
   A test seam: with-redefs it to answer a lineage without a live registry."
  [id]
  (when-not (str/blank? (str id))
    (swallow/attempt
     (when-let [f (requiring-resolve 'hive-mcp.swarm.datascript.queries/get-slave)]
       (f id)))))

(defn- ok-id [x] (some-> x str str/trim not-empty))

(defn lineage?
  "Is `writer` the claimant's lineage: the holder itself, a ling the holder
   spawned for the card, a ling spawned on `task-id`, or the holder's own
   parent (the coordinator that spawned a ling which came to hold the card)?
   Read through the swarm registry (`slave-row`), never the caller's say-so."
  [writer holder task-id]
  (let [w (claim/owner-key writer) h (claim/owner-key holder)]
    (boolean
     (or (and w h (= w h))
         (when (and w h)
           (let [ws (slave-row writer) hs (slave-row holder)]
             (or (and ws (or (= h (claim/owner-key (:slave/parent ws)))
                             (= h (claim/owner-key (:slave/spawned-by ws)))
                             (= (str task-id) (str (:slave/kanban-task-id ws)))))
                 (and hs (or (= w (claim/owner-key (:slave/parent hs)))
                             (= w (claim/owner-key (:slave/spawned-by hs))))))))))))

(defn attested
  "Split tag `facts` (each carrying its :tag) of a card with `content` into
   {:facts [counted] :self-attested [tag ...]}: a fact counts when a writer is
   on record for its tag and that writer is not the claimant nor its lineage
   (`lineage?`). `task-id` lets a ling spawned on the card count as lineage."
  ([facts content] (attested facts content nil))
  ([facts content task-id]
   (let [writers (evidence-writers content)
         holder  (some-> (claim/claim-of content) :owner)
         counts? (fn [{:keys [tag]}]
                   (let [w (get writers tag)]
                     (boolean (and w (ok-id w)
                                   (not (lineage? w holder task-id))))))
         {yes true no false} (group-by counts? facts)]
     {:facts (vec yes) :self-attested (vec (distinct (map :tag no)))})))

(defn record-writer
  "`content` with `writer` on record for every tag of `added` that
   `evidence-tag?` accepts, and the record of every such tag of `removed`
   dropped. Unchanged when nothing moves."
  [content added removed writer evidence-tag?]
  (let [rec  (evidence-writers content)
        rec' (cond-> (apply dissoc rec (filter evidence-tag? removed))
               (not (str/blank? (str writer)))
               (into (map (fn [t] [t (str writer)])) (filter evidence-tag? added)))]
    (if (= rec rec')
      content
      (-> content (dissoc "evidence-by") (assoc :evidence-by rec')))))

(m/=> evidence-writers [:=> [:cat [:maybe :map]] [:map-of :string [:maybe :string]]])
(m/=> attested [:function
                [:=> [:cat [:sequential :map] [:maybe :map]]
                 [:map [:facts [:vector :map]] [:self-attested [:vector :string]]]]
                [:=> [:cat [:sequential :map] [:maybe :map] :any]
                 [:map [:facts [:vector :map]] [:self-attested [:vector :string]]]]])
(m/=> slave-row [:=> [:cat :any] [:maybe :map]])
(m/=> lineage? [:=> [:cat :any :any :any] :boolean])
(m/=> record-writer [:=> [:cat [:maybe :map] [:maybe [:sequential :string]] [:maybe [:sequential :string]] :any ifn?]
                     [:maybe :map]])
