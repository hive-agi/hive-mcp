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
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn evidence-writers
  "The content's record {evidence-tag writer}, string keys."
  [content]
  (let [rec (kt/content-val content :evidence-by nil)]
    (if (map? rec)
      (into {} (map (fn [[k v]] [(if (keyword? k) (subs (str k) 1) (str k)) (some-> v str)])) rec)
      {})))

(defn attested
  "Split tag `facts` (each carrying its :tag) of a card with `content` into
   {:facts [counted] :self-attested [tag ...]}: a fact counts when a writer is
   on record for its tag and that writer is not the claimant."
  [facts content]
  (let [writers (evidence-writers content)
        holder  (some-> (claim/claim-of content) :owner claim/owner-key)
        counts? (fn [{:keys [tag]}]
                  (let [w (get writers tag)]
                    (boolean (and w (not= holder (claim/owner-key w))))))
        {ok true self false} (group-by counts? facts)]
    {:facts (vec ok) :self-attested (vec (distinct (map :tag self)))}))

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
(m/=> attested [:=> [:cat [:sequential :map] [:maybe :map]]
                [:map [:facts [:vector :map]] [:self-attested [:vector :string]]]])
(m/=> record-writer [:=> [:cat [:maybe :map] [:maybe [:sequential :string]] [:maybe [:sequential :string]] :any ifn?]
                     [:maybe :map]])
