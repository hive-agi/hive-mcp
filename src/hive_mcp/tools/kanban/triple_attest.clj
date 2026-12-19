(ns hive-mcp.tools.kanban.triple-attest
  "Who wrote a card's evidence tags (review nit N2 of card 20261210141039-6b6414ec).

   A card's content keeps `:evidence-by` {evidence-tag writer-record}. An
   update that adds an evidence tag records its writer in the same commit;
   one that removes the tag drops the record. A tag fact counts as evidence
   only when a writer is on record for it and that writer is not the card's
   claimant nor its lineage: a claimant cannot attest its own work.

   The writer's lineage (writer, parent, spawned-by, kanban-task-id) is read
   from the swarm registry AT WRITE TIME (`writer-record`) and stored in the
   record, so the done move is judged on the recorded lineage (`lineage?`),
   never on the live registry, which no longer holds a finished ling. A
   spawned writer with no registry row at write time is recorded
   `:unattributable? true` and counts for nothing. A legacy string value in
   `:evidence-by` names the writer only.

   Evidence memories (`check:C sha:S`, the run spine) are judged in
   hive-mcp.tools.kanban.triple and are NOT attested by writer."
  (:require [clojure.string :as str]
            [hive-mcp.channel.audience :as audience]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.transitions :as kt]
            [malli.core :as m]
            [hive-mcp.resilience.swallow :as swallow]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn evidence-writers
  "The content's record {evidence-tag writer-record}, string keys. A
   writer-record is a map (see `writer-record`) or a legacy writer string."
  [content]
  (let [rec (kt/content-val content :evidence-by nil)]
    (if (map? rec)
      (into {} (map (fn [[k v]] [(if (keyword? k) (subs (str k) 1) (str k)) v])) rec)
      {})))

(defn caller-of
  "The caller an event speaks as, for the writer identity: the request's
   VERIFIED caller id (`current-verified-caller-id`), else its
   request-context caller id (`current-caller-id`), else the payload's
   `:_caller_id` param, resolved through `session-agent-id` then
   `claim/owner-key`. A `_caller_id` param is an asserted tool argument and
   never beats a verified or context caller. nil when no caller is known."
  [payload]
  (let [present  (fn [s] (when-not (str/blank? (str s)) (str s)))
        verified (swallow/attempt
                  ((requiring-resolve 'hive-mcp.context.request/current-verified-caller-id)))
        cur      (swallow/attempt
                  ((requiring-resolve 'hive-mcp.context.request/current-caller-id)))
        ses      (requiring-resolve 'hive-mcp.context.request/session-agent-id)
        keyf     (requiring-resolve 'hive-mcp.tools.kanban.claim/owner-key)
        caller   (or (present verified)
                     (present cur)
                     (present (:_caller_id payload)))]
    (when caller
      (present (keyf (ses nil caller))))))

(defn slave-row
  "The swarm registry row of `id` (the lineage read), or nil. Never throws.
   A test seam: with-redefs it to answer a lineage without a live registry."
  [id]
  (when-not (str/blank? (str id))
    (swallow/attempt
     (when-let [f (requiring-resolve 'hive-mcp.swarm.datascript.queries/get-slave)]
       (f id)))))

(defn- ok-id [x] (some-> x str str/trim not-empty))

(defn- row-lineage?
  "Is registry row `row` the lineage of holder `h` (owner-key'd) for card
   `task-id`? A nil card id never matches."
  [row h task-id]
  (let [t (ok-id task-id) rt (ok-id (:slave/kanban-task-id row))]
    (boolean
     (and (map? row) h
          (or (= h (claim/owner-key (:slave/parent row)))
              (= h (claim/owner-key (:slave/spawned-by row)))
              (and t rt (= t rt)))))))

(defn writer-record
  "The writer-record stored in `:evidence-by` for writer `writer` (already
   owner-key'd): the swarm registry read NOW, at write time. A map with
   :writer and whichever of :parent, :spawned-by, :kanban-task-id the row
   holds; {:writer w :coordinator? true} for a coordinator lane;
   {:writer w :unattributable? true} for any other writer with no registry
   row now (a ling whose row is gone cannot prove lineage: no evidence);
   nil when blank."
  [writer]
  (let [w (ok-id writer)]
    (when w
      (if (audience/coordinator-reader? w)
        {:writer w :coordinator? true}
        (let [row (slave-row w)]
          (if (map? row)
            (cond-> {:writer w}
              (ok-id (:slave/parent row))         (assoc :parent (claim/owner-key (:slave/parent row)))
              (ok-id (:slave/spawned-by row))     (assoc :spawned-by (claim/owner-key (:slave/spawned-by row)))
              (ok-id (:slave/kanban-task-id row)) (assoc :kanban-task-id (str (:slave/kanban-task-id row))))
            {:writer w :unattributable? true}))))))

(defn- record-for
  "The writer-record of `writer` in `content`, with :holder-ancestor? true
   when `writer` is the parent or spawner of the card's claim holder (the
   coordinator that spawned a ling which came to hold the card). Read now."
  [content writer]
  (when-let [rec (writer-record writer)]
    (let [h   (some-> (claim/claim-of (kt/entry-content content)) :owner)
          hs  (when h (slave-row h))
          w   (claim/owner-key writer)]
      (if (and hs w
               (or (= w (claim/owner-key (:slave/parent hs)))
                   (= w (claim/owner-key (:slave/spawned-by hs)))))
        (assoc rec :holder-ancestor? true)
        rec))))

(defn- rec-of
  "A writer-record map or a legacy writer string as a record map, or nil."
  [x]
  (cond (map? x) x
        (ok-id x) {:writer (some-> x str)}
        :else nil))

(defn lineage?
  "Is writer-record `rec` (a record map or a legacy writer string) the
   claimant's lineage: the holder itself, a ling the holder spawned for the
   card, a ling spawned on `task-id` (both non-blank and equal), the
   holder's own parent (the coordinator that spawned a ling which came to
   hold the card), or the holder's own parent? Judged on `rec` ALONE,
   recorded at write time; no live registry read."
  [rec holder task-id]
  (let [r (rec-of rec)
        h (claim/owner-key holder)
        t (ok-id task-id)
        rt (ok-id (:kanban-task-id r))]
    (boolean
     (and r h
          (or (= h (claim/owner-key (:writer r)))
              (:holder-ancestor? r)
              (= h (claim/owner-key (:parent r)))
              (= h (claim/owner-key (:spawned-by r)))
              (and t rt (= t rt)))))))

(defn live-lineage?
  "Is `writer`, acting NOW at write time, the claim holder or its lineage?
   Reads the live swarm registry (`slave-row`). Used by the write-time
   weaken guard; judge-time tag attestation uses `lineage?` over the
   recorded record."
  [writer holder task-id]
  (let [w (claim/owner-key writer) h (claim/owner-key holder)]
    (boolean
     (and w h
          (or (= w h)
              (row-lineage? (slave-row writer) h task-id))))))

(defn attested
  "Split tag `facts` (each carrying its :tag) of a card with `content` into
   {:facts [counted] :self-attested [tag ...]}: a fact counts when a writer
   is on record for its tag, the record is not `:unattributable?`, and the
   writer is not the claimant nor its lineage (`lineage?`, judged on the
   recorded lineage). `task-id` lets a ling spawned on the card count as
   lineage."
  ([facts content] (attested facts content nil))
  ([facts content task-id]
   (let [writers (evidence-writers content)
         holder  (some-> (claim/claim-of content) :owner)
         counts? (fn [{:keys [tag]}]
                   (let [r (rec-of (get writers tag))]
                     (boolean (and r (ok-id (:writer r))
                                   (not (:unattributable? r))
                                   (not (lineage? r holder task-id))))))
         {yes true no false} (group-by counts? facts)]
     {:facts (vec yes) :self-attested (vec (distinct (map :tag no)))})))

(defn record-writer
  "`content` with the writer-record of `writer` (`record-for`, read NOW at
   write time) on record for every tag of `added` that `evidence-tag?`
   accepts, and the record of every such tag of `removed` dropped. A blank
   writer adds no record. Unchanged when nothing moves."
  [content added removed writer evidence-tag?]
  (let [rec  (evidence-writers content)
        rec' (cond-> (apply dissoc rec (filter evidence-tag? removed))
               (not (str/blank? (str writer)))
               (into (map (fn [t] [t (record-for content writer)])) (filter evidence-tag? added)))]
    (if (= rec rec')
      content
      (-> content (dissoc "evidence-by") (assoc :evidence-by rec')))))

(m/=> evidence-writers [:=> [:cat [:maybe :map]] [:map-of :string :any]])
(m/=> attested [:function
                [:=> [:cat [:sequential :map] [:maybe :map]]
                 [:map [:facts [:vector :map]] [:self-attested [:vector :string]]]]
                [:=> [:cat [:sequential :map] [:maybe :map] :any]
                 [:map [:facts [:vector :map]] [:self-attested [:vector :string]]]]])
(m/=> slave-row [:=> [:cat :any] [:maybe :map]])
(m/=> caller-of [:=> [:cat :any] [:maybe :string]])
(m/=> writer-record [:=> [:cat :any] [:maybe :map]])
(m/=> lineage? [:=> [:cat :any :any :any] :boolean])
(m/=> live-lineage? [:=> [:cat :any :any :any] :boolean])
(m/=> record-writer [:=> [:cat [:maybe :map] [:maybe [:sequential :string]] [:maybe [:sequential :string]] :any ifn?]
                     [:maybe :map]])
