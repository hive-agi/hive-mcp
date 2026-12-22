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
   writer without verified identity and attributable lineage counts for
   nothing. A legacy string or pre-verification writer map in `:evidence-by`
   is not proof. Evidence memories use a separate server-issued record."
  (:require [clojure.string :as str]
            [hive-mcp.context.request :as request]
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
  "Who the event speaks as for claim comparison: verified caller, then
   request context, then legacy asserted caller. This fallback is NOT proof
   of authorship; `writer-record` requires a verified request identity."
  [payload]
  (some (fn [id] (some-> id str str/trim not-empty claim/owner-key))
        [(request/current-verified-caller-id)
         (request/current-caller-id)
         (:_caller_id payload)]))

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
  "Snapshot the verified caller's lineage at write time. Only a server-set
   :session-role on the verified identity can designate a coordinator. The
   identity's :claimant field is a routing classification, not a role. No
   current adapter supplies :session-role; coordinator writes without a
   registry row therefore remain unattributable."
  [writer]
  (let [id (request/current-verified-caller-id)
        w  (claim/owner-key writer)]
    (when w
      (if (and id (= w (claim/owner-key id)))
        (let [{:keys [session-role claims]} (request/current-identity)]
          (if (= :coordinator session-role)
            {:writer w :verified? true :coordinator? true}
            (if-let [row (slave-row (or (:agent-id claims) id))]
              (cond-> {:writer w :verified? true}
                (:agent-id claims)                 (assoc :agent-id (:agent-id claims))
                (ok-id (:slave/parent row))         (assoc :parent (claim/owner-key (:slave/parent row)))
                (ok-id (:slave/spawned-by row))     (assoc :spawned-by (claim/owner-key (:slave/spawned-by row)))
                (ok-id (:slave/kanban-task-id row)) (assoc :kanban-task-id (str (:slave/kanban-task-id row))))
              {:writer w :unattributable? true})))
        {:writer w :unattributable? true}))))

(defn verified-writer?
  "Is this a record from the verified writer path, with attributable lineage?"
  [record]
  (boolean (and (map? record) (true? (:verified? record))
                (ok-id (:writer record)) (not (:unattributable? record)))))

(m/=> verified-writer? [:=> [:cat :any] :boolean])

(defn- record-for
  "The writer-record of `writer` in `content`, with :holder-ancestor? true
   when `writer` is the parent or spawner of the card's claim holder (the
   coordinator that spawned a ling which came to hold the card). Read now."
  [content writer]
  (when-let [rec (writer-record writer)]
    (let [h   (or (:owner (claim/claim-of content))
                  (kt/content-val content :closed-by-claimant nil))
          hs  (when h (slave-row h))
          w   (claim/owner-key writer)]
      (if (and hs w
               (or (= w (claim/owner-key (:slave/parent hs)))
                   (= w (claim/owner-key (:slave/spawned-by hs)))))
        (assoc rec :holder-ancestor? true)
        rec))))

(defn- rec-of
  "A writer-record map or legacy name for identity comparison only."
  [x]
  (cond (map? x) x
        (and (string? x) (ok-id x)) {:writer x}
        :else nil))

(defn lineage?
  "Is writer-record `rec` (a record map or a legacy writer string) the
   claimant's lineage: the holder itself, a ling the holder spawned for the
   card, a ling spawned on `task-id` (both non-blank and equal), or a writer
   recorded as an ancestor of the holder. Judged on `rec` alone,
   recorded at write time; no live registry read."
  [rec holder task-id]
  (let [r (rec-of rec)
        h (claim/owner-key holder)
        t (ok-id task-id)
        rt (ok-id (:kanban-task-id r))]
    (boolean
     (and r
          (or (and h (or (= h (claim/owner-key (:writer r)))
                         (= h (claim/owner-key (:agent-id r)))
                         (:holder-ancestor? r)
                         (= h (claim/owner-key (:parent r)))
                         (= h (claim/owner-key (:spawned-by r)))))
              (and t rt (= t rt)))))))

(defn live-lineage?
  "Compare the writer to the holder and their recorded registry lineage at
   write time. Credentialled agents have both a transport and agent id."
  [writer holder task-id]
  (let [w (claim/owner-key writer)
        h (claim/owner-key holder)
        verified (writer-record writer)]
    (boolean (and w h (or (= w h)
                          (lineage? verified holder task-id)
                          (row-lineage? (slave-row writer) h task-id))))))

(defn attested
  "Count only verified, attributable writers outside the claimant's lineage.
   Legacy strings and older unverified writer maps need re-attestation."
  ([facts content] (attested facts content nil))
  ([facts content task-id]
   (let [writers (evidence-writers content)
         holder  (or (:owner (claim/claim-of content))
                     (kt/content-val content :closed-by-claimant nil))
         reject  (fn [{:keys [tag]}]
                   (let [r (get writers tag)]
                     (cond (not (verified-writer? r)) :unverified
                           (lineage? r holder task-id) :self)))
         {accepted nil self :self unverified :unverified} (group-by reject facts)]
     {:facts (vec accepted)
      :self-attested (vec (distinct (map :tag (concat self unverified))))
      :unverified-writers (vec (distinct (map :tag unverified)))})))

(defn record-writer
  "`content` with the writer-record of `writer` (`record-for`, read NOW at
   write time) on record for every tag of `added` that `evidence-tag?`
   accepts, and the record of every such tag of `removed` dropped. A blank
   writer adds no record. Unchanged when nothing moves."
  [content added removed writer evidence-tag?]
  (let [rec  (evidence-writers content)
        rec' (cond-> (apply dissoc rec (filter evidence-tag? removed))
               (not (str/blank? (str writer)))
               (into (map (fn [t] [t (record-for content writer)]))
                     (remove (set removed) (filter evidence-tag? added))))]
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
