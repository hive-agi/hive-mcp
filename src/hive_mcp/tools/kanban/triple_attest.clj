(ns hive-mcp.tools.kanban.triple-attest
  "Who wrote a card's evidence, who has held the card, and who made it: the
   facts `attest-policy/permits?` judges, read from the request, the swarm
   registry and the card.

   A writer is on record only when the request's identity verified and its
   lineage is readable up to a coordinator (`lineage`); any other writer is
   unattributable and its evidence counts for nothing. The record is read AT
   WRITE TIME, so a done move is judged on it after the ling has left the
   registry.

   A card's content keeps `:evidence-by` {evidence-tag token}: the record of
   the tag's writer, signed by the server for that card and tag
   (`evidence-seal`). An update that adds an evidence tag records its writer
   in the same commit; one that removes the tag drops the record. `:creator`
   is signed the same way when the card is created. Evidence memories carry
   the same record in a tag (hive-mcp.tools.memory.evidence-provenance)."
  (:require [clojure.string :as str]
            [hive-mcp.context.request :as request]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.tools.kanban.attest-policy :as policy]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.evidence-seal :as seal]
            [hive-mcp.tools.kanban.holders :as holders]
            [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.kanban.transitions :as kt]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; -----------------------------------------------------------------------------
;; Who is asking
;; -----------------------------------------------------------------------------

(defn caller-of
  "Who the event speaks as for claim comparison: verified caller, then
   request context, then legacy asserted caller. This fallback is NOT proof
   of authorship; `writer-record` requires a verified request identity."
  [payload]
  (some (fn [id] (some-> id str str/trim not-empty claim/owner-key))
        [(request/current-verified-caller-id)
         (request/current-caller-id)
         (:_caller_id payload)]))

(defn verified-agent
  "The agent the request in flight speaks as: the one its credential names,
   else its verified caller id. nil when the identity did not verify."
  []
  (when-let [caller (request/current-verified-caller-id)]
    (holders/agent-key (or (get-in (request/current-identity) [:claims :agent-id]) caller))))

(defn- session-role
  "The role the server set on the verified identity. The identity's :claimant
   is a routing classification, not a role."
  []
  (when (request/current-verified-caller-id)
    (:session-role (request/current-identity))))

(defn operator?
  "Is the request in flight the operator's own, by a server-set role?"
  []
  (= :operator (session-role)))

;; -----------------------------------------------------------------------------
;; Lineage
;; -----------------------------------------------------------------------------

(defn slave-row
  "The swarm registry row of `id` (the lineage read), or nil. Never throws.
   A test seam: with-redefs it to answer a lineage without a live registry."
  [id]
  (when-not (str/blank? (str id))
    (swallow/attempt
     (when-let [f (requiring-resolve 'hive-mcp.swarm.datascript.queries/get-slave)]
       (f id)))))

(def max-lineage-depth 32)

(defn- row-facts
  "One registry `row` as {:spawner :parent :card :readable?}. It is not
   readable when it records no spawner, or was restored from a snapshot and
   names no card: the snapshot does not say whether there was one."
  [row]
  (let [parent  (:slave/parent row)
        spawner (holders/agent-key (:slave/spawned-by row))
        card    (some-> (:slave/kanban-task-id row) str str/trim not-empty)]
    {:spawner   spawner
     :parent    (holders/agent-key (if (map? parent) (:slave/id parent) parent))
     :card      card
     :readable? (boolean (and spawner (or card (nil? (:slave/restored-at row)))))}))

(defn lineage
  "Everyone up agent `id`'s chain of spawners and the cards on the way:
   {:ancestors [agent-key] :cards [card-id] :complete? bool}. BOTH chains are
   walked: the spawner (`:slave/spawned-by`) and the parent
   (`:slave/parent`). When they name different agents the chain is the union
   of the two, each read to its own end, so no ancestors and no cards are
   skipped. A loop is an agent on its OWN path: two branches that meet at one
   agent are not a loop, and an agent already read on another branch is not
   read twice. A coordinator ends a chain and reaches it completely;
   `:complete?` is false when a row on the way is missing or not readable
   before a coordinator, when a chain loops, or when the walk runs past
   `max-lineage-depth`."
  [id]
  (loop [pending (into [] (comp (remove nil?) (distinct)) [[(holders/agent-key id) #{}]])
         seen    #{}
         up      []
         cards   []
         ok?     true
         ended?  false]
    (if (empty? pending)
      {:ancestors (into [] (distinct) up)
       :cards     (into [] (distinct) cards)
       :complete? (boolean (and ok? ended?))}
      (let [[k path] (first pending)
            pending  (subvec pending 1)]
        (cond
          (holders/coordinator-id? k)
          (recur pending seen up cards ok? true)

          (contains? path k)
          (recur pending seen up cards false ended?)

          (contains? seen k)
          (recur pending seen up cards ok? ended?)

          (>= (count seen) max-lineage-depth)
          (recur pending seen up cards false ended?)

          :else
          (if-let [row (slave-row k)]
            (let [{:keys [spawner parent card readable?]} (row-facts row)
                  nexts (into [] (comp (remove nil?) (distinct)) [spawner parent])
                  path' (conj path k)]
              (recur (into pending (map (fn [n] [n path'])) nexts)
                     (conj seen k)
                     (into up (remove nil?) [spawner parent])
                     (cond-> cards card (conj card))
                     (and ok? readable?)
                     ended?))
            (recur pending (conj seen k) up cards false ended?)))))))

(defn writer-record
  "The `attest-policy/Record` of `writer`, read now, or nil when it is
   unattributable: it is not the verified caller of the request, it is a
   coordinator without a server-set role, or its lineage is not complete."
  [writer]
  (let [caller (holders/agent-key (request/current-verified-caller-id))
        agent  (verified-agent)]
    (when (and caller agent (= caller (holders/agent-key writer)))
      (let [{:keys [ancestors cards complete?]}
            (cond (#{:coordinator :operator} (session-role)) {:complete? true}
                  (holders/coordinator-id? agent)            {:complete? false}
                  :else                                      (lineage agent))]
        (when complete?
          (cond-> {:writer agent}
            (not= caller agent) (assoc :caller caller)
            (seq ancestors)     (assoc :ancestors ancestors)
            (seq cards)         (assoc :cards cards)))))))

;; -----------------------------------------------------------------------------
;; Holders
;; -----------------------------------------------------------------------------

(defn- with-lineage
  "Holder `h` with the ancestors its registry row names now added. An
   `:ancestors` list without `:unreadable` means the whole chain was read: a
   holder with such a complete record stays readable even after it left the
   registry. A partial read keeps the ancestors it found AND the mark: `h` is
   marked `:unreadable` with the reason (the stored one when there is one),
   so `attest-policy/permits?` answers no and the refusal can name it. Only a
   complete read clears the mark."
  [{:keys [id ancestors unreadable]}]
  (let [{l-up :ancestors complete? :complete?} (lineage id)
        stored-up (into [] (distinct) (keep holders/agent-key ancestors))
        up        (into [] (distinct) (concat stored-up l-up))
        readable? (or complete? (and (seq stored-up) (nil? unreadable)))
        mark      (when-not readable?
                    (or (some-> unreadable str not-empty)
                        (str "its lineage cannot be read: no complete chain of"
                             " spawners was found up to a coordinator")))]
    (cond-> {:id id}
      (seq up) (assoc :ancestors up)
      mark     (assoc :unreadable mark))))

(defn holders-of
  "Everyone who has held the card with this `content`, with their ancestors
   as recorded and as the registry names them now."
  [content]
  (mapv with-lineage (claim/holders-of content)))

(defn claimants
  "The holders kanban event `[id payload]` puts on the card: the owner and the
   caller of a claim or a move into doing, the new owner of a transfer. The
   caller counts beside the owner it names, and so does an agent that works
   under another one's claim."
  [[id {:keys [owner new-owner new-status] :as payload}]]
  (let [takes? (or (= :kanban/claim id)
                   (and (#{:kanban/move :kanban/update} id)
                        (claim/claims-on? (pred/normalize-status new-status))))]
    (into []
          (comp (keep holders/agent-key) (distinct) (map #(with-lineage {:id %})))
          (cond takes?                     [owner (verified-agent) (caller-of payload)]
                (= :kanban/transfer id) [new-owner]))))

;; -----------------------------------------------------------------------------
;; Signed card records
;; -----------------------------------------------------------------------------

(defn sign-slot
  "The token of `record` for `slot` of card `card-id`: an evidence tag, or
   \"creator\"."
  [card-id slot record]
  (seal/seal seal/card-domain [(str card-id) slot] record))

(defn- read-slot [card-id slot token]
  (when-let [r (seal/unseal seal/card-domain [(str card-id) slot] token)]
    (when (string? (:writer r)) r)))

(defn- evidence-tokens
  "The content's `:evidence-by` with string keys."
  [content]
  (let [rec (kt/content-val content :evidence-by nil)]
    (if (map? rec)
      (into {} (map (fn [[k v]] [(if (keyword? k) (subs (str k) 1) (str k)) v])) rec)
      {})))

(defn evidence-writers
  "{evidence-tag writer-record} of card `card-id`: only records the server
   signed for that card and tag."
  [content card-id]
  (into {}
        (keep (fn [[tag token]] (when-let [r (read-slot card-id tag token)] [tag r])))
        (evidence-tokens content)))

(defn creator-of
  "The agent on record as the creator of card `card-id`, or nil."
  [content card-id]
  (:writer (read-slot card-id "creator" (kt/content-val content :creator nil))))

(defn attested
  "The tag `facts` of card `card-id` that count as evidence, and the tags that
   do not: :unverified-writers have no signed record, :self-attested have none
   or one of a writer that is not independent of the card's `holders`.
   :unreadable-holders are the holders whose lineage could not be read: while
   there is one, no evidence counts."
  [facts content card-id]
  (let [writers (evidence-writers content card-id)
        holders (holders-of content)
        blind   (policy/unreadable-holders holders)
        judge   (fn [{:keys [tag]}]
                  (let [r (get writers tag)]
                    (cond (nil? r) :unverified
                          (policy/permits? {:act :attest-close :record r :holders holders
                                            :card-id (some-> card-id str)}) :accepted
                          :else :self)))
        {:keys [accepted self unverified]} (group-by judge facts)]
    (cond-> {:facts (vec accepted)
             :self-attested (vec (distinct (map :tag (concat self unverified))))
             :unverified-writers (vec (distinct (map :tag unverified)))}
      (seq blind) (assoc :unreadable-holders blind))))

(defn record-writer
  "`content` of card `card-id` as a write leaves its evidence records: every
   tag of `:added` that `evidence-tag?` accepts carries the signed record of
   `:writer`, and the record of every such tag of `:removed` is dropped. An
   unattributable writer adds no record. Unchanged when nothing moves."
  [content card-id {:keys [added removed writer]} evidence-tag?]
  (let [gone    (filter evidence-tag? removed)
        fresh   (remove (set gone) (filter evidence-tag? added))
        record  (when (and (seq fresh) (not (str/blank? (str writer)))) (writer-record writer))
        tokens  (evidence-tokens content)
        tokens' (into (apply dissoc tokens gone)
                      (when record
                        (keep (fn [t] (when-let [s (sign-slot card-id t record)] [t s])) fresh)))]
    (if (= tokens tokens')
      content
      (-> content (dissoc "evidence-by") (assoc :evidence-by tokens')))))

(m/=> caller-of [:=> [:cat :any] [:maybe :string]])
(m/=> verified-agent [:=> [:cat] [:maybe :string]])
(m/=> operator? [:=> [:cat] :boolean])
(m/=> slave-row [:=> [:cat :any] [:maybe :map]])
(m/=> lineage [:=> [:cat :any] [:map [:ancestors [:vector :string]] [:cards [:vector :string]]
                                [:complete? :boolean]]])
(m/=> writer-record [:=> [:cat :any] [:maybe policy/Record]])
(m/=> holders-of [:=> [:cat [:maybe :map]] [:vector holders/Holder]])
(m/=> claimants [:=> [:cat [:tuple :keyword [:maybe :map]]] [:vector holders/Holder]])
(m/=> sign-slot [:=> [:cat :any :string policy/Record] [:maybe :string]])
(m/=> evidence-writers [:=> [:cat [:maybe :map] :any] [:map-of :string policy/Record]])
(m/=> creator-of [:=> [:cat [:maybe :map] :any] [:maybe :string]])
(m/=> attested [:=> [:cat [:sequential :map] [:maybe :map] :any]
                [:map [:facts [:vector :map]] [:self-attested [:vector :string]]
                 [:unverified-writers [:vector :string]]
                 [:unreadable-holders {:optional true}
                  [:vector [:map [:holder :string] [:reason :string]]]]]])
(m/=> record-writer [:=> [:cat [:maybe :map] :any
                          [:map
                           [:added {:optional true} [:maybe [:sequential :string]]]
                           [:removed {:optional true} [:maybe [:sequential :string]]]
                           [:writer {:optional true} :any]]
                          ifn?]
                     [:maybe :map]])
