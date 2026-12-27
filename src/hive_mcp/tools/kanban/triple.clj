(ns hive-mcp.tools.kanban.triple
  "A kanban card as a triple {requires} work {establishes} (plan CbC kit
   20261203194939-6b7049c4, section D9; model hive-knowledge
   test/hive_knowledge/cbc/card_triple.clj).

   Card content may declare:
     :requires    [ref ...]  a ref is a card id (string), {:card id}, or
                             {:check name :sha sha [:level l]}
     :establishes [chk ...]  a chk is a check name, or {:check name
                             [:kind k] [:level l]}
     :sha                    the commit the card's evidence must be for

   requires-met and the evidence state are DERIVED here from reads, never
   stored. A move into done records the sha it was judged on as :closed-sha.

   `refusal` is the one guard every status or holder writer calls: a write of
   status doing, a claim that writes a holder, and a write of status done.
   It answers nil (allowed) or a refusal map. It refuses only when the guards
   are switched on (`enabled?`, config [:services :kanban :card-triple-guards],
   default false) and the coeffect context says so, so a card that declares
   no :requires and no :establishes behaves exactly as before: empty requires
   are met and empty establishes have all their evidence.

   Evidence for check C on sha S is read from:
     - the card's own tags `evidence:C@S`, and `verdict:pass@S` for a check
       of kind :verdict (a verdict tag without a sha is not evidence);
     - memory entries tagged `check:C` and `sha:S`, with an optional
       `stamp:<tested|model-checked|proven|unproven|stale>` (default tested),
       counted when the stamp reaches the check's :level (default :tested).

   A tag is evidence only when a writer other than the card's claimant is on
   record for it under content `:evidence-by`; the writers of an update are
   recorded in the same commit. Run-spine memory only counts with a valid
   server-issued writer record, independently of caller-supplied agent tags.

   The three questions of card 20261203195011-1fa40d89 are ruled (decision
   20261219140226-1a2c6438 item 7), each in one named fn: `claim-gated?`,
   `withdrawal-step`, `evidence-basis`. A declaration that can never be met
   (a missing required card, a requires cycle, an unestablishable check) is
   refused when it is written (`declaration-refusal`)."
  (:require [clojure.string :as str]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.kanban.transitions :as kt]
            [malli.core :as m]
            [hive-mcp.tools.kanban.triple-attest :as attest]
            [hive-mcp.tools.memory.evidence-provenance :as provenance]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.attest-policy :as policy]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; -----------------------------------------------------------------------------
;; Switch
;; -----------------------------------------------------------------------------

(def ^:dynamic *enabled?*
  "Overrides the config switch when bound to a boolean (tests)."
  nil)

(defn enabled?
  "Are the card-triple guards on? `*enabled?*` when bound, else config
   [:services :kanban :card-triple-guards], default false."
  []
  (if (some? *enabled?*)
    (boolean *enabled?*)
    (true? (swallow/attempt
            ((requiring-resolve 'hive-mcp.config.core/get-service-value)
             :kanban :card-triple-guards :default false)))))

;; -----------------------------------------------------------------------------
;; The three choices, as ruled (decision 20261219140226-1a2c6438 item 7)
;; -----------------------------------------------------------------------------

(defn claim-gated?
  "Q1: is a claim without a status move (agent spawn kanban_task_id) gated
   on requires-met? Default true: a claim writes a holder."
  []
  true)

(defn withdrawal-step
  "Q2: what a card whose requirements are no longer met does when it is held
   or in doing. Default: strip the claim and move it to todo in one step,
   answered as {:new-status \"todo\"}; nil when nothing must change."
  [content requires-met?]
  (let [status (pred/normalize-status (kt/content-val content :status "todo"))
        held?  (some? (kt/content-val content :claim nil))]
    (when (and (not requires-met?) (or held? (= "doing" status)))
      {:new-status "todo"})))

(defn evidence-basis
  "Q3: the sha a card's evidence is judged on. A move into done is judged on
   the sha it names, else the card's :sha. A done card is judged on the sha
   it was closed on (:closed-sha): a newer sha never reopens it; reopening is
   an explicit move to review."
  [content move-sha]
  (let [status (pred/normalize-status (kt/content-val content :status "todo"))
        closed (kt/content-val content :closed-sha nil)
        sha    (kt/content-val content :sha nil)
        given  (when-not (str/blank? (str move-sha)) (str move-sha))]
    (if (and (= "done" status) closed (nil? given))
      closed
      (or given sha closed))))

;; -----------------------------------------------------------------------------
;; Declarations
;; -----------------------------------------------------------------------------

(def levels
  "Evidence stamps in increasing strength; :unproven and :stale count for
   nothing."
  {:tested 1 :model-checked 2 :proven 3})

(defn- field [m k]
  (when (map? m) (let [v (get m k)] (if (some? v) v (get m (name k))))))

(defn- kw [v] (cond (keyword? v) v (string? v) (keyword (str/replace v #"^:" "")) :else nil))

(defn- as-vec [x] (cond (nil? x) [] (sequential? x) (vec x) :else [x]))

(defn requires-of
  "The card's requirement refs, normalized to {:card id} or
   {:check c :sha s :level l}."
  [content]
  (into []
        (keep (fn [r]
                (cond
                  (and (string? r) (not (str/blank? r))) {:card r}
                  (field r :card) {:card (str (field r :card))}
                  (field r :check) {:check (str (field r :check))
                                    :sha   (some-> (field r :sha) str)
                                    :level (or (kw (field r :level)) :tested)})))
        (as-vec (kt/content-val content :requires nil))))

(defn establishes-of
  "The card's named checks, normalized to {:check c :kind k :level l}."
  [content]
  (into []
        (keep (fn [c]
                (cond
                  (keyword? c) {:check (name c) :kind nil :level :tested}
                  (and (string? c) (not (str/blank? c))) {:check c :kind nil :level :tested}
                  (field c :check) {:check (str (field c :check))
                                    :kind  (kw (field c :kind))
                                    :level (or (kw (field c :level)) :tested)})))
        (as-vec (kt/content-val content :establishes nil))))

(defn declares?
  "Does the card declare any requires or establishes?"
  [content]
  (boolean (or (seq (requires-of content)) (seq (establishes-of content)))))

;; -----------------------------------------------------------------------------
;; Evidence facts
;; -----------------------------------------------------------------------------

(def Fact
  [:map [:check :string] [:sha :string] [:stamp :keyword] [:source :keyword]])

(defn tag-facts
  "Evidence facts carried by a card's own tags: `evidence:C@S` for check C on
   sha S, and `verdict:pass@S` as the check named \"verdict\" (it counts for any
   check of kind :verdict). A verdict tag without @sha is no evidence. Each
   fact keeps the tag it came from under :tag."
  [tags]
  (into []
        (keep (fn [t]
                (when (string? t)
                  (or (when-let [[_ c s] (re-matches #"evidence:([^@\s]+)@(\S+)" t)]
                        {:check c :sha s :stamp :tested :source :tag :tag t})
                      (when-let [[_ s] (re-matches #"verdict:pass@(\S+)" t)]
                        {:check "verdict" :sha s :stamp :tested :source :verdict :tag t})))))
        tags))

(defn evidence-tag? [t] (boolean (seq (tag-facts [t]))))

(defn writer-of
  "Who writes a kanban event's tags: `attest/caller-of` of the payload, the
   SAME identity the claim holder is written with. Never a caller-supplied
   `agent_id`. nil when no caller is known, so an unattributable write records
   no writer."
  [payload]
  (attest/caller-of payload))

(defn entry-facts
  "Facts from signed memory entries tagged `check:C`, `sha:S` and optional
   `stamp:L`. Duplicate values for a field are ambiguous and fail closed."
  [entries]
  (into []
        (keep (fn [entry]
                (let [tags (filter string? (:tags entry))
                      pick (fn [p] (let [vs (distinct (keep #(when (str/starts-with? % p)
                                                               (subs % (count p))) tags))]
                                     (when (next vs) (throw (ex-info "Ambiguous evidence tag" {})))
                                     (first vs)))]
                  (when-let [writer (provenance/verified-writer entry)]
                    (swallow/attempt-ex
                     (let [c (pick "check:") s (pick "sha:") stamp (pick "stamp:")]
                       (when (and (not (str/blank? c)) (not (str/blank? s)))
                         {:check c :sha s :stamp (if (nil? stamp) :tested (or (kw stamp) :unproven))
                          :source :memory :writer-record writer})))))))
        entries))

(defn- reaches? [stamp level]
  (>= (get levels stamp 0) (get levels level 1)))

(defn established?
  "Is check `chk` ({:check :kind :level}) established on `sha` by `facts`?
   The established(L) rule of the trace relation: some fact names the check
   on that sha with a stamp at or above the required level. A :verdict check
   is also established by a verdict fact on that sha."
  [{:keys [check kind level]} sha facts]
  (boolean
   (and sha
        (some (fn [f]
                (and (= sha (:sha f))
                     (reaches? (:stamp f) (or level :tested))
                     (or (= check (:check f))
                         (and (= :verdict kind) (= :verdict (:source f))))))
              facts))))

(defn evidence-state
  "Pure: {:evidence :none|:partial|:all :missing [check ...]} of the
   `establishes` checks on `sha`. No checks is :all."
  [establishes sha facts]
  (let [missing (vec (keep #(when-not (established? % sha facts) (:check %)) establishes))]
    {:evidence (cond (empty? missing) :all
                     (= (count missing) (count establishes)) :none
                     :else :partial)
     :missing  missing}))

;; -----------------------------------------------------------------------------
;; Reads (ports) and the derived context
;; -----------------------------------------------------------------------------

(def Ports
  "What the derived context reads through. :get-entry reads a card by id;
   :evidence-entries answers the memory entries tagged check:C sha:S."
  [:map [:get-entry ifn?] [:evidence-entries ifn?]])

(defn default-ports []
  {:get-entry        (fn [id] (swallow/attempt
                               ((requiring-resolve 'hive-mcp.vectordb.kanban-facade/get-entry-by-id) id)))
   :evidence-entries (fn [check sha]
                       (or (swallow/attempt
                            ((requiring-resolve 'hive-mcp.vectordb.facade/query-entries)
                             :tags [(str "check:" check) (str "sha:" sha)] :limit 500))
                           []))})

(defn- acting-holder
  "The agent the request in flight speaks as, as a holder entry, so evidence
   it wrote never counts for a card it is about to hold."
  []
  (when-let [a (attest/verified-agent)]
    (let [up (:ancestors (attest/lineage a))]
      (cond-> {:id a} (seq up) (assoc :ancestors up)))))

(defn- holders+actor
  "Everyone who has held the card in `content`, plus the agent acting now."
  [content]
  (let [hs (attest/holders-of content)
        a  (acting-holder)]
    (if (and a (not-any? #(= (:id a) (:id %)) hs))
      (conj hs a)
      hs)))

(defn- facts-for
  "Only attested card tags and signed memory facts independent of everyone who
   has held the card. `policy/permits?` judges both (the one place of the
   operator rulings)."
  [entry checks sha {:keys [evidence-entries]}]
  (let [content    (kt/entry-content entry)
        holders    (attest/holders-of content)
        task-id    (some-> (:id entry) str)
        tag-result (attest/attested (tag-facts (:tags entry)) content task-id)
        independent? (fn [{:keys [writer-record]}]
                       (policy/permits? {:act :attest-close :record writer-record
                                         :holders holders :card-id task-id}))]
    (update tag-result :facts into
            (when sha
              (filter independent?
                      (mapcat #(entry-facts (evidence-entries % sha))
                              (distinct checks)))))))

(defn card-evidence
  "{:evidence :missing :basis :self-attested} of a card `entry` on the sha
   `move-sha` (nil: the card's own basis, `evidence-basis`). A holder whose
   lineage cannot be read is reported under :unreadable-holders: no evidence
   counts then (review defect C)."
  [entry move-sha ports]
  (let [content (kt/entry-content entry)
        est     (establishes-of content)
        basis   (evidence-basis content move-sha)
        {:keys [facts self-attested unverified-writers unreadable-holders]}
        (if (seq est) (facts-for entry (map :check est) basis ports) {:facts []})]
    (cond-> (assoc (evidence-state est basis facts) :basis basis)
      (seq self-attested) (assoc :self-attested self-attested)
      (seq unverified-writers) (assoc :unverified-writers unverified-writers)
      (seq unreadable-holders) (assoc :unreadable-holders unreadable-holders))))

(defn- requirement-facts
  "Memory facts of a `{:check :sha}` requirement that count: those whose
   writer never held the card (ruling 2; `policy/permits?`)."
  [content card-id facts]
  (let [holders (holders+actor content)]
    (filterv (fn [{:keys [writer-record]}]
               (policy/permits? {:act :attest-requirement :record writer-record
                                 :holders holders :card-id (some-> card-id str)}))
             facts)))

(defn- unmet-reason
  "nil when requirement `ref` of card `card-id` (content `content`) is met,
   else why not: :missing (no such card), :open (not done), :no-evidence (done
   without all its evidence), :no-sha (a check named with no sha),
   :not-established."
  [{:keys [card check sha level]} {:keys [get-entry evidence-entries] :as ports} content card-id]
  (if card
    (let [dep (get-entry card)]
      (cond (nil? dep) :missing
            (not (pred/done? (kt/content-val (kt/entry-content dep) :status "todo"))) :open
            (not= :all (:evidence (card-evidence dep nil ports))) :no-evidence))
    (cond (nil? sha) :no-sha
          (not (established? {:check check :level level} sha
                             (requirement-facts content card-id
                                                (entry-facts (evidence-entries check sha)))))
          :not-established)))

(defn requires-state
  "{:requires-met bool :unmet [ref+:reason ...]} of a card's requirements.
   No requirement is met. `card-id` names the card a `{:check :sha}`
   requirement's independence judgment is made against (ruling 2): without
   it that judgment cannot be made, and such a requirement is not met
   (review defect F)."
  ([content ports] (requires-state content ports nil))
  ([content ports card-id]
   (let [unmet (vec (keep #(when-let [why (unmet-reason % ports content card-id)]
                             (assoc % :reason why))
                          (requires-of content)))]
     {:requires-met (empty? unmet) :unmet unmet})))

(defn read-ctx
  "The derived context the guard reads for `entry` and a write naming
   `move-sha`: {:enabled? true :requires-met :unmet :evidence :missing :basis}.
   A card that declares nothing costs no read."
  [entry move-sha ports]
  (let [content (kt/entry-content entry)
        card-id (:id entry)]
    (merge {:enabled? true}
           (if (seq (requires-of content))
             (requires-state content ports card-id)
             {:requires-met true :unmet []})
           (if (seq (establishes-of content))
             (card-evidence entry move-sha ports)
             {:evidence :all :missing [] :basis (evidence-basis content move-sha)}))))

(def off-ctx {:enabled? false})

;; -----------------------------------------------------------------------------
;; The guard
;; -----------------------------------------------------------------------------

(def Path
  "The writer asking: :move, :claim, :update or :create."
  [:enum :move :claim :update :create])

(defn holder-verdict?
  "Does claim `verdict` write a holder?"
  [verdict]
  (contains? #{:take :steal :reclaim} verdict))

(defn required-rules
  "Pure: the rules a write must satisfy. Status doing needs :requires-met;
   a claim (no move) that writes a holder needs it when `claim-gated?`;
   status done needs :establishes-evidence."
  [path new-status verdict]
  (let [status (some-> new-status pred/normalize-status)]
    (cond-> #{}
      (= "doing" status) (conj :requires-met)
      (and (= :claim path) (claim-gated?) (holder-verdict? verdict)) (conj :requires-met)
      (= "done" status) (conj :establishes-evidence))))

(def ^:private reason-text
  {:missing "does not exist" :open "is not done" :no-evidence "is done without all its evidence"
   :no-sha "names no sha" :not-established "is not established on its sha"})

(defn refusal
  "THE guard. Nil when the write may go ahead, else
   {:refused true :rule :requires-met|:establishes-evidence :task-id :path
    :unmet [..] :missing [..] :basis sha :self-attested [..]
    :unreadable-holders [{:holder :reason} ..] :message}.
   The message names each unmet requirement's reason and the edit path
   (`kanban update requires=[..]`), and each holder whose lineage cannot be
   read with the reason. Off (`ctx` not :enabled?) it answers nil."
  [{:keys [task-id path new-status verdict ctx]}]
  (when (:enabled? ctx)
    (let [rules (required-rules path new-status verdict)
          base  {:refused true :task-id task-id :path path}
          why   (fn [{:keys [card check reason]}] (str (or card check) " " (reason-text reason (name (or reason :unmet)))))
          blind (policy/unreadable-holders (:holders ctx))
          blind-text (when (seq blind)
                       (str "; a holder's lineage cannot be read, so no evidence counts: "
                            (str/join "; " (map (fn [{:keys [holder reason]}]
                                                  (str holder " — " reason))
                                                blind))))]
      (cond
        (and (rules :requires-met) (not (:requires-met ctx)))
        (cond-> (assoc base :rule :requires-met :unmet (:unmet ctx)
                       :message (str "Card " task-id " cannot be taken into doing or claimed: requires not met: "
                                     (str/join "; " (map why (:unmet ctx)))
                                     ". Close them, or edit the card's requirements (kanban update requires=[...])."))
          (seq blind) (assoc :unreadable-holders blind))

        (and (rules :establishes-evidence) (not= :all (:evidence ctx)))
        (cond-> (assoc base :rule :establishes-evidence :missing (:missing ctx) :basis (:basis ctx)
                       :message (str "Card " task-id " cannot move to done: no evidence"
                                     (if (:basis ctx)
                                       (str " on sha " (:basis ctx))
                                       " (no sha: pass sha= or set the card :sha)")
                                     " for " (pr-str (:missing ctx))
                                     blind-text
                                     (when (seq (:unreadable-holders ctx))
                                       (str "; a holder's lineage cannot be read, so no evidence counts: "
                                            (str/join "; " (map (fn [{:keys [holder reason]}]
                                                                  (str holder " — " reason))
                                                                (:unreadable-holders ctx)))))
                                     (when (seq (:self-attested ctx))
                                       (str "; " (pr-str (:self-attested ctx))
                                            " were written by the card's claimant or by no recorded writer,"
                                            " and a claimant cannot attest its own work"))
                                     (when (seq (:unverified-writers ctx))
                                       (str "; unverified writer on " (pr-str (:unverified-writers ctx))
                                            " (including legacy records); re-attest through a verified kanban update"))))
          (seq (:self-attested ctx)) (assoc :self-attested (:self-attested ctx))
          (seq (:unverified-writers ctx)) (assoc :unverified-writers (:unverified-writers ctx))
          (seq (:unreadable-holders ctx)) (assoc :unreadable-holders (:unreadable-holders ctx)))))))

(defn close-content
  "Pin the basis and the claimant used for an independently attested close,
   so subsequent prerequisite reads do not lose the comparison when the
   active claim is cleared."
  [content ctx]
  (if (and (:enabled? ctx) (:basis ctx))
    (cond-> (assoc content :closed-sha (:basis ctx))
      (:closing-claimant ctx) (assoc :closed-by-claimant (:closing-claimant ctx)))
    content))

;; -----------------------------------------------------------------------------
;; Coeffect
;; -----------------------------------------------------------------------------

(defn relevant?
  "Does event `[id payload]` write status doing, done or a holder, or ask
   for a requires re-check (`:kanban/requires-check`)?"
  [[id {:keys [new-status]}]]
  (boolean (or (#{:kanban/claim :kanban/transfer :kanban/requires-check} id)
               (contains? #{"doing" "done"} (pred/normalize-status new-status)))))

(defn- as-written
  "`entry` as `event` leaves its tags and triple: a `:kanban/update` carrying
   ±tags is judged on the tags it writes, evidence tags it adds are on record
   as written by its writer (`attest/record-writer`), signed for the card, and
   a triple edit it carries (`decl/apply-triple-edit`) is applied, so a status
   move combined with a triple edit is judged on the card as that write leaves
   it. Any other event: `entry` unchanged."
  [entry [id payload]]
  (if (= :kanban/update id)
    (let [decl (requiring-resolve 'hive-mcp.tools.kanban.triple-decl/apply-triple-edit)
          edit (when-let [e ((requiring-resolve 'hive-mcp.tools.kanban.triple-decl/triple-edit) payload)] e)]
      (cond-> entry
        (kt/tag-deltas? payload)
        (-> (assoc :tags (kt/apply-tag-deltas (:tags entry) (select-keys payload [:add-tags :remove-tags])))
            (update :content #(attest/record-writer
                               (kt/entry-content {:content %})
                               (:id entry)
                               {:added (:add-tags payload) :removed (:remove-tags payload)
                                :writer (writer-of payload)}
                               evidence-tag?)))
        edit
        (update :content #(decl (kt/entry-content {:content %}) edit))))
    entry))

(defn ctx-for
  "The guard context of `entry` for `event`: `off-ctx` when the guards are
   off or the event writes neither doing, done nor a holder. An update that
   also edits tags is judged on the tags as the update writes them. The
   2-arity builds the live ports only when it reads. The context carries the
   card's holders as read now (`:holders`), so a refusal can name a holder
   whose lineage cannot be read."
  ([entry event]
   (if (and entry (enabled?) (relevant? event)) (ctx-for entry event (default-ports)) off-ctx))
  ([entry event ports]
   (if (and entry (enabled?) (relevant? event))
     (let [written (as-written entry event)
           content (kt/entry-content written)
           ctx     (read-ctx written (:sha (second event)) ports)]
       (assoc ctx :closing-claimant
              (or (:owner (claim/claim-of (kt/entry-content entry)))
                  (kt/content-val (kt/entry-content entry) :closed-by-claimant nil))
              :holders (attest/holders-of content)))
     off-ctx)))

(defn- triple-ctx-cofx [coeffects]
  (assoc coeffects :kanban/triple-ctx
         (ctx-for (:kanban/entry coeffects) (:event coeffects))))

(defn register!
  "Register the `:kanban/triple-ctx` coeffect and the no-op
   `:kanban/triple-refused` effect (read off the effect map by the dispatch
   boundary). Key-addressed, so idempotent."
  []
  ((requiring-resolve 'hive.events.cofx/reg-cofx) :kanban/triple-ctx triple-ctx-cofx)
  ((requiring-resolve 'hive.events.fx/reg-fx) :kanban/triple-refused (fn [_] nil))
  true)

(m/=> enabled? [:=> [:cat] :boolean])
(m/=> claim-gated? [:=> [:cat] :boolean])
(m/=> withdrawal-step [:=> [:cat [:maybe :map] :boolean] [:maybe [:map [:new-status [:= "todo"]]]]])
(m/=> evidence-basis [:=> [:cat [:maybe :map] :any] [:maybe :string]])
(m/=> requires-of [:=> [:cat [:maybe :map]] [:vector :map]])
(m/=> establishes-of [:=> [:cat [:maybe :map]] [:vector :map]])
(m/=> declares? [:=> [:cat [:maybe :map]] :boolean])
(m/=> tag-facts [:=> [:cat [:maybe [:sequential :any]]] [:vector Fact]])
(m/=> evidence-tag? [:=> [:cat :any] :boolean])
(m/=> writer-of [:=> [:cat [:maybe :map]] [:maybe :string]])
(m/=> entry-facts [:=> [:cat [:maybe [:sequential :any]]] [:vector Fact]])
(m/=> established? [:=> [:cat :map [:maybe :string] [:sequential :map]] :boolean])
(m/=> evidence-state [:=> [:cat [:sequential :map] [:maybe :string] [:sequential :map]]
                      [:map [:evidence [:enum :none :partial :all]] [:missing [:vector :string]]]])
(m/=> default-ports [:=> [:cat] Ports])
(m/=> card-evidence [:=> [:cat :map :any Ports] :map])
(m/=> requires-state [:=> [:cat [:maybe :map] Ports [:maybe :string]] [:map [:requires-met :boolean] [:unmet [:vector :map]]]])
(m/=> read-ctx [:=> [:cat :map :any Ports] :map])
(m/=> holder-verdict? [:=> [:cat :any] :boolean])
(m/=> required-rules [:=> [:cat Path :any :any] [:set [:enum :requires-met :establishes-evidence]]])
(m/=> refusal [:=> [:cat :map] [:maybe :map]])
(m/=> close-content [:=> [:cat [:maybe :map] :map] [:maybe :map]])
(m/=> relevant? [:=> [:cat :any] :boolean])
(m/=> ctx-for [:function [:=> [:cat :any :any] :map] [:=> [:cat :any :any Ports] :map]])
(m/=> register! [:=> [:cat] [:= true]])
