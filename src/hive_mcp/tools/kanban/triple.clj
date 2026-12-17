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

   The three operator questions of card 20261203195011-1fa40d89 are open; the
   answers here are the reviewer defaults, each in one named fn:
   `claim-gated?`, `withdrawal-step`, `evidence-basis`."
  (:require [clojure.string :as str]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.kanban.transitions :as kt]
            [malli.core :as m]))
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
;; The three open choices (reviewer defaults, not an operator ruling)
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
   check of kind :verdict). A verdict tag without @sha is no evidence."
  [tags]
  (into []
        (keep (fn [t]
                (when (string? t)
                  (or (when-let [[_ c s] (re-matches #"evidence:([^@\s]+)@(\S+)" t)]
                        {:check c :sha s :stamp :tested :source :tag})
                      (when-let [[_ s] (re-matches #"verdict:pass@(\S+)" t)]
                        {:check "verdict" :sha s :stamp :tested :source :verdict})))))
        tags))

(defn entry-facts
  "Evidence facts from memory entries tagged `check:C` `sha:S` and optional
   `stamp:L`."
  [entries]
  (into []
        (keep (fn [e]
                (let [tags (filter string? (:tags e))
                      pick (fn [p] (some #(when (str/starts-with? % p) (subs % (count p))) tags))
                      c    (pick "check:")
                      s    (pick "sha:")]
                  (when (and c s)
                    {:check c :sha s :stamp (or (kw (pick "stamp:")) :tested) :source :memory}))))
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
                             :tags [(str "check:" check) (str "sha:" sha)] :limit 20))
                           []))})

(defn- facts-for
  "Facts about `checks` on `sha`: the card's tag facts plus the memory
   entries the port answers."
  [tags checks sha {:keys [evidence-entries]}]
  (into (tag-facts tags)
        (when sha
          (mapcat #(entry-facts (evidence-entries % sha)) (distinct checks)))))

(defn card-evidence
  "{:evidence :missing :basis} of a card `entry` on the sha `move-sha` (nil:
   the card's own basis, `evidence-basis`)."
  [entry move-sha ports]
  (let [content (kt/entry-content entry)
        est     (establishes-of content)
        basis   (evidence-basis content move-sha)
        facts   (if (seq est) (facts-for (:tags entry) (map :check est) basis ports) [])]
    (assoc (evidence-state est basis facts) :basis basis)))

(defn- ref-met?
  [{:keys [card check sha level]} {:keys [get-entry evidence-entries] :as ports}]
  (if card
    (let [dep (get-entry card)]
      (boolean (and dep
                    (pred/done? (kt/content-val (kt/entry-content dep) :status "todo"))
                    (= :all (:evidence (card-evidence dep nil ports))))))
    (established? {:check check :level level} sha
                  (when sha (entry-facts (evidence-entries check sha))))))

(defn requires-state
  "{:requires-met bool :unmet [ref ...]} of a card's requirements. No
   requirement is met."
  [content ports]
  (let [unmet (vec (remove #(ref-met? % ports) (requires-of content)))]
    {:requires-met (empty? unmet) :unmet unmet}))

(defn read-ctx
  "The derived context the guard reads for `entry` and a write naming
   `move-sha`: {:enabled? true :requires-met :unmet :evidence :missing :basis}.
   A card that declares nothing costs no read."
  [entry move-sha ports]
  (let [content (kt/entry-content entry)]
    (merge {:enabled? true}
           (if (seq (requires-of content))
             (requires-state content ports)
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

(defn refusal
  "THE guard. Nil when the write may go ahead, else
   {:refused true :rule :requires-met|:establishes-evidence :task-id :path
    :unmet [..] :missing [..] :basis sha :message}.
   Off (`ctx` not :enabled?) it answers nil, whatever the card declares."
  [{:keys [task-id path new-status verdict ctx]}]
  (when (:enabled? ctx)
    (let [rules (required-rules path new-status verdict)
          base  {:refused true :task-id task-id :path path}]
      (cond
        (and (rules :requires-met) (not (:requires-met ctx)))
        (assoc base :rule :requires-met :unmet (:unmet ctx)
               :message (str "Card " task-id " cannot be taken into doing or claimed: requires not met "
                             (pr-str (:unmet ctx))))

        (and (rules :establishes-evidence) (not= :all (:evidence ctx)))
        (assoc base :rule :establishes-evidence :missing (:missing ctx) :basis (:basis ctx)
               :message (str "Card " task-id " cannot move to done: no evidence"
                             (if (:basis ctx)
                               (str " on sha " (:basis ctx))
                               " (no sha: pass sha= or set the card :sha)")
                             " for " (pr-str (:missing ctx))))))))

(defn close-content
  "Content of a card written into done under the guards: the basis sha is
   pinned as :closed-sha (Q3). Unchanged when off or with no basis."
  [content ctx]
  (if (and (:enabled? ctx) (:basis ctx))
    (assoc content :closed-sha (:basis ctx))
    content))

;; -----------------------------------------------------------------------------
;; Coeffect
;; -----------------------------------------------------------------------------

(defn relevant?
  "Does event `[id payload]` write status doing, done or a holder, or ask
   for a requires re-check (`:kanban/requires-check`)?"
  [[id {:keys [new-status]}]]
  (boolean (or (#{:kanban/claim :kanban/requires-check} id)
               (contains? #{"doing" "done"} (pred/normalize-status new-status)))))

(defn- as-written
  "`entry` as `event` leaves its tags: a `:kanban/update` carrying ±tags is
   judged on the tags it writes, so evidence added in the same call counts
   and evidence removed in it does not. Any other event: `entry` unchanged."
  [entry [id payload]]
  (if (and (= :kanban/update id) (kt/tag-deltas? payload))
    (assoc entry :tags (kt/apply-tag-deltas (:tags entry) (select-keys payload [:add-tags :remove-tags])))
    entry))

(defn ctx-for
  "The guard context of `entry` for `event`: `off-ctx` when the guards are
   off or the event writes neither doing, done nor a holder. An update that
   also edits tags is judged on the tags as the update writes them."
  ([entry event] (ctx-for entry event (default-ports)))
  ([entry event ports]
   (if (and entry (enabled?) (relevant? event))
     (read-ctx (as-written entry event) (:sha (second event)) ports)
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
(m/=> entry-facts [:=> [:cat [:maybe [:sequential :any]]] [:vector Fact]])
(m/=> established? [:=> [:cat :map [:maybe :string] [:sequential :map]] :boolean])
(m/=> evidence-state [:=> [:cat [:sequential :map] [:maybe :string] [:sequential :map]]
                      [:map [:evidence [:enum :none :partial :all]] [:missing [:vector :string]]]])
(m/=> default-ports [:=> [:cat] Ports])
(m/=> card-evidence [:=> [:cat :map :any Ports] :map])
(m/=> requires-state [:=> [:cat [:maybe :map] Ports] [:map [:requires-met :boolean] [:unmet [:vector :map]]]])
(m/=> read-ctx [:=> [:cat :map :any Ports] :map])
(m/=> holder-verdict? [:=> [:cat :any] :boolean])
(m/=> required-rules [:=> [:cat Path :any :any] [:set [:enum :requires-met :establishes-evidence]]])
(m/=> refusal [:=> [:cat :map] [:maybe :map]])
(m/=> close-content [:=> [:cat [:maybe :map] :map] [:maybe :map]])
(m/=> relevant? [:=> [:cat :any] :boolean])
(m/=> ctx-for [:function [:=> [:cat :any :any] :map] [:=> [:cat :any :any Ports] :map]])
(m/=> register! [:=> [:cat] [:= true]])
