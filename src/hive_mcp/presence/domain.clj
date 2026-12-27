(ns hive-mcp.presence.domain
  "Presence domain: the card a coordinator publishes about itself and the pure
   lookups other coordinators run over a set of cards.

   A card says which inbox to write to (:inbox), who sits behind it (:agent-id),
   what it is doing now (:title, one line, may be nil), which project scopes it
   owns (:owns), where it works (:cwd) and when it last said so (:updated-at).

   No effects: time arrives as an argument (`now`), cards arrive as data."
  (:require [clojure.string :as str]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Schemas
;; =============================================================================

(def title-max-length
  "Longest title a card carries, in characters."
  120)

(def NonBlank
  "A string with at least one non-whitespace character."
  [:and :string [:fn {:error/message "must not be blank"} (complement str/blank?)]])

(def PresenceCard
  "What a coordinator publishes: its inbox, identity, current work and ownership."
  [:map
   [:inbox NonBlank]
   [:agent-id NonBlank]
   [:title [:maybe [:string {:max title-max-length}]]]
   [:title-source {:optional true} [:enum :explicit :claim]]
   [:owns [:vector NonBlank]]
   [:cwd :string]
   [:updated-at inst?]])

(defn canonical-project
  "Canonicalize a bare project id or `scope:project:<id>` tag to the scope tag."
  [project]
  (when (string? project)
    (let [prefix "scope:project:"
          value (str/trim project)
          value (if (str/starts-with? value prefix)
                  (subs value (count prefix))
                  value)]
      (when-not (str/blank? value)
        (str prefix value)))))

(m/=> canonical-project [:=> [:cat [:maybe :string]] [:maybe :string]])

(def CardInput
  "What `card` accepts: the card keys, loosely typed; it normalises them."
  [:map
   [:inbox NonBlank]
   [:agent-id NonBlank]
   [:title {:optional true} [:maybe :string]]
   [:title-source {:optional true} [:enum :explicit :claim]]
   [:owns {:optional true} [:maybe [:sequential :string]]]
   [:cwd {:optional true} [:maybe :string]]
   [:updated-at inst?]])

(def Filter
  "A roster/matches filter. Both keys optional; a nil or blank value matches all."
  [:map
   [:project {:optional true} [:maybe :string]]
   [:query {:optional true} [:maybe :string]]])

(def Cards
  "A collection of presence cards."
  [:sequential PresenceCard])

;; =============================================================================
;; Pure helpers
;; =============================================================================

(defn- normalise-title
  "Trim the title, replace consecutive line-break characters with one space, blank becomes nil, then cap at 120 characters."
  [title]
  (let [one-line (first
                  (reduce (fn [[out prior-break?] ch]
                            (if (#{\newline \return \u0085 \u2028 \u2029} ch)
                              [(if prior-break? out (str out \space)) true]
                              [(str out ch) false]))
                          ["" false]
                          title))
        t (str/trim one-line)]
    (when-not (str/blank? t)
      (if (> (count t) title-max-length)
        (str/trimr (subs t 0 title-max-length))
        t))))

(defn- normalise-owns
  "Canonical project scope tags, de-blanked, de-duplicated, first-seen order."
  [owns]
  (->> owns
       (keep canonical-project)
       distinct
       vec))

(defn- millis [t] (inst-ms t))

(defn- newest-first
  "Newest :updated-at first; ties are deterministically ordered by inbox id."
  [cards]
  (sort-by (juxt (comp -' millis :updated-at) :inbox) cards))

(defn- blank->nil [s] (when-not (str/blank? s) s))

;; =============================================================================
;; Public functions
;; =============================================================================

(defn card
  "Build a normalised PresenceCard: title is one-line, trimmed (blank or absent is nil, cut at 120 characters), owns trimmed, de-blanked and de-duplicated, cwd defaults to \"\"."
  [{:keys [inbox agent-id title title-source owns cwd updated-at]}]
  (cond-> {:inbox inbox
           :agent-id agent-id
           :title (normalise-title title)
           :owns (normalise-owns owns)
           :cwd (or (some-> cwd str/trim) "")
           :updated-at updated-at}
    title-source (assoc :title-source title-source)))

(m/=> card [:=> [:cat CardInput] PresenceCard])

(defn live?
  "True when the card was updated within `ttl-ms` of `now` (inclusive). Future timestamps count as live; negative TTLs are not accepted by the contract."
  [card now ttl-ms]
  ;; -' promotes instead of throwing: instants at the far ends of the long
  ;; range (a generated or corrupt card) must not overflow the age.
  (<= (-' (millis now) (millis (:updated-at card))) ttl-ms))

(m/=> live? [:=> [:cat PresenceCard inst? [:int {:min 0}]] :boolean])

(defn matches?
  "True when the card satisfies the filter. :project is canonicalized then matched exactly in :owns; :query is a case-insensitive substring in the title, owns values, or inbox. Missing/nil/blank filter values match all."
  [card {:keys [project query]}]
  (let [project (canonical-project project)
        query (some-> query str/trim blank->nil str/lower-case)]
    (boolean
     (and (or (nil? project)
              (some #{project} (:owns card)))
          (or (nil? query)
              (some #(str/includes? (str/lower-case %) query)
                    (remove nil? (concat [(:title card) (:inbox card)] (:owns card)))))))))

(m/=> matches? [:=> [:cat PresenceCard Filter] :boolean])

(defn owners-of
  "Cards whose :owns contains the canonical project scope, newest first. This is a pure ownership lookup and does not apply TTL filtering."
  [cards project]
  (let [project (canonical-project project)]
    (->> cards
         (filter #(and project (some #{project} (:owns %))))
         newest-first
         vec)))

(m/=> owners-of [:=> [:cat Cards :string] [:vector PresenceCard]])

(defn roster
  "Return live cards satisfying the project/query filter, newest first."
  [cards now ttl-ms filter-map]
  (->> cards
       (filter #(live? % now ttl-ms))
       (filter #(matches? % filter-map))
       newest-first
       vec))

(m/=> roster [:=> [:cat Cards inst? [:int {:min 0}] Filter] [:vector PresenceCard]])
