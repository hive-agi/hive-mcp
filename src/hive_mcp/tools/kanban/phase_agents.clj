(ns hive-mcp.tools.kanban.phase-agents
  "Per-phase agent profiles a kanban card declares: the :phase-agents field of
   a card's content map, its malli schema, and a PURE read helper a workflow
   step (wf-IR / SAA / forge belt / dag-wave) can call.

   Shape: plain data a Clojure workflow DSL can produce and reference:

     :phase-agents {:plan   {:provider :anthropic :model :opus :effort :high}
                    :review {:profile/ref :card-reviewer}
                    :deploy {:profile/ref \"20261216120000-abcdef12\"}}

   * phases are OPEN keywords: the shape is validated, never the phase name
     (a DSL may declare any step name it likes);
   * a phase value is EITHER an inline profile (:provider :model :effort
     :presets :role; every key optional, extra keys refused) OR a reference
     {:profile/ref <keyword or memory id string>} naming a profile kept
     elsewhere; the two spellings are exclusive in one value, because each is
     a closed map and the other spelling's key is then unknown;
   * provider / model / effort / role are loose-but-checked non-blank
     scalars: the DSL owns the vocabulary, this namespace checks the shape.
     A CREDENTIAL-SHAPED value is refused (`credential-shaped?`): a card's
     content is stored in plain text and rendered into every brief, so a live
     key pasted into a profile must fail loudly, not travel;
   * :presets is a non-empty vector of scalars: `nil` or `[]` declares nothing
     and is refused, like an empty profile (omit the key);
   * nothing here spawns, reads a store, or resolves a reference:
     `agent-for` answers a :profile/ref AS-IS for the caller to resolve."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-mcp.resilience.swallow :as swallow]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Credential shape
;; =============================================================================

(def credential-prefixes
  "Prefixes of the credential shapes a paste into a card profile looks like:
   provider API keys (sk-, sk-ant-), GitHub tokens (ghp_, gho_, ghu_, ghs_,
   github_pat_), Slack (xoxb-, xoxp-, xoxa-, xoxr-), AWS access key ids (AKIA),
   Google API keys (AIza), Stripe (rk_live_, sk_live_), GitLab (glpat-),
   PyPI (pypi-), npm (npm_), Hugging Face (hf_), DigitalOcean (dop_v1_),
   OpenAI/Anthropic project keys (sk-proj-). Long enough to stay a shape and
   not a word: each is checked with a minimum length below."
  ["sk-" "sk-ant-" "sk-proj-" "sk-live-" "rk_live-" "pk_live-"
   "ghp_" "gho_" "ghu_" "ghs_" "ghr_" "github_pat_"
   "xoxb-" "xoxp-" "xoxa-" "xoxr-" "xoxs-"
   "AKIA" "ASIA" "AIza" "glpat-" "pypi-" "npm_" "hf_" "dop_v1_" "shpat_"])

(defn- credential-shaped?
  "True when `s` looks like a live credential rather than a name: one of
   `credential-prefixes` followed by enough token characters to be a secret
   (8 or more), or a bearer/JWT/private-key body. Fewer characters, or a
   prefix with a word after it (sk-model), stays a name."
  [s]
  (boolean
   (and (string? s)
        (let [t (str/trim s)]
          (or (some (fn [p]
                      (and (str/starts-with? t p)
                           (>= (count t) (+ (count p) 8))
                           (re-matches #"[\w\-./+]+" t)
                           (some #(Character/isDigit ^char %) t)))
                    credential-prefixes)
              (and (>= (count t) 20) (re-matches #"ey[A-Za-z0-9_\-]{10,}\.[A-Za-z0-9_\-]{10,}\..*" t))
              (str/includes? t "-----BEGIN ")              ; a PEM body
              (re-find #"(?i)^bearer\s+\S{16,}$" t))))))

;; =============================================================================
;; Scalars
;; =============================================================================

(defn- non-blank-string?
  [s]
  (and (string? s) (not (str/blank? s))))

(defn- name-or-token?
  "A profile scalar that is a non-blank string and not credential-shaped."
  [s]
  (and (non-blank-string? s) (not (credential-shaped? s))))

(def Scalar
  "One profile value: a keyword or symbol, or a non-blank string (the form a
   JSON round-trip hands back) that is not credential-shaped. No closed
   provider enum here."
  [:or :keyword :symbol
   [:and :string
    [:fn {:error/message "must be a non-blank string"} non-blank-string?]
    [:fn {:error/message "looks like a live credential: cards store and render this in plain text"} name-or-token?]]])

(def PhaseKey
  "An open phase name: any keyword, or the non-blank string a JSON round-trip
   turns it into (normalised to a keyword on read)."
  [:or :keyword
   [:and :string [:fn {:error/message "phase name must not be blank"} non-blank-string?]]])

;; =============================================================================
;; A phase value: an inline profile, or a reference to a named profile
;; =============================================================================

(def InlineProfileKeys
  "The keys an inline agent profile may carry."
  [:provider :model :effort :presets :role])

(def Presets
  "The :presets of a profile: a NON-EMPTY vector of scalars. nil and [] are
   refused: they declare nothing (omit :presets instead)."
  [:and
   [:vector Scalar]
   [:fn {:error/message ":presets must not be empty (omit the key instead of [] or nil)"}
    #(and (vector? %) (seq %))]])

(def InlineProfile
  "An inline agent profile: every key optional, unknown keys refused, and at
   least one key present (an empty map declares nothing: omit the phase)."
  [:and
   [:map {:closed true}
    [:provider {:optional true} Scalar]
    [:model {:optional true} Scalar]
    [:effort {:optional true} Scalar]
    [:presets {:optional true} Presets]
    [:role {:optional true} Scalar]]
   [:fn {:error/message "an inline profile needs at least one of :provider, :model, :effort, :presets, :role"}
    #(and (map? %) (seq %))]])

(def RefKey
  "The one key of a profile reference."
  :profile/ref)

(def RefProfile
  "A reference to a named profile kept elsewhere (a workflow DSL profile, a
   memory id): {:profile/ref <keyword or memory id string>}, nothing else."
  [:map {:closed true} [RefKey Scalar]])

(def Profile
  "A phase value: an inline profile OR a profile reference. The two are
   exclusive: both are closed maps, so the other spelling's key is unknown."
  [:or InlineProfile RefProfile])

(def PhaseAgents
  "The :phase-agents field of a kanban card's content: a non-empty map of
   open phase keyword -> Profile."
  [:and
   [:map-of PhaseKey Profile]
   [:fn {:error/message ":phase-agents needs at least one phase (omit the field instead of an empty map)"}
    #(and (map? %) (seq %))]])

;; =============================================================================
;; Normalisation and validation
;; =============================================================================

(defn- kw-key
  "K as a keyword when it is a keyword or a non-blank string, else unchanged
   so the schema refuses it. `(keyword \"profile/ref\")` keeps the namespace."
  [k]
  (cond
    (keyword? k) k
    (non-blank-string? k) (keyword k)
    :else k))

(defn- profile-key
  "A profile map key normalised. JSON cannot carry a namespace, so the card's
   stored content loses the namespace of `:profile/ref` (it comes back as
   \"ref\"): a bare `ref` key is read as `:profile/ref`, which no inline
   profile uses, so nothing else is lost. Every other key is `kw-key`."
  [k]
  (let [kk (kw-key k)]
    (if (= :ref kk) RefKey kk)))

(defn normalize
  "PHASE-AGENTS as the schema and `agent-for` read it: the phase map and each
   profile map with keyword keys. nil for anything that is not a map. A JSON
   round-trip turns keywords into strings and drops their namespace
   ({\"plan\" {\"provider\" \"x\"}, \"review\" {\"ref\" \"y\"}}), so both
   spellings read the same: the JSON form of a profile reference is
   {\"ref\" ...}, read back as {\"profile/ref\" ...}."
  [phase-agents]
  (when (map? phase-agents)
    (into {}
          (map (fn [[k v]]
                 [(kw-key k)
                  (if (map? v)
                    (into {} (map (fn [[pk pv]] [(profile-key pk) pv]) v))
                    v)]))
          phase-agents)))

(m/=> normalize [:=> [:cat :any] [:maybe :map]])

(defn valid?
  "True when PHASE-AGENTS (keyword or JSON-roundtripped keys) is a valid
   :phase-agents value. nil is NOT valid: an absent field is `nil`, not a
   declared empty map."
  [phase-agents]
  (boolean (and (some? phase-agents) (m/validate PhaseAgents (normalize phase-agents)))))

(m/=> valid? [:=> [:cat :any] :boolean])

(defn explain
  "malli's explain of an invalid PHASE-AGENTS value, nil when valid."
  [phase-agents]
  (m/explain PhaseAgents (normalize phase-agents)))

(m/=> explain [:=> [:cat :any] [:maybe :map]])

(defn shape
  "PHASE-AGENTS normalised, or nil when it is not a valid value."
  [phase-agents]
  (when (valid? phase-agents) (normalize phase-agents)))

(m/=> shape [:=> [:cat :any] [:maybe :map]])

;; =============================================================================
;; Read helper: pure, for a workflow step to call
;; =============================================================================

(defn profile-ref?
  "True when SPEC is a profile reference ({:profile/ref x}) rather than an
   inline profile."
  [spec]
  (boolean (and (map? spec)
                (contains? (normalize spec) RefKey))))

(m/=> profile-ref? [:=> [:cat :any] :boolean])

(defn ref-of
  "The reference SPEC names ({:profile/ref x}'s x), or nil."
  [spec]
  (let [m (normalize spec)]
    (when (contains? m RefKey) (get m RefKey))))

(m/=> ref-of [:=> [:cat :any] :any])

(defn- entry-content
  "The content map of a card entry, read from `:content` or the string key
   \"content\" (a JSON-decoded entry): a map passes through; a JSON-object
   STRING is decoded with keyword keys; anything else is nil. Same rule as
   `transitions/entry-content`, kept local so this namespace stays a leaf
   (transitions requires it)."
  [card]
  (let [raw (if (contains? card :content) (:content card) (get card "content"))]
    (cond
      (map? raw) raw
      (string? raw) (let [v (swallow/attempt-ex (json/read-str raw :key-fn keyword))]
                      (when (map? v) v))
      :else nil)))

(defn declared
  "PURE: the :phase-agents map of a CARD (a kanban card map, its content map,
   or a raw field value) normalised, or nil when the card declares none.
   Keyword or string keys, JSON-roundtripped or not.

   A map that names :phase-agents at its top level is read there; else its
   :content is (a MAP, or the JSON string a store hands back); else the map
   itself is read as the field value, so `(declared {:plan {:provider :x}})`
   answers that field."
  [card]
  (let [field (cond
                (not (map? card)) nil
                (contains? card :phase-agents) (get card :phase-agents)
                (contains? card "phase-agents") (get card "phase-agents")
                (some? (:content card)) (let [c (entry-content card)]
                                          (when (map? c)
                                            (or (get c :phase-agents) (get c "phase-agents"))))
                (some? (get card "content")) (let [c (entry-content card)]
                                               (when (map? c)
                                                 (or (get c :phase-agents) (get c "phase-agents"))))
                :else card)]
    (shape field)))

(m/=> declared [:=> [:cat :any] [:maybe :map]])

(defn agent-for
  "PURE: what CARD declares for PHASE (the phase's agent spec), or nil when
   the card declares no :phase-agents, declares nothing for that phase, or
   the field is malformed.

   CARD is a kanban card (its map, whose :content may be a map or the JSON
   string a store returns), its content map, or the field itself; PHASE is a
   keyword or its string name. An inline profile answers as declared; a
   reference answers its {:profile/ref x} map as-is (resolving it is the
   caller's business). No store read, no spawn, no side effect."
  [card phase]
  (when (some? phase)
    (let [pa (declared card)]
      (when pa (get pa (kw-key phase))))))

(m/=> agent-for [:=> [:cat :any :any] :any])

(defn phases
  "PURE: the phase keys CARD declares, sorted by name; [] when none."
  [card]
  (vec (sort (keys (declared card)))))

(m/=> phases [:=> [:cat :any] [:vector :keyword]])
