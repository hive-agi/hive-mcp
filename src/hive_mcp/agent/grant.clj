(ns hive-mcp.agent.grant
  "Wiring for capability grants: where a session's grant is recorded, how a
   caller's effective grant is found through lineage, and the two checks the
   host runs (at spawn and at tool dispatch).

   The grant DOMAIN (the subset law, attenuate, refusal) lives in the
   hive-agent addon, `hive-agent.loop.grant`. hive-mcp does not depend on
   hive-agent, so it is reached by soft resolution. Without it:
     - nobody can be given a grant (a spawn that asks for one is refused),
     - a session whose lineage carries no grant is unrestricted, as before,
     - a session whose lineage DOES carry a grant fails closed.

   Lineage here is who ASKED for each spawn (:slave/spawned-by), never the
   `parent` argument (:slave/parent), which only routes shouts. A ling whose
   chain of spawners cannot be read fails closed too (`authority`).

   The registry is a parameter (`get-slave`), so the lineage walk is pure.

   IDENTITY CAVEAT: the caller id is self-asserted by the transport until
   spawn credentials are verified (kanban IDENTITY-VERIFIED). This gate stops
   mistakes, not a hostile child."
  (:require [clojure.string :as str]
            [clojure.data.json :as json]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-mcp.extensions.soft :as ext-soft]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def slave-attr
  "Registry attribute holding a session's recorded grant (wire form)."
  :slave/grant)

(def unrestricted-attr
  "Registry attribute, true on a row whose spawn DECIDED that the session holds
   no grant. It lets the row answer for itself once its spawner's row is gone;
   without it an absent grant only means `ask the spawner`."
  :slave/unrestricted?)

(def no-authority
  "The narrowest grant (wire form): what a session is held to when its
   authority cannot be read. Readers that only take a grant (the memory seal)
   fail closed on it."
  {:tools [] :memory-read [] :memory-write [] :seal-kids [] :enclaves []
   :may-spawn? false :max-depth 0 :budget-usd 0})

(def max-lineage-depth
  "Bound on the ancestor walk, the same bound enclaves use."
  32)

;; =============================================================================
;; Domain (soft-resolved from hive-agent)
;; =============================================================================

(defn- soft [sym]
  (ext-soft/resolve-cached sym))

(defn domain
  "The grant domain fns, or nil when the hive-agent addon is not loaded."
  []
  (let [fs {:attenuate (soft 'hive-agent.loop.grant/attenuate)
            :refusal   (soft 'hive-agent.loop.grant/refusal)
            :from-wire (soft 'hive-agent.loop.grant/from-wire)
            :->wire    (soft 'hive-agent.loop.grant/->wire)}]
    (when (every? some? (vals fs)) fs)))

(defn registry-get-slave
  "The live registry port: the swarm row for `id`, or nil. Resolved late (the
   swarm registry is wired after this namespace loads); a host with no swarm
   registry reads as no row, so nothing is gated. A registry that is there and
   fails to answer throws: `authority` reads that as unreadable, never as `no
   grant`. The only effectful fn here; every check below takes the port as a
   parameter."
  [id]
  (when-let [f (soft 'hive-mcp.swarm.datascript.queries/get-slave)]
    (try (f id)
         (catch clojure.lang.ExceptionInfo e
           (when-not (:swarm/addon-missing (ex-data e))
             (throw e))))))

;; =============================================================================
;; Lineage (pure over get-slave)
;; =============================================================================

(defn slave-ids
  "Registry ids a caller may be registered under: itself, and for a spawned
   agent (`<slave-id>:<instance>`) its slave id. A coordinator lane is never
   looked up by its bare agent part, which every session shares."
  [caller-id]
  (let [agent (first (str/split caller-id #":" 2))]
    (cond-> [caller-id]
      (and (not= agent caller-id) (not (str/starts-with? agent "coordinator"))) (conj agent))))

(defn- parent-of [slave]
  (let [p (or (:slave/parent slave) (:slave/parent-id slave))
        p (if (map? p) (:slave/id p) p)]
    (when-not (str/blank? (some-> p str)) (str p))))

(defn- up-of
  "The id one step above registry row SLAVE, or nil at the top. Authority
   follows whoever asked for the spawn (:slave/spawned-by, recorded by the
   host from the request; the empty string is a root-level caller), never the
   `parent` a spawn named. Only a row that records no spawner at all is walked
   through :slave/parent."
  [slave]
  (let [spawner (:slave/spawned-by slave)]
    (if (string? spawner)
      (when-not (str/blank? spawner) spawner)
      (parent-of slave))))

(defn lineage
  "Registry rows from the caller up to its root through the recorded spawners
   (`up-of`), nearest first, the caller's own row (when it has one) first.
   Cycle-safe, bounded."
  [get-slave caller-id]
  (loop [id caller-id seen #{caller-id} acc []]
    (let [slave (some get-slave (slave-ids id))
          acc   (cond-> acc slave (conj slave))
          up    (some-> slave up-of)]
      (if (or (nil? up) (contains? seen up) (>= (count acc) max-lineage-depth))
        acc
        (recur up (conj seen up) acc)))))

(defn ling-depth?
  "True when DEPTH is the lineage depth of a ling at any level: 1 or deeper.
   The coordinator is 0, and an absent or non-integer depth is not a ling's.
   The one predicate every reader of :slave/depth uses to mean `a ling`."
  [depth]
  (and (integer? depth) (>= (long depth) 1)))

(defn ling-row?
  "True when the registry ROW sits at a ling's lineage depth (`ling-depth?`):
   a child at depth 1, a grandchild at depth 2, and so on."
  [row]
  (ling-depth? (:slave/depth row)))

(defn- coordinator-id? [id]
  (str/starts-with? (first (str/split (str/trim (str id)) #":" 2)) "coordinator"))

(defn- decided?
  "Does the row itself say what its session holds: a grant, or none?"
  [row]
  (or (some? (slave-attr row)) (true? (unrestricted-attr row))))

(defn- legacy-row?
  "A ling's row with no recorded spawner: written before :slave/spawned-by
   existed, restored from the boot snapshot (which keeps neither the spawner
   nor the grant), or made from an Emacs event. A coordinator session's row and
   a parentless row at depth 0 are roots, not lings."
  [row]
  (not (or (string? (:slave/spawned-by row))
           (and (coordinator-id? (:slave/id row)) (not (ling-row? row)))
           (and (= 0 (:slave/depth row)) (nil? (parent-of row))))))

(defn authority
  "What the registry says CALLER-ID may do, read along its recorded spawners:

     {:grant <wire>}        the nearest grant on the chain
     {:grant nil}           no grant: a coordinator, a root-level spawn, or a
                            chain that ends at one
     {:unreadable <why>}    a ling whose chain breaks (its spawner has no row,
                            the spawners loop, the registry failed) before
                            any row says what it holds

   Two flags may accompany :grant. :legacy? - a row on the way records no
   spawner and was walked through :slave/parent. :unregistered? - a caller
   that is no coordinator lane and has no row. Pure over `get-slave`."
  [get-slave caller-id]
  (let [caller (str caller-id)]
    (try
      (let [rows             (lineage get-slave caller)
            [before [found]] (split-with (complement decided?) rows)
            legacy?          (boolean (some legacy-row? before))
            up               (some-> (peek rows) up-of)]
        (cond
          found                (cond-> {:grant (slave-attr found)} legacy? (assoc :legacy? true))
          (empty? rows)        (cond-> {:grant nil}
                                 (not (coordinator-id? caller)) (assoc :unregistered? true))
          legacy?              {:grant nil :legacy? true}
          (or (nil? up)
              (coordinator-id? up)) {:grant nil}
          :else                {:unreadable (str "no grant is recorded for it, and its chain of spawners breaks at "
                                                 (pr-str up) ", which has no readable registry row")}))
      (catch Exception e
        (if (coordinator-id? caller)
          {:grant nil}
          {:unreadable (str "the swarm registry could not be read (" (ex-message e) ")")})))))

(defonce ^:private legacy-warned (atom #{}))

(defn- warn-legacy!
  "Say once per caller that its grant was looked up through :slave/parent."
  [caller-id]
  (let [[old new] (swap-vals! legacy-warned conj caller-id)]
    (when-not (= old new)
      (log/warn "[grant] a row on this caller's lineage records no spawner; its grant was read through :slave/parent"
                {:caller-id caller-id}))))

(defn recorded-grant
  "The grant CALLER-ID is held to (wire form), or nil: unrestricted. The
   nearest one along its recorded spawners (`authority`); `no-authority` when
   that cannot be read, so a caller of this fn fails closed."
  [get-slave caller-id]
  (when-not (str/blank? (some-> caller-id str))
    (let [{:keys [grant unreadable legacy?]} (authority get-slave caller-id)]
      (when legacy? (warn-legacy! (str caller-id)))
      (if unreadable no-authority grant))))

(defn spawn-refusal
  "Why a caller with this `authority` answer may not spawn at all, or nil. A
   child's grant is derived from its spawner's, so a caller whose own authority
   is unreadable, or that is no coordinator and has no row, has none to hand on.
   With CALLER-KNOWN? false (no request caller; the authority is that of the
   named parent) only an unreadable one refuses.

   A caller whose row records no spawner (:legacy?, e.g. restored from a
   snapshot that did not keep it) may spawn: its child gets what the caller's
   own row reads as, the same answer its tool calls get, whatever `parent` the
   spawn names."
  [{:keys [unreadable unregistered?]} caller-known?]
  (when-let [why (or unreadable
                     (when (and caller-known? unregistered?)
                       "it is not a coordinator session and has no registry row"))]
    (str "SPAWN DENIED: the grant of the calling agent cannot be read: " why
         ". Nothing was spawned. Naming another `parent` does not change this; ask a "
         "coordinator with `hivemind ask` to spawn it for you.")))

(defn depth-of-known
  "Lineage depth of a caller read from its registry rows, or nil when it
   cannot be told. A caller with no registry row is root-level: 0. Otherwise
   the nearest row up the chain of spawners (`up-of`) that records
   :slave/depth answers, plus the hops from the caller to it, so a rehydrated
   row without :slave/depth is derived from its chain; a coordinator lane
   counts as depth 0 with or without a row. nil: the chain ends (nobody above,
   a cycle, an unregistered non-coordinator ancestor) before a depth is found."
  [get-slave caller-id]
  (when-not (str/blank? (some-> caller-id str))
    (loop [id (str caller-id) hops 0 seen #{}]
      (let [row (some get-slave (slave-ids id))
            d   (:slave/depth row)
            up  (some-> row up-of)]
        (cond
          (integer? d)          (+ (long d) hops)
          (coordinator-id? id)  hops
          (and (nil? row) (zero? hops)) 0
          (or (nil? up) (contains? seen id) (>= hops max-lineage-depth)) nil
          :else (recur up (inc hops) (conj seen id)))))))

(defn depth-of
  "Lineage depth of a caller: `depth-of-known`; 0 for a blank caller or one
   with no registry row (a coordinator). A registered row whose depth cannot
   be derived answers 1, a ling's floor, and logs: never 0, which would read
   as the coordinator and let its children past a max-depth grant."
  [get-slave caller-id]
  (if (str/blank? (some-> caller-id str))
    0
    (or (depth-of-known get-slave caller-id)
        (do (log/warn "[grant] registered caller has no derivable lineage depth; treated as depth 1"
                      {:caller-id caller-id})
            1))))

;; =============================================================================
;; Spawn
;; =============================================================================

(defn requested-grant
  "The raw `grant` spawn parameter as a map, or why it cannot be one:
     nil / blank string          {:ok nil}   (share the parent's grant)
     a map                       {:ok m}
     a string holding a JSON object  {:ok parsed}  (a client whose cached
                                 schema predates the parameter sends text)
     anything else               {:refused message}
   Never throws."
  [requested]
  (let [shape-msg (fn [what]
                    (str "SPAWN DENIED: `grant` must be a JSON object such as "
                         "{\"tools\": [\"memory:search\"], \"may_spawn\": false}; got "
                         what ". Nothing was spawned."))]
    (cond
      (nil? requested) {:ok nil}
      (map? requested) {:ok requested}
      (string? requested)
      (if (str/blank? requested)
        {:ok nil}
        (let [parsed (try (json/read-str requested) (catch Exception _ ::unparseable))]
          (cond
            (map? parsed)            {:ok parsed}
            (= ::unparseable parsed) {:refused (shape-msg "a string that is not valid JSON")}
            :else                    {:refused (shape-msg (str "a JSON string holding "
                                                               (if (nil? parsed) "null" (.getSimpleName (class parsed)))))})))
      :else {:refused (shape-msg (.getSimpleName (class requested)))})))

(defn child-grant
  "The grant a spawn records for its child, as a decision map:

     {:grant nil}            nothing recorded anywhere and nothing asked:
                             the child is unrestricted, exactly as today.
     {:grant <wire>}         the effective grant to store and report.
     {:refused <message> :data {...}}   the spawn must not happen.

   `parent-wire` is the parent's recorded grant (nil = unrestricted),
   `requested` the raw `grant` parameter (nil = share), `child-depth` the
   depth the child will sit at. `dom` is `domain` (nil when unloaded)."
  [dom parent-wire requested child-depth]
  (cond
    (and (nil? parent-wire) (nil? requested))
    {:grant nil}

    (nil? dom)
    {:refused (str "Grants need the hive-agent addon, which is not loaded: "
                   "cannot " (if requested "honour the requested grant" "apply the parent's grant")
                   ". Nothing was spawned.")}

    :else
    (let [{:keys [attenuate refusal from-wire ->wire]} dom
          parent (from-wire parent-wire)]
      (if-let [no (refusal parent {:capability :spawn :depth child-depth})]
        {:refused (str "SPAWN DENIED by grant: " (:message no)
                       " Request it from your parent with `hivemind ask`.")
         :data    (select-keys no [:grant/missing])}
        (let [res (attenuate parent (if (map? requested) (from-wire requested) requested))]
          (if (contains? res :error)
            {:refused (str "SPAWN DENIED: " (:message res))
             :data    (dissoc res :message)}
            {:grant (->wire (:ok res))}))))))

(defn name-refusal
  "Why a ling may not be called NAME, or nil. The name is trimmed first, so
   `\" coordinator\"` is the coordinator lane it would become once stored. A
   ling calls as `<name>:<instance>` and `slave-ids` finds its row by what
   precedes the first colon, never for a coordinator lane; under any other
   name its row, and the grant on it, would not be found. Blank is no name
   (one is generated)."
  [name]
  (let [n (str/trim (str name))]
    (when (or (str/includes? n ":") (coordinator-id? n))
      (str "SPAWN DENIED: the name " (pr-str n) " cannot be used: a ling's name may not "
           "contain `:` or start with `coordinator`, because its grant is found by its "
           "name. Nothing was spawned."))))

(defn spawn-decision
  "The grant decision for a spawn ASKED-BY its spawner that names PARENT and
   asks for REQUESTED (the raw `grant` param, nil = share): {:grant wire-or-nil
   :depth n} or {:refused msg}. Shared by the `agent spawn` handler and every
   other spawn path (hive-mcp.agent.ling.spawn).

   The grant and the depth come from the lineage of ASKED-BY, never from
   PARENT, an argument the agent wrote. Only when no caller is known (ASKED-BY
   blank) does the lineage of PARENT decide. DOMAIN-FN is `domain`, called only
   when a grant is involved."
  [get-slave domain-fn asked-by parent requested]
  (let [{requested :ok shape-refusal :refused} (requested-grant requested)
        known?  (not (str/blank? (str asked-by)))
        from    (if known? asked-by parent)
        held    (if (str/blank? (str from)) {:grant nil} (authority get-slave from))
        refusal (or shape-refusal (spawn-refusal held known?))]
    (if refusal
      {:refused refusal}
      (let [held-wire   (:grant held)
            child-depth (inc (long (depth-of get-slave from)))]
        (assoc (child-grant (when (or held-wire requested) (domain-fn))
                            held-wire requested child-depth)
               :depth child-depth)))))

;; =============================================================================
;; Tool dispatch
;; =============================================================================

(def remedy-commands
  "The hivemind commands a refused child uses to ask its parent for more and
   to read the answer. The one source the always-permitted entries derive
   from, so the spellings below cannot drift apart."
  #{"ask" "messages" "respond"})

(def remedy-routes
  "Every way a caller reaches a hivemind command, as tool -> command prefix:
   the consolidated `hivemind` tool (`hivemind:ask`), and the `swarm` tool a
   ling holds, whose command carries the subdomain (`swarm:hivemind ask`)."
  {"hivemind" ""
   "swarm"    "hivemind "})

(def always-permitted
  "Tool entries no grant can take away: the path a refused child uses to ask
   its parent for more. Gating it would leave a refusal with no remedy.
   Derived from `remedy-commands` x `remedy-routes`."
  (into #{}
        (for [[tool prefix] remedy-routes
              command       remedy-commands]
          (str tool ":" prefix command))))

(defn- unreadable-text
  "The refusal of ENTRY for a ling whose authority cannot be read, WHY."
  [entry why]
  (str "REFUSED by grant - " entry "\n\nWhat this session may do cannot be read: " why
       ". The call fails closed.\nTell your coordinator with `hivemind ask`; a fresh "
       "spawn records the grant again. Do not retry another way."))

(defn call-refusal
  "nil when a call by `caller-id` to `tool`/`command` is permitted, else the
   refusal text. Decided by `authority` over `get-slave`, and `dom`. The
   6-arity takes LING?, true when the request proved that its caller was
   spawned (a verified spawn credential): such a caller with no registry row is
   refused, where an unproven one may be any outside client and passes, as
   before."
  ([dom get-slave caller-id tool command]
   (call-refusal dom get-slave caller-id tool command false))
  ([dom get-slave caller-id tool command ling?]
   (when-not (str/blank? (some-> caller-id str))
     (let [{wire :grant :keys [unreadable unregistered? legacy?]} (authority get-slave caller-id)
           why (or unreadable
                   (when (and ling? unregistered?) "it was spawned by the hive but has no registry row"))]
       (when legacy? (warn-legacy! (str caller-id)))
       (when (or why wire)
         (let [entry (if (str/blank? (some-> command name)) (str tool) (str tool ":" (name command)))]
           (when-not (contains? always-permitted entry)
             (cond
               why (unreadable-text entry why)
               (nil? dom)
               (str "REFUSED by grant - " entry ": this session holds a grant but the "
                    "hive-agent addon that evaluates grants is not loaded, so the call "
                    "fails closed.")
               :else
               (let [{:keys [refusal from-wire]} dom]
                 (when-let [no (refusal (from-wire wire) {:capability :tool :tool tool :command command})]
                   (str "REFUSED by grant - " entry "\n\n" (:message no)
                        "\n\nMissing capability: " (pr-str (:grant/missing no))
                        "\nRequest it from your parent with `hivemind ask`, naming the "
                        "capability and why you need it. Do not retry another way.")))))))))))

;; =============================================================================
;; Contracts
;; =============================================================================

;; ---------------------------------------------------------------------------
;; Contract schemas. They live in this namespace because hive-mcp.agent.* is a
;; frozen extraction prefix (hive-mcp.kernel.census): no new namespace may be
;; added under it. Every schema generates.
;; ---------------------------------------------------------------------------

(def GetSlave
  "The registry port: a callable id -> row or nil (a fn, map or keyword all work)."
  [:fn {:gen/elements [(constantly nil)]} ifn?])

(def Domain
  "The soft-resolved domain fns of the hive-agent addon (or nil when absent)."
  [:maybe [:map-of :keyword [:fn {:gen/elements [(constantly nil)]} ifn?]]])

(def RequestedGrant
  "What `grant/requested-grant` answers: the parsed map, or why it cannot be one."
  [:or
   [:map [:ok [:maybe :map]]]
   [:map [:refused :string]]])

(def ChildGrantDecision
  "What `grant/child-grant` answers: a recorded grant, or a refusal."
  [:or
   [:map [:grant :any]]
   [:map [:refused :string] [:data {:optional true} :map]]])

(def Authority
  "What `grant/authority` answers."
  [:or
   [:map [:grant [:maybe :map]]
    [:legacy? {:optional true} :boolean]
    [:unregistered? {:optional true} :boolean]]
   [:map [:unreadable :string]]])

(m/=> authority [:=> [:cat GetSlave :any] Authority])

(m/=> spawn-refusal [:=> [:cat Authority :boolean] [:maybe :string]])

(m/=> name-refusal [:=> [:cat :any] [:maybe :string]])

(m/=> spawn-decision [:=> [:cat GetSlave ifn? [:maybe :string] [:maybe :string] :any] ChildGrantDecision])

(m/=> domain [:=> [:cat] Domain])

(m/=> registry-get-slave [:=> [:cat :any] [:maybe :map]])

;; `slave-ids` splits its argument, so it is a string; the vector is [id] or
;; [id agent].
(m/=> slave-ids [:=> [:cat :string] [:vector :string]])

(m/=> lineage [:=> [:cat GetSlave :string] [:vector :map]])

;; A blank or nil caller has no grant; the wire form is a map.
(m/=> recorded-grant [:=> [:cat GetSlave :any] [:maybe :map]])

(m/=> ling-depth? [:=> [:cat :any] :boolean])

(m/=> ling-row? [:=> [:cat [:maybe :map]] :boolean])

(m/=> depth-of-known [:=> [:cat GetSlave :any] [:maybe :int]])

(m/=> depth-of [:=> [:cat GetSlave :any] :int])

(m/=> requested-grant [:=> [:cat :any] RequestedGrant])

(m/=> child-grant [:=> [:cat [:maybe :map] :any :any :any] ChildGrantDecision])

(m/=> call-refusal
      [:function
       [:=> [:cat [:maybe :map] GetSlave :any :any :any] [:maybe :string]]
       [:=> [:cat [:maybe :map] GetSlave :any :any :any :any] [:maybe :string]]])
