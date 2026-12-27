(ns hive-mcp.extensions.tool-clash
  "Who holds an MCP tool NAME when two owners register a tool-def.

   `hive-mcp.extensions.registry` keeps every dynamically registered tool-def
   under its name in one slot, and before this namespace that slot was a plain
   last-write-wins map: a second owner's tool silently replaced the first's.
   A live reload of the agent backend did exactly that to hive-mcp's own `transcript`
   leaf (friction 20261214121319-2d502239), with no log line naming either
   owner.

   This namespace is the pure policy over that slot's claim list — one
   `{:owner owner :def tool-def}` claim per owner, in REGISTRATION order:

     1. SAME OWNER.  A reload of an owner that already holds the name replaces
        its own claim in place (`:replaced`). This is what a remount is.
     2. HOST.  The host (`host-owner`) may take any name (`:replaced`); the
        host's own name is never taken by an addon (`:conflict`). The host
        registers its own tools — the `clojure` discover fallback is one — and
        must be able to override an addon's.
     3. CORE LEAF.  A name a `:multi/core` dispatch entry already holds (a
        consolidated core tool such as `transcript`) is kept by the core: an
        addon claiming it is refused (`:conflict`), naming the core as the
        holder. The core's own tool is the first owner of that name.
     4. MERGE.  When the holder and the newcomer are both consolidated COMMAND
        tools (an :inputSchema whose \"command\" property declares an enum —
        `command-router?`), the name is shared: the claims both stand and the
        effective def routes each command to the owner whose enum lists it
        (`:merged`).
     5. FIRST OWNER.  Otherwise the first owner keeps the name and the later
        one is refused (`:conflict`).

   Every clash — merged or refused — returns a `:clash` map naming both
   owners, which the boundary logs. Values in, values out: nothing here reads
   a registry or logs."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Value objects
;; =============================================================================

(def Owner
  "Who registered a tool-def: an addon id (string or keyword), `host-owner`, or
   a dispatch owner such as :multi/core when it is the holder of the name."
  [:or :string :keyword])

(def host-owner
  "The owner a registration that names none is filed under: the host itself
   (deftool, the composite builders, the clojure discover fallback)."
  ::host)

(def ToolDef
  "A tool-def as registered. Only :name, :description, :inputSchema and :handler
   are read here."
  [:map [:name :string]])

(def Claim
  "One owner's hold on a tool name."
  [:map [:owner Owner] [:def ToolDef]])

(def Claims
  "Every claim on ONE tool name, in registration order."
  [:vector Claim])

(def Clash
  "A name two owners both asked for. :resolution says what happened:
   :kept-first, :host-override, :core-kept or :merged-commands."
  [:map
   [:tool :string]
   [:kept-owner Owner]
   [:rejected-owner Owner]
   [:resolution [:enum :kept-first :host-override :core-kept :merged-commands]]])

(def Admission
  "The answer to one registration: the claims for that name afterwards, the
   outcome, and the clash when there was one."
  [:map
   [:claims Claims]
   [:outcome [:enum :ok :replaced :merged :conflict]]
   [:clash [:maybe Clash]]])

;; =============================================================================
;; Command tools
;; =============================================================================

(defn command-enum
  "The set of command names TOOL-DEF routes on, or nil when it does not route
   on a command: an :inputSchema whose \"command\" property declares an :enum
   of strings, which is the consolidated command-tool shape (both hive-mcp's
   consolidated roots and an addon's command tool such as the agent backend's
   `transcript`). A tool whose `command` is a free string (basic-tools'
   `clojure`) is not one."
  [tool-def]
  (let [e (get-in tool-def [:inputSchema :properties "command" :enum])]
    (when (and (sequential? e) (seq e) (every? string? e))
      (set e))))

(m/=> command-enum [:=> [:cat [:maybe ToolDef]] [:maybe [:set :string]]])

(defn command-router?
  "True when TOOL-DEF routes on :command (see `command-enum`)."
  [tool-def]
  (boolean (command-enum tool-def)))

(m/=> command-router? [:=> [:cat [:maybe ToolDef]] :boolean])

(defn- routing-handler
  "A handler that sends :command to FIRST-HANDLER when FIRST-COMMANDS lists it
   and to LATER-HANDLER otherwise."
  [first-commands first-handler later-handler]
  (fn [params]
    (if (contains? first-commands (some-> (:command params) str))
      (first-handler params)
      (later-handler params))))

(m/=> routing-handler [:=> [:cat [:set :string] [:fn {:gen/elements [identity]} ifn?] [:fn {:gen/elements [identity]} ifn?]] [:fn {:gen/elements [identity]} ifn?]])

(defn merge-command-tools
  "FIRST and LATER (two consolidated command tools sharing a name) as ONE
   tool-def. The union of their commands is advertised; each command routes to
   the owner whose enum lists it, the FIRST owner winning a command both list.
   Properties are united, the first owner's winning a clashing property name.
   The description is the first's, with the later's extra commands appended so
   a caller can still discover them."
  [first-def later-def]
  (let [a-cmds   (command-enum first-def)
        b-cmds   (command-enum later-def)
        a-props  (get-in first-def [:inputSchema :properties])
        b-props  (get-in later-def [:inputSchema :properties])
        props    (-> (merge b-props a-props)
                     (assoc "command"
                            (assoc (or (get a-props "command") (get b-props "command"))
                                   :enum (vec (distinct (concat (sort a-cmds) (sort b-cmds)))))))
        required (vec (distinct (concat (get-in first-def [:inputSchema :required])
                                        (get-in later-def [:inputSchema :required]))))
        extra    (sort (remove a-cmds b-cmds))
        desc     (cond-> (str (:description first-def))
                   (seq extra) (str " Also: " (str/join ", " extra) "."))]
    (assoc first-def
           :description desc
           :consolidated (or (:consolidated first-def) (:consolidated later-def))
           :inputSchema (assoc (:inputSchema first-def)
                               :properties props
                               :required required)
           :handler (routing-handler a-cmds (:handler first-def) (:handler later-def)))))

(m/=> merge-command-tools [:=> [:cat ToolDef ToolDef] ToolDef])

(defn effective-def
  "The tool-def the slot serves for CLAIMS (registration order): the first
   claim's, folded with each later claim that is a consolidated command tool
   (`merge-command-tools`). A later claim that is NOT a command tool is
   ignored: it was refused as :conflict and never held the name. nil when
   there are no claims."
  [claims]
  (reduce (fn [acc {:keys [def]}]
            (cond
              (nil? acc) def
              (and (command-router? acc) (command-router? def))
              (merge-command-tools acc def)
              :else acc))
          nil
          claims))

(m/=> effective-def [:=> [:cat Claims] [:maybe ToolDef]])

;; =============================================================================
;; Admission — one registration against the claims the name already has
;; =============================================================================

(defn- clash [tool kept rejected resolution]
  {:tool tool :kept-owner kept :rejected-owner rejected :resolution resolution})

(m/=> clash [:=> [:cat :string Owner Owner [:enum :kept-first :host-override :core-kept :merged-commands]] Clash])

(def Opts
  "What the boundary knows that the claims do not: `:core-owner`, the owner of
   a `:multi/core` dispatch entry already holding this name (nil when none)."
  [:maybe [:map [:core-owner {:optional true} [:maybe Owner]]]])


(defn admit
  "Admit OWNER's TOOL-DEF against CLAIMS (the claims NAME already has) and
   OPTS. Returns an Admission: :claims for the name afterwards, :outcome
   (:ok | :replaced | :merged | :conflict) and the :clash when two owners
   asked for the name (nil for a plain install or a same-owner reload)."
  ([claims owner tool-def] (admit claims owner tool-def nil))
  ([claims owner tool-def {:keys [core-owner]}]
   (let [name (:name tool-def)
         holder (first claims)]
     (cond
       ;; 1. same owner reloads: its own claim is replaced in place
       (some #(= owner (:owner %)) claims)
       {:claims  (mapv #(if (= owner (:owner %)) {:owner owner :def tool-def} %) claims)
        :outcome :replaced
        :clash   nil}

       ;; 2. host takes any name; an addon never takes the host's
       (and (= owner host-owner) (seq claims))
       {:claims  [{:owner owner :def tool-def}]
        :outcome :replaced
        :clash   (clash name owner (:owner holder) :host-override)}

       (empty? claims)
       (if (and core-owner (not= owner host-owner))
         ;; 3. a consolidated core tool already holds this name
         {:claims  []
          :outcome :conflict
          :clash   (clash name core-owner owner :core-kept)}
         {:claims  [{:owner owner :def tool-def}]
          :outcome :ok
          :clash   nil})

       (= host-owner (:owner holder))
       {:claims  claims
        :outcome :conflict
        :clash   (clash name host-owner owner :kept-first)}

       ;; 4. two consolidated command tools share the name
       (and (command-router? (:def holder)) (command-router? tool-def))
       {:claims  (conj (vec claims) {:owner owner :def tool-def})
        :outcome :merged
        :clash   (clash name (:owner holder) owner :merged-commands)}

       ;; 5. first owner keeps it
       :else
       {:claims  claims
        :outcome :conflict
        :clash   (clash name (:owner holder) owner :kept-first)}))))

(m/=> admit
      [:function
       [:=> [:cat Claims Owner ToolDef] Admission]
       [:=> [:cat Claims Owner ToolDef Opts] Admission]])

;; =============================================================================
;; Withdrawal
;; =============================================================================

(defn withdraw
  "CLAIMS for a name without OWNER's claim: the withdrawal a shutdown makes.
   Every other claim stands, so a merged partner or the host keeps the name.
   A nil OWNER withdraws every claim (the name-only deregistration)."
  [claims owner]
  (if (nil? owner)
    []
    (vec (remove #(= owner (:owner %)) claims))))

(m/=> withdraw [:=> [:cat Claims [:maybe Owner]] Claims])
