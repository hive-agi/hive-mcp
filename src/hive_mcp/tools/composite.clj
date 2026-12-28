(ns hive-mcp.tools.composite
  "Build consolidated MCP tools dynamically from addon command contributions.

   Supports two modes:
   1. Pure composite (addon-only): tool has no core handlers, all commands from addons.
   2. Merged composite (core + addon): tool has canonical core handlers that addons
      can extend or override.

   Addon handlers override core handlers with the same name (addon wins).
   Re-resolves contributions on each call for hot-reload support."
  (:require [hive-mcp.extensions.registry :as ext]
            [hive-mcp.tools.cli :as cli]
            [clojure.string :as str]
            [hive-mcp.dispatch.handler :as dispatch]
            [hive-addon.registry.commands :as acmds]
            [hive-mcp.dispatch.verbs :as verbs]
            [hive-mcp.extensions.dispatch-wrap :as dispatch-wrap]
            [hive-mcp.tools.composite.default-async :as default-async]
            [hive-mcp.tools.composite.departed :as departed]
            [malli.core :as m]
            [hive-mcp.tools.core :as core]
            [hive-mcp.addons.metrics :as addon-metrics]
            [hive-mcp.tools.composite.moved :as moved]
            [taoensso.timbre :as log]
            [hive-mcp.dispatch.lazy :as lazy]
            [hive-mcp.resilience.swallow :as swallow]))

(declare contribution-summary advertised-contributions)

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Addon Contribution → Handler Map
;; =============================================================================

(defn- addon-commands->handlers
  "Convert addon command contributions to keyword->fn handler map.
   Supports both flat handlers and nested handler trees.

   Every handler is dispatched through
   hive-mcp.extensions.dispatch-wrap/wrap-addon-handler as (wrap addon-id
   handler): the registered :addon/wrap-handler extension, then the drain gate
   an unmount waits on. Outermost, each call is timed under
   [:addon/tool <addon-id> \"<tool> <command>\"] (hive-mcp.addons.metrics).

   The gate is `dispatch/handler?` and NOT `fn?`, and this is the site where
   that mattered most: `fn?` is false for a var, so a var-registered handler
   took the else branch and skipped wrapping ENTIRELY, with no throw and no
   log. A silent loss of the addon wrapper is worse than a refusal, because
   nothing downstream can tell the unwrapped handler from a wrapped one."
  [tool-name]
  (when-let [commands (acmds/get-commands tool-name)]
    (into {} (map (fn [[cmd {:keys [handler addon]}]]
                    [(keyword cmd) (if (dispatch/handler? handler)
                                     (addon-metrics/wrap-handler
                                      [:addon/tool (addon-metrics/label addon) (str tool-name " " cmd)]
                                      (dispatch-wrap/wrap-addon-handler addon handler))
                                     handler)]))
          commands)))

(defn loaded-var
  "The var SYM names when its namespace is ALREADY loaded, else nil.

   Never loads anything. The call path must not `require`: a call landing
   between a reloader's unload and load passes would load the namespace on the
   request thread and race the reloader (top-level effects run twice), and a
   namespace whose reload failed would be recompiled, and fail again, on every
   call."
  [sym]
  (when-let [the-ns (find-ns (symbol (namespace sym)))]
    (let [v (ns-resolve the-ns (symbol (name sym)))]
      (when (var? v) v))))

(m/=> loaded-var [:=> [:cat qualified-symbol?]
                  [:maybe [:fn {:gen/elements [#'clojure.core/identity #'clojure.core/inc]} var?]]])

(defn current-at
  "Where the handler at PATH in the handlers map SYM names stands RIGHT NOW,
   read through `loaded-var` (never loading) and `dispatch/current` at every
   level: {:handler h}, or {:stale reason} with reason one of
   :ns-not-loaded (the namespace is unloaded: mid-reload, or its reload failed),
   :var-missing (loaded, but no such var), :verb-missing (no handler at PATH)."
  [sym path]
  (if-not (find-ns (symbol (namespace sym)))
    {:stale :ns-not-loaded}
    (if-let [v (loaded-var sym)]
      (let [node (reduce (fn [node seg] (when (map? node) (dispatch/current (get node seg))))
                         (dispatch/current v)
                         path)]
        (if (dispatch/handler? node)
          {:handler node}
          {:stale :verb-missing}))
      {:stale :var-missing})))

(m/=> current-at [:=> [:cat qualified-symbol? [:vector :any]]
                  [:or [:map [:handler :any]]
                   [:map [:stale [:enum :ns-not-loaded :var-missing :verb-missing]]]]])

(defonce ^:private stale-logged
  ;; #{[sym path reason]} warned about and not yet recovered.
  (atom #{}))

(defn- note-staleness!
  "Log the stale fallback for [SYM PATH REASON] once; forget it when the leaf
   resolves again, so a later relapse is logged too."
  [sym path reason]
  (if reason
    (let [k [sym path reason]
          [old _] (swap-vals! stale-logged conj k)]
      (when-not (contains? old k)
        (log/warn "late-bound handler is STALE: answering from the code read at load time"
                  {:handlers sym :path path :reason reason})))
    (when (seq @stale-logged)
      (swap! stale-logged (fn [s] (into #{} (remove #(and (= sym (first %)) (= path (second %)))) s))))))

(defn stale-response
  "RESPONSE marked as answered by the handler read at load time: :stale-handler
   {:handlers :path :reason}, and a trailing notice on a string :text. Anything
   that is not an MCP response map passes through."
  [response sym path reason]
  (if (map? response)
    (cond-> (assoc response :stale-handler {:handlers (str sym) :path (mapv name path)
                                            :reason (name reason)})
      (string? (:text response))
      (update :text str "\n\n[stale handler] " sym " " (pr-str (mapv name path))
              " answered from the code loaded before the last reload (" (name reason)
              "); reload " (namespace sym) " to clear this."))
    response))

(m/=> stale-response [:=> [:cat :any qualified-symbol? [:vector :any] :keyword] :any])

(defn- late-bound
  "LEAF of the handlers map named by SYM, at PATH, as a handler that looks itself
   up when called (`current-at`, which never loads a namespace). A subtree (a
   map, or a var holding one) stays a map WITH ITS METADATA, so the tree keeps
   its shape and its verb-root declarations (::verbs/root, ::verbs/provided-by,
   ::cli/verbs), which dispatch.verbs/effective-tree folds contributed verbs
   by. A value that is not a handler is kept as it is.

   When the lookup finds no handler, the one read at load time answers, the
   response says so (`stale-response`) and the first such call per leaf logs a
   warning: serving old code silently is the defect this exists to remove."
  [sym path leaf]
  (let [node (dispatch/current leaf)]
    (cond
      (map? node)
      (with-meta (into {} (map (fn [[k v]] [k (late-bound sym (conj path k) v)])) node)
        (meta node))

      (dispatch/handler? leaf)
      (with-meta
        (fn late-bound-handler [& args]
          (let [{:keys [handler stale]} (current-at sym path)]
            (note-staleness! sym path stale)
            (if handler
              (apply handler args)
              (stale-response (apply leaf args) sym path stale))))
        (meta leaf))

      :else leaf)))


(defn lazy-resolve-handlers
  "Lazily resolve a consolidated tool's `handlers` map by fully-qualified
   symbol, triggering ns load on first access (DIP).

   Replaces the static `c-X/handlers` reference pattern in domain-root
   consolidators (project, memory, code, swarm). Drops the compile-time
   coupling between a domain root and every subdomain ns it merges in —
   moving / renaming a subdomain consolidator no longer breaks compile,
   it just yields an empty handler tree at runtime.

   The tree's SHAPE is read once, here; every handler in it resolves SYM again
   when called (`late-bound`). The link from a domain root to its subdomain is
   invisible to a namespace reload (the root has no :require on it), so a root
   holding the handlers it read at load time kept calling the old namespace's
   code after the subdomain reloaded: `project kanban plan-to-kanban` ran the
   pre-reload handler (friction 20261110235404-7305c23d).

   Only THIS call (at the root's load) may load SYM's namespace. A late-bound
   handler never does: it reads an already-loaded namespace (`loaded-var`).
   A verb the reload ADDED is not in the shape until the root itself reloads.
   When the namespace is unloaded (mid-reload, or its reload failed), the var
   is gone, or the verb was removed, the handler read at load time answers,
   logged once and marked in the response (`stale-response`).

   Resolution goes through `hive-mcp.dispatch.lazy/resolve-lazily`, the one
   path every lazy handler-tree resolver shares. `{}` when SYM's namespace is
   absent from the classpath or holds no such var. When loading THREW, the
   result is a placeholder subtree whose calls answer the failure with its
   cause and which retries the load (at most once per cooldown) on later
   calls, so the tree is never frozen empty: the first call after the cause
   is fixed dispatches, with no reload of the root."
  ([sym] (lazy-resolve-handlers sym nil))
  ([sym opts]
   (lazy/resolve-lazily sym
                        (fn [v] (some->> v dispatch/current (late-bound sym [])))
                        opts)))

(defn lazy-resolve-schema-props
  "Lazily resolve a consolidated tool's advertised inputSchema :properties by
   fully-qualified symbol of its `tool-def` (a map), its `tools` (a vector of
   tool-defs whose first entry is the root), or its `tool-defs` (a 0-arity fn
   returning that vector), triggering ns load on first access (DIP).

   Returns the properties map on success, `{}` when SYM's namespace is absent
   or holds no such var.

   The tool-def is read through `dispatch/current`, so a subdomain whose
   advertised descriptions depend on host state — its def carries a
   ::dispatch/refresh port, e.g. hive-mcp.tools.consolidated.agent's
   model/provider docs, which change once an addon installs its spawn router
   AFTER this namespace loaded — answers its CURRENT properties. The returned
   properties then carry a ::dispatch/refresh port of their own, which
   `fold-subdomain-props` sees and keeps on the root it folds into, so every
   later surface refresh reads the current descriptions too.

   Resolution goes through `hive-mcp.dispatch.lazy/resolve-lazily`, the path
   `lazy-resolve-handlers` takes, so a load that THREW is not frozen into `{}`:
   the answer is an empty map whose metadata carries the load error and the
   ::dispatch/refresh port, and reading it through `dispatch/current` retries
   the load (at most once per cooldown) and answers the recovered properties.
   `with-folded-props` keeps that port on the root tool-def it folds into.

   Sibling of `lazy-resolve-handlers`: a domain root that folds a subdomain's
   HANDLERS must fold that subdomain's PARAMS too. The MCP layer forwards only
   params the called tool declares, so an undeclared one is dropped and the
   subdomain handler runs on its default instead.

   OPTS are `resolve-lazily`'s test seams."
  ([sym] (lazy-resolve-schema-props sym nil))
  ([sym opts]
   (let [props-of (fn [var-ref]
                    (let [v       @var-ref
                          td0     (cond (fn? v)         (first (v))
                                        (sequential? v) (first v)
                                        :else           v)
                          ;; read the port off the RAW def: dispatch/current
                          ;; answers the refreshed plain map, which has no meta
                          live?   (boolean (and (map? td0)
                                                (::dispatch/refresh (meta td0))))
                          props   (or (get-in (dispatch/current td0)
                                              [:inputSchema :properties])
                                      {})]
                      (if live?
                        (let [self (volatile! nil)]
                          (vreset! self
                                   (with-meta props
                                     {::dispatch/refresh
                                      (fn []
                                        (let [p2 (or (get-in (dispatch/current td0)
                                                             [:inputSchema :properties])
                                                     {})]
                                          (if (= p2 @self) @self p2)))}))
                          @self)
                        props)))
         r        (lazy/resolve-lazily sym props-of opts)]
     (if-let [msg (lazy/load-error r)]
       (let [self (volatile! nil)
             ph   (with-meta {}
                    {::lazy/load-error msg
                     ::dispatch/refresh
                     (fn []
                       (let [c (dispatch/current r)]
                         (if (lazy/load-error c) @self c)))})]
         (vreset! self ph))
       r))))

(defn fold-subdomain-props
  "BASE tool-def with the advertised params of every subdomain SYMS names
   (`lazy-resolve-schema-props`) merged UNDER its own, so a root description
   wins, and `command` left to the root.

   The answer carries a ::dispatch/refresh port when either
     - a subdomain's load threw, or
     - a subdomain advertises params that depend on host state (its own
       ::dispatch/refresh port, e.g. hive-mcp.tools.consolidated.agent's
       model/provider descriptions, which change once an addon installs its
       spawn router AFTER this tree loaded).
   Reading the tool-def through `dispatch/current` (the tool registry does,
   for every root it advertises) re-reads every subdomain through its own
   port — each retrying a failed load at most once per cooldown — and answers
   the tool-def folded over what they advertise NOW, so tools/list carries
   the recovered params and the current descriptions with no reload of the
   root. A subdomain set that is settled at fold time (nothing failed, nothing
   live) is folded once and carries no port. OPTS are `resolve-lazily`'s test
   seams."
  ([base syms] (fold-subdomain-props base syms nil))
  ([base syms opts]
   (let [subs     (mapv #(lazy-resolve-schema-props % opts) syms)
         fold     (fn [ps]
                    (update-in base [:inputSchema :properties]
                               #(merge (dissoc (apply merge-with merge {} ps) "command") %)))
         failed?  (fn [ps] (boolean (some lazy/load-error ps)))
         ;; the port lives on the RAW subdomain props: dispatch/current answers
         ;; the refreshed plain map, which carries no meta
         live?    (fn [ps] (boolean (some #(::dispatch/refresh (meta %)) ps)))
         settled? (fn [ps] (and (not (failed? ps)) (not (live? ps))))]
     (if (settled? subs)
       (fold subs)
       (let [last* (volatile! (fold subs))]
         (with-meta @last*
           {::dispatch/refresh
            (fn []
              (let [td (fold (mapv dispatch/current subs))]
                (if (= td @last*) @last* (do (vreset! last* td) td))))}))))))

;; =============================================================================
;; Composite Handler Builder
;; =============================================================================

(defn handler-verb-names
  "The verb names HANDLER routes when it is a verb map, read through
   `dispatch/current` (a var holding a verb map counts), sorted, without the
   :_handler default route; nil for an opaque handler."
  [handler]
  (let [node (dispatch/current handler)]
    (when (map? node)
      (not-empty (vec (sort (map name (remove #{:_handler} (keys node)))))))))

(m/=> handler-verb-names [:=> [:cat :any] [:maybe [:vector :string]]])

(defn- registered-tool-verbs
  "The `command` enum of the registered standalone tool named TOOL-NAME, or
   nil. A contributed subdomain that forwards to such a tool (`code carto` ->
   the `carto` tool) routes exactly those verbs."
  [tool-name]
  (some (fn [t]
          (when (= tool-name (:name t))
            (get-in t [:inputSchema :properties "command" :enum])))
        (ext/get-registered-tools)))

(defn contributed-verbs
  "The verbs the subdomain K contributed under TOOL-NAME routes, or nil when it
   declares none. Asked, first answer wins:
     - the contribution spec's :verbs (a collection, or a 0-arity fn)
     - the keys of a verb-map :handler (read through `dispatch/current`, so a
       var holding a verb map answers too; :_handler is not a verb)
     - the command enum of a registered tool named K
   This is the ::cli/verb-oracle port an unknown-command hint consults, so a
   bare verb is offered only under the subdomains that really route it."
  [tool-name k]
  (let [cmd  (name k)
        spec (get (acmds/get-commands tool-name) cmd)
        v    (:verbs spec)]
    (or (seq (if (fn? v) (v) v))
        (seq (handler-verb-names (:handler spec)))
        (seq (registered-tool-verbs cmd)))))

(defn- registered-root-names
  "The ::cli/root-oracle port: {:names #{..} :hidden #{..}} over the advertised
   tool surface, :hidden being the roots carrying :deprecated (the visibility
   gate's mark, so tools/list leaves them out). Resolved SOFTLY because
   hive-mcp.tools.registry requires this namespace; read only when an
   unknown-command error is being built."
  []
  (let [tools (or (some-> (requiring-resolve 'hive-mcp.tools.registry/advertised-tool-defs)
                          (apply []))
                  [])
        named (filter (comp string? :name) tools)]
    {:names  (into #{} (map :name) named)
     :hidden (into #{} (comp (filter :deprecated) (map :name)) named)}))

(defn- registered-tool-props
  "The ::cli/tool-props port: the :inputSchema :properties the advertised tool
   named TOOL-NAME declares, or nil. Resolved SOFTLY, as
   `registered-root-names` is; read only when a `<command> help` is answered."
  [tool-name]
  (some (fn [t]
          (when (= tool-name (:name t))
            (get-in t [:inputSchema :properties])))
        (or (some-> (requiring-resolve 'hive-mcp.tools.registry/advertised-tool-defs)
                    (apply []))
            [])))

(defn- with-contribution-meta
  "HANDLERS with ADDON-CMDS' root keys recorded as ::cli/opaque-roots, the
   ::cli/verb-oracle port bound to TOOL-NAME's contributions, TOOL-NAME as
   ::cli/tool-name and the ::cli/root-oracle port naming the registered root
   tools (an unknown `memory cloak help` is routed to the `cloak` root)."
  [handlers tool-name addon-cmds]
  (vary-meta handlers
             #(-> %
                  (update ::cli/opaque-roots (fnil into #{}) (keys addon-cmds))
                  (assoc ::cli/verb-oracle (partial contributed-verbs tool-name)
                         ::cli/tool-name tool-name
                         ::cli/root-oracle registered-root-names
                         ::cli/tool-props (partial registered-tool-props tool-name)))))

(defn build-composite-handler
  "Build a handler fn that dispatches to contributed addon handlers only.
   Re-resolves contributions on each call so hot-reload picks up changes.
   Use build-merged-handler when core handlers exist.

   Every root is contributed, so all of them are recorded under
   ::cli/opaque-roots in the tree's metadata, beside the ::cli/verb-oracle
   port that says which verbs each one routes. A root that departed with a
   remounting addon is waited for (`departed/dispatch`)."
  [tool-name]
  (fn [params]
    (departed/dispatch tool-name
                       #(let [addon-cmds (or (addon-commands->handlers tool-name) {})]
                          (with-contribution-meta addon-cmds tool-name addon-cmds))
                       (fn [handlers p] ((cli/make-cli-handler handlers) p))
                       params)))

(defn subdomain-handler
  "Wrap INNER as the handler for SUBDOMAIN-NAME: strips the \"<subdomain> \"
   prefix off :command before calling INNER.

   A subdomain dispatches on the whole command string — `code carto search`
   reaches the subdomain owner as \"carto search\" — so the owner uses this to
   hand its inner router just \"search\". A command without the prefix is
   passed through unchanged."
  [subdomain-name inner]
  (fn [params]
    (let [full   (str (:command params))
          prefix (str subdomain-name " ")]
      (inner (assoc params :command (if (str/starts-with? full prefix)
                                      (subs full (count prefix))
                                      full))))))

;; =============================================================================
;; Command docs and addon fallback, both read from data the tool already has
;; =============================================================================

(defn specs->input-schema
  "The advertised inputSchema of a core tool whose commands are described by
   SPECS, {\"cmd\" {:summary s :params {\"p\" json-schema} :required [\"p\"]}}:
   a `command` enum of every spec plus `help`, and every param once, its
   description tagged `[cmd, ...]` with the commands that take it. The one
   source `command-docs` documents the same commands from, so the schema and
   `help` cannot drift apart.

   OPTS:
     :command-description  the `command` property's own description (every
                           root property hive-mcp owns is described; default
                           \"Operation to perform\").
     :property-order       param names advertised first, in this order (a
                           tool keeps the order it advertised before); the
                           rest follow in spec order, commands alphabetical.
   Properties are an insertion-ordered map with `command` first."
  ([specs] (specs->input-schema specs nil))
  ([specs {:keys [command-description property-order]}]
   (let [sorted  (into (sorted-map) specs)
         owners  (reduce-kv (fn [acc cmd {:keys [params]}]
                              (reduce (fn [a p] (update a (name p) (fnil conj []) cmd)) acc (keys params)))
                            {} sorted)
         spec-of (fn [p] (some (fn [[_ {:keys [params]}]]
                                 (or (get params p) (get params (keyword p))))
                               sorted))
         order   (distinct (concat (filter owners (map name property-order))
                                   (for [[_ {:keys [params]}] sorted, p (keys params)] (name p))))]
     {:type       "object"
      :properties (apply array-map
                         "command" {:type        "string"
                                    :enum        (conj (vec (keys sorted)) "help")
                                    :description (or command-description "Operation to perform")}
                         (mapcat (fn [p]
                                   [p (update (spec-of p) :description
                                              #(str "[" (str/join ", " (get owners p)) "] " %))])
                                 order))
      :required   ["command"]})))

(defn- contribution-doc
  "The CommandDoc (hive-mcp.tools.cli/CommandDoc) of addon contribution SPEC
   for command CMD of TOOL-NAME. A leaf (its `<cmd> help` answered from this
   doc) only on a tool that OPTED-IN? by declaring ::command-specs, and only
   when nothing says the command routes verbs of its own: an opaque handler
   elsewhere may answer `<cmd> help` itself, and keeps doing so."
  [tool-name cmd spec core-doc opted-in?]
  (cond-> {:summary (contribution-summary spec)
           :params  (:params spec)
           :source  (:addon spec)
           :leaf?   (and opted-in?
                         (dispatch/handler? (:handler spec))
                         (not (map? (dispatch/current (:handler spec))))
                         (nil? (contributed-verbs tool-name cmd)))}
    (:required spec) (assoc :required (:required spec))
    (:example spec)  (assoc :example (:example spec))
    (seq (:examples spec))    (assoc :examples (vec (:examples spec)))
    (seq (:exclusive spec))   (assoc :exclusive (mapv vec (:exclusive spec)))
    (seq (:conditional spec)) (assoc :conditional (vec (:conditional spec)))
    core-doc         (assoc :replaces "core"
                            :required (or (:required spec) (:required core-doc)))))

(defn command-docs
  "{\"cmd\" CommandDoc} for every command TOOL-NAME routes that something
   documents: the core commands from the ::command-specs CANONICAL carries in
   its metadata (the map `specs->input-schema` builds the schema from, or the
   var holding it), and every contributed command from its contribution spec
   (:summary/:description, :params, optional :required/:example), the same
   data `build-merged-tool` advertises. A contribution that overrides a core
   command says so (:replaces). Read by hive-mcp.tools.cli's documented
   `help` through the ::cli/command-docs port."
  [tool-name canonical]
  (let [specs (dispatch/current (::command-specs (meta canonical)))
        core  (into {}
                    (for [[cmd s] specs]
                      [cmd (assoc s :source "core" :leaf? true)]))
        addon (into {}
                    (for [[cmd spec] (advertised-contributions (acmds/get-commands tool-name))]
                      [cmd (contribution-doc tool-name cmd spec (get core cmd) (map? specs))]))]
    (merge core addon)))

(defn response-text
  "The text of a handler RESPONSE: its :text, else its :content text items
   joined; \"\" for anything else."
  [response]
  (cond
    (string? (:text response)) (:text response)
    (sequential? (:content response))
    (str/join "\n" (keep #(when (string? (:text %)) (:text %)) (:content response)))
    :else ""))

(defn response-error?
  "True when RESPONSE is an MCP error answer (:isError)."
  [response]
  (boolean (and (map? response) (:isError response))))

(defn- with-text
  "RESPONSE with F applied to its text: the :text, else the first :content
   text item, else a :content item holding (f \"\") is added."
  [response f]
  (cond
    (string? (:text response)) (update response :text f)
    (sequential? (:content response))
    (let [i (first (keep-indexed (fn [i c] (when (string? (:text c)) i)) (:content response)))]
      (if i
        (update-in response [:content i :text] f)
        (update response :content (fnil conj []) {:type "text" :text (f "")})))
    :else {:type "text" :text (f "") :isError (response-error? response)}))

(defn fallback-answer
  "The answer for an addon command that answered ADDON-RESULT where POLICY
   ({:addon-failed? pred :backend label :core-backend label :next-steps str})
   lets the core handler stand in: ADDON-RESULT untouched when it is not a
   backend failure; else the core's answer, CALLED via CORE, prefixed with what
   failed and which backend served; and when the core fails too, one error
   naming both failures and what the caller can do instead. Pure apart from
   calling CORE."
  [cmd addon-result core policy]
  (let [{:keys [addon-failed? backend core-backend next-steps]} policy]
    (if-not (and (response-error? addon-result)
                 (boolean (swallow/attempt (addon-failed? addon-result))))
      addon-result
      (let [addon-text  (str/trim (response-text addon-result))
            core-result (try (core) (catch Exception e (core/mcp-error (str "threw: " (ex-message e)))))]
        (if (response-error? core-result)
          (core/mcp-error
           (str "`" cmd "` failed on every backend.\n"
                "1. " (or backend "addon backend") ": " addon-text "\n"
                "2. fallback " (or core-backend "core backend") ": "
                (str/trim (response-text core-result))
                (when next-steps (str "\nWhat you can do instead: " next-steps))))
          (with-text core-result
            #(str "[fallback] The " (or backend "addon backend") " failed (" addon-text
                  "). Answered by the " (or core-backend "core backend") ".\n\n" %)))))))

(defn- wrap-addon-fallbacks
  "HANDLERS with every addon command that overrides a core command CANONICAL
   routes, and for which CANONICAL's ::fallback metadata declares a policy,
   wrapped so a backend failure of the addon is answered by the core handler
   (`fallback-answer`). ADDON-SPECS are the raw contribution specs, consulted
   only for which commands an addon owns."
  [handlers canonical addon-specs]
  (let [policies (dispatch/current (::fallback (meta canonical)))]
    (if-not (and (map? policies) (seq addon-specs))
      handlers
      (reduce-kv
       (fn [hs k policy-ref]
         (let [policy (dispatch/current policy-ref)
               cmd   (name k)
               addon (get hs k)
               core  (get canonical k)]
           (if (and (contains? addon-specs cmd) (dispatch/handler? addon) (dispatch/handler? core))
             (assoc hs k (fn addon-with-core-fallback [params]
                           (fallback-answer cmd (addon params) #(core params) policy)))
             hs)))
       handlers policies))))

(defn effective-handlers
  "The handler tree TOOL-NAME dispatches on right now: CANONICAL-HANDLERS merged
   with the commands addons have contributed under TOOL-NAME (addon wins).
   Re-resolved on every call, so a contribution registered later is visible.

   CANONICAL-HANDLERS may be the map itself or the VAR that holds it, and
   passing the var is what makes the core half of the tree reloadable too.
   Before this arm the addon half was re-resolved per call while the core half
   was whatever map existed when the consolidated namespace last loaded — so a
   reload of a leaf handler namespace reached dispatch only if the consolidated
   namespace above it happened to reload as well. `dispatch/current` is read
   HERE, at call time, and never hoisted: reading it at build time is the
   value-capture this exists to undo (20260817195749-0d407e9c).

   Contributed root keys are recorded under ::cli/opaque-roots in the returned
   map's METADATA: a contributed handler receives the whole :command and routes
   the remainder itself, so this tree cannot enumerate what lives beneath it.
   The ::cli/verb-oracle port beside it answers which verbs each opaque root,
   core or contributed, routes (`contributed-verbs`). The map value itself is
   identical to the plain merge."
  [tool-name canonical-handlers]
  (let [canonical (dispatch/current canonical-handlers)
        addon-cmds (addon-commands->handlers tool-name)]
    (-> (merge canonical addon-cmds)
        (wrap-addon-fallbacks canonical (acmds/get-commands tool-name))
        (with-contribution-meta tool-name (or addon-cmds {}))
        ;; Documented help is opt-in: only a core tree that declares its
        ;; ::command-specs gets the ::cli/command-docs port. Every other tool
        ;; keeps the bare `format-help` listing, contributions included.
        (cond-> (contains? (meta canonical) ::command-specs)
          (vary-meta assoc ::cli/command-docs #(command-docs tool-name canonical))))))

(defn build-merged-handler
  "Build a handler fn that merges core handlers with addon contributions.
   Addon handlers override core handlers with the same name (addon wins).
   Re-resolves addon contributions on each call for hot-reload.

   canonical-handlers: keyword->fn map (or nested tree) from a consolidated
   tool, or — preferred in this repo — the VAR holding it. The var spelling is
   what makes the CORE half of the tree reload-transparent: the returned
   closure then holds an indirection rather than a snapshot of the map, so a
   reload reaches dispatch without the consolidated namespace having to be
   reloaded in the same pass. See `effective-handlers`.

   tool-name: string name used for addon contribution lookup. A root that
   departed with a remounting addon is waited for (`departed/dispatch`).

   Optional coerce-schema: passed through to cli/make-cli-handler."
  ([tool-name canonical-handlers]
   (build-merged-handler tool-name canonical-handlers nil))
  ([tool-name canonical-handlers coerce-schema]
   (fn [params]
     (departed/dispatch tool-name
                        #(effective-handlers tool-name canonical-handlers)
                        (fn [handlers p] ((cli/make-cli-handler handlers coerce-schema) p))
                        params))))

;; =============================================================================
;; Composite Tool Definition Builder
;; =============================================================================

(defn build-composite-tool
  "Build a consolidated tool definition from addon contributions only.
   description-prefix: e.g. \"Code analysis\"
   Returns tool-def map identical in shape to other consolidated tools."
  [tool-name description-prefix]
  (let [commands (acmds/get-commands tool-name)
        cmd-names (vec (sort (keys commands)))
        all-params (apply merge-with merge (map :params (vals commands)))
        handler (build-composite-handler tool-name)]
    {:name tool-name
     :consolidated true
     :composite true
     :description (str description-prefix ": "
                       (str/join ", " cmd-names)
                       ". Use command='help' to list all.")
     :inputSchema {:type "object"
                   :properties (merge
                                {"command" {:type "string"
                                            :enum (conj cmd-names "help")
                                            :description (str tool-name " operation to perform")}}
                                all-params)
                   :required ["command"]}
     :handler handler}))

(defn- union-property
  "Fold an addon's schema property onto the core's under the same name.
   Equal specs collapse to one; different specs become an anyOf carrying both,
   descriptions joined, so a core `tasks` of [{file task}] and an addon's
   [string] can coexist without either side losing its shape. A plain
   merge here would let the addon silently retype a core parameter."
  [core addon]
  (cond
    (nil? core)      addon
    (nil? addon)     core
    (= core addon)   core
    :else
    (let [variants (fn [p] (if (and (map? p) (:anyOf p)) (:anyOf p) [p]))
          alts     (vec (distinct (concat (variants core) (variants addon))))
          descs    (->> [core addon] (map :description) (remove str/blank?) distinct)]
      (cond-> {:anyOf alts}
        (seq descs) (assoc :description (str/join " | " descs))))))

(def ^:private max-summary-chars 200)

(defn contribution-summary
  "One-line purpose of a command contribution SPEC: its :summary, else the
   first line of its :description, capped at `max-summary-chars`; nil when
   it declares neither."
  [{:keys [summary description]}]
  (let [s (or (when-not (str/blank? summary) summary)
              (when-not (str/blank? description) (first (str/split-lines description))))]
    (when-not (str/blank? s)
      (let [s (str/trim s)]
        (if (> (count s) max-summary-chars)
          (str (subs s 0 (dec max-summary-chars)) "…")
          s)))))

(def ^:private deprecated-summary-prefix
  "The summary prefix that marks a contribution deprecated when its spec
   carries no :deprecated flag. hive-cloak's legacy memory spellings
   (seal-status, enclave-on, work-handoff-*, ...) declare themselves this way
   and nothing else, so the prefix is the only signal readable without
   changing that addon. Compared case-insensitively."
  "deprecated:")

(defn deprecated-contribution?
  "True when contribution SPEC is deprecated: it routes, but is not advertised.
   The structured :deprecated key wins whenever present (true, or a string
   naming the replacement; false keeps it advertised whatever its summary
   says); without it, a summary that starts with `Deprecated:` marks it."
  [spec]
  (if (contains? spec :deprecated)
    (boolean (:deprecated spec))
    (boolean (some-> (contribution-summary spec)
                     str/lower-case
                     (str/starts-with? deprecated-summary-prefix)))))

(defn advertised-contributions
  "ADDON-CMDS without the deprecated contributions (`deprecated-contribution?`):
   the part of a tool's contributions its description and `command` enum
   advertise. Routing reads the full set (effective-handlers), so a caller
   still using a deprecated spelling keeps working."
  [addon-cmds]
  (into {} (remove (comp deprecated-contribution? val)) addon-cmds))

(defn contributed-commands-text
  "ADDON-CMDS (command name -> contribution spec) as one sentence for a tool
   description: every ADVERTISED contributed command with its one-line purpose.
   Deprecated contributions are left out (`advertised-contributions`): they
   still route, but a client should not pay description bytes for spellings
   it is told not to use. Only the root they moved to is named, one short line
   per root (`moved/moved-commands-text`). nil when nothing is left to say."
  [addon-cmds]
  (let [advertised (advertised-contributions addon-cmds)
        sentence   (when (seq advertised)
                     (let [s (str "Addon-contributed (`<name> help` lists a subdomain's verbs): "
                                  (str/join "; " (for [[cmd spec] (sort-by key advertised)]
                                                   (if-let [s (contribution-summary spec)]
                                                     (str cmd " - " s)
                                                     (str cmd)))))]
                       (if (str/ends-with? s ".") s (str s "."))))
        moved-line (moved/moved-commands-text
                    (for [[cmd spec] addon-cmds
                          :when (deprecated-contribution? spec)]
                      [cmd (if (string? (:deprecated spec)) (:deprecated spec) (contribution-summary spec))]))]
    (some->> [sentence moved-line] (remove nil?) seq (str/join " "))))

(defn contributed-command-names
  "Every command string ADDON-CMDS (command name -> contribution spec) makes
   callable, sorted: each command name, and for a contribution whose :handler
   is a verb map, each `<command> <verb>` too. The verbs are what a caller
   actually sends (`ship land`, `belt scan`); an enum holding only the
   subdomain name would refuse every one of them.

   The handler is read through `dispatch/current`, as routing reads it: a verb
   map registered as a VAR routes its verbs, so it advertises them too. The
   :_handler key is the subtree's default route, not a verb, and is never
   advertised as `<command> _handler`."
  [addon-cmds]
  (vec (sort (distinct
              (for [[cmd spec] addon-cmds
                    command (cons cmd (map #(str cmd " " %) (handler-verb-names (:handler spec))))]
                command)))))

(defn fold-verb-contributions
  "TOOL-DEF with the verbs contributed through hive-mcp.dispatch.verbs folded
   into its advertised surface. The roots read are the tool-def's
   :verb-roots, else its own :name. For the root named like the tool itself
   the contributed verb names join the `command` enum (when it has one);
   for a folded root (`<root> <verb>` under a domain tool) the enum gains
   `<root> <verb>` likewise. Every contributed :params joins the properties
   through `union-property`, so a contribution never silently retypes a core
   param. Unchanged when nothing was contributed."
  [tool-def]
  (let [tool-name (:name tool-def)
        roots     (or (seq (:verb-roots tool-def)) [tool-name])
        params    (apply merge-with union-property
                         (keep verbs/contributed-params roots))
        names     (for [r roots
                        v (verbs/contributed-verb-names r)]
                    (if (= r tool-name) v (str r " " v)))
        core-enum (get-in tool-def [:inputSchema :properties "command" :enum])]
    (cond-> tool-def
      (and (seq core-enum) (seq names))
      (assoc-in [:inputSchema :properties "command" :enum]
                (vec (sort (distinct (concat core-enum names)))))

      (seq params)
      (update-in [:inputSchema :properties]
                 #(merge-with union-property % params)))))

(defn build-merged-tool
  "Fold the current addon contributions to TOOL-NAME into a consolidated
   tool-def's advertised surface: every contributed command's :params joins
   the inputSchema properties, the `command` enum (when the core declares
   one) grows the contributed command names, and the description gains one
   line naming each contributed command with its purpose
   (`contributed-commands-text`). Verb-level contributions
   (hive-mcp.dispatch.verbs) fold in too, through `fold-verb-contributions`.
   The commands a contribution declares :default-async join
   :default-async-commands (`default-async/fold`).
   Returns the tool-def unchanged when nothing has been contributed.

   Deprecated contributions (`deprecated-contribution?`) are left out of the
   DESCRIPTION only. They stay in the `command` enum and keep their :params:
   a client that validates arguments against the schema, or constrains its
   decoding to the enum, would otherwise refuse an old spelling before it
   ever reached routing, and a deprecated alias exists precisely so that
   spelling keeps working until it is removed.

   Routing already folded contributions in (effective-handlers); this is the
   SCHEMA half. The MCP layer forwards only the params a tool declares, so a
   contributed verb whose params are absent here is reachable but cannot
   receive its own arguments. Applied from server.routes/make-tool on every
   (re)build of the tool table, so a late contribution reaches the schema the
   moment the reactive surface refreshes it.

   The enum is extended only when the core has one: a root whose `command` is
   free text (the swarm root routes by subdomain prefix) must not acquire an
   enum made of addon names alone, which would refuse every core command."
  [core-tool-def]
  (let [tool-name       (:name core-tool-def)
        addon-cmds      (acmds/get-commands tool-name)
        addon-cmd-names (contributed-command-names addon-cmds)
        addon-params    (apply merge-with union-property
                               (keep :params (vals (or addon-cmds {}))))
        core-enum       (get-in core-tool-def [:inputSchema :properties "command" :enum])]
    (fold-verb-contributions
     (if (empty? addon-cmds)
       core-tool-def
       (cond-> (default-async/fold core-tool-def addon-cmds)
         (seq core-enum)
         (assoc-in [:inputSchema :properties "command" :enum]
                   (vec (sort (distinct (concat core-enum addon-cmd-names)))))

         (seq addon-params)
         (update-in [:inputSchema :properties]
                    #(merge-with union-property % addon-params))

         true
         (update :description #(str/join " " (remove str/blank? [% (contributed-commands-text addon-cmds)])))

         true
         (assoc :composite true))))))

(defn discoverability-gaps
  "Every way the addon contributions to CORE-TOOL-DEF's tool fail the
   discoverability contract, as [{:tool :command :addon :gap :verb?}], empty
   when an agent holding only the advertised schema can find and consume every
   contributed command.

   The universe is the MOUNTED contribution handlers (hive-addon's command
   registry, each verb map read through `dispatch/current`), never the
   advertised schema it is checked against. Gaps:
     :no-summary         an advertised contribution with neither :summary nor
                         :description, so the description names it bare
     :no-help            a verb-map handler with no `help` verb and no
                         :_handler, so `<command> help` cannot answer
     :not-in-description an advertised contribution the merged description
                         does not name
     :unadvertised-verb  a routed `<command> <verb>` missing from the merged
                         `command` enum (only when the core declares one)
   Deprecated contributions are exempt from the description checks: they are
   routed on purpose without being advertised."
  [core-tool-def]
  (let [tool-name (:name core-tool-def)
        cmds      (acmds/get-commands tool-name)
        merged    (build-merged-tool core-tool-def)
        desc      (str (:description merged))
        enum      (some-> (get-in merged [:inputSchema :properties "command" :enum]) set)
        gap       (fn [cmd spec g & [verb]]
                    (cond-> {:tool tool-name :command cmd :addon (:addon spec) :gap g}
                      verb (assoc :verb verb)))]
    (vec
     (for [[cmd spec] (sort-by key cmds)
           :let [verbs (handler-verb-names (:handler spec))
                 node  (dispatch/current (:handler spec))
                 adv?  (not (deprecated-contribution? spec))]
           g     (concat
                  (when (and adv? (nil? (contribution-summary spec)))
                    [(gap cmd spec :no-summary)])
                  (when (and (map? node) (not (contains? node :help)) (not (contains? node :_handler)))
                    [(gap cmd spec :no-help)])
                  (when (and adv? (not (str/includes? desc cmd)))
                    [(gap cmd spec :not-in-description)])
                  (when enum
                    (for [v verbs :when (not (contains? enum (str cmd " " v)))]
                      (gap cmd spec :unadvertised-verb v))))]
       g))))

;; =============================================================================
;; Handler Map for Registry Introspection
;; =============================================================================

(defn build-composite-handlers
  "Build handler map for registry introspection (consolidated-handler-maps).
   Returns keyword->fn map compatible with cli/extract-commands."
  [tool-name]
  (let [commands (acmds/get-commands tool-name)]
    (into {:help (fn [_] {:type "text" :text "help"})}
          (map (fn [[cmd {:keys [handler]}]]
                 [(keyword cmd) handler])
               commands))))

(defn build-merged-handlers
  "Build handler map merging core + addon for registry introspection.
   canonical-handlers: keyword->fn map from a consolidated tool, or the VAR
   that holds it — resolved here, at call time, for the same reason
   `effective-handlers` resolves it."
  [tool-name canonical-handlers]
  (let [canonical  (dispatch/current canonical-handlers)
        addon-cmds (addon-commands->handlers tool-name)]
    (if addon-cmds
      (merge canonical addon-cmds)
      canonical)))

;; =============================================================================
;; Batch Builder
;; =============================================================================

(defn build-all-composite-tools
  "Build tool definitions for tool names that (a) have addon contributions and
   (b) are explicitly listed in `descriptions`. The descriptions map acts as a
   whitelist — tools not listed keep their core consolidated tool-def (and
   pick up addon commands via merge semantics in `build-merged-handler`).

   Without this filter, addon-only composites silently overwrite tools like
   `memory` whose 41 canonical verbs would disappear from dispatch — leaving
   only addon-contributed verbs callable."
  [descriptions]
  (vec (for [tool-name (acmds/contributed-tool-names)
             :when (contains? descriptions tool-name)
             :let [desc (get descriptions tool-name)]]
         (build-composite-tool tool-name desc))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ToolDef
  "A consolidated MCP tool definition. Open: callers attach more keys."
  [:map
   [:name :string]
   [:description {:optional true} [:maybe :string]]
   [:inputSchema {:optional true} :map]
   [:handler {:optional true} core/ToolHandler]])

(def CanonicalHandlers
  "A core handler tree, or the VAR holding it (the reload-transparent spelling)."
  [:fn {:gen/elements [{} {:status (fn [_] {:type "text" :text "ok"})}]
        :error/message "must be a handler map or a var holding one"}
   #(or (nil? %) (map? %) (var? %))])

(def ContributionSpec
  "One addon command contribution: its handler and the docs it advertises.
   :deprecated (true, or a string naming the replacement) keeps it routed but
   leaves it out of the tool description (`deprecated-contribution?`)."
  [:map
   [:handler {:optional true} :any]
   [:summary {:optional true} [:maybe :string]]
   [:description {:optional true} [:maybe :string]]
   [:deprecated {:optional true} [:maybe [:or :boolean :string]]]
   [:params {:optional true} [:maybe :map]]])

(m/=> deprecated-contribution? [:=> [:cat [:maybe ContributionSpec]] :boolean])

(m/=> advertised-contributions
      [:=> [:cat [:maybe [:map-of :string ContributionSpec]]] [:map-of :string ContributionSpec]])

(m/=> lazy-resolve-handlers
      [:function
       [:=> [:cat :symbol] :map]
       [:=> [:cat :symbol [:maybe :map]] :map]])

(m/=> lazy-resolve-schema-props
      [:function
       [:=> [:cat :symbol] :map]
       [:=> [:cat :symbol [:maybe :map]] :map]])

(m/=> fold-subdomain-props
      [:function
       [:=> [:cat :map [:sequential :symbol]] :map]
       [:=> [:cat :map [:sequential :symbol] [:maybe :map]] :map]])

(m/=> contributed-verbs [:=> [:cat :string [:or :keyword :string :symbol]]
                         [:maybe [:sequential :any]]])

(m/=> build-composite-handler [:=> [:cat :string] core/ToolHandler])

(m/=> subdomain-handler [:=> [:cat :string core/ToolHandler] core/ToolHandler])

(m/=> effective-handlers [:=> [:cat :string CanonicalHandlers] [:maybe :map]])

(def CommandSpecs
  "Core commands as data: {\"cmd\" {:summary s :params {\"p\" json-schema}
   :required [\"p\"]}}, the source of `specs->input-schema` and `command-docs`."
  [:map-of :string
   [:map
    [:summary {:optional true} [:maybe :string]]
    [:params {:optional true} [:maybe [:map-of :string [:map-of :keyword :any]]]]
    [:required {:optional true} [:maybe [:sequential :string]]]
    [:examples {:optional true} [:maybe [:sequential :string]]]
    [:exclusive {:optional true} [:maybe [:sequential [:sequential :string]]]]
    [:conditional {:optional true} [:maybe [:sequential cli/ConditionalBound]]]]])

(def FallbackPolicy
  "How an addon command falls back to the core handler (`fallback-answer`)."
  [:map
   [:addon-failed? [:fn {:gen/elements [(constantly true) (constantly false)]} ifn?]]
   [:backend {:optional true} [:maybe :string]]
   [:core-backend {:optional true} [:maybe :string]]
   [:next-steps {:optional true} [:maybe :string]]])

(def ToolResponse
  "A handler answer as `response-text` / `response-error?` / `fallback-answer`
   read it: usually an MCP response map, but any value is tolerated (a
   non-map has no text and is no error)."
  :any)

(m/=> specs->input-schema
      [:function
       [:=> [:cat CommandSpecs] :map]
       [:=> [:cat CommandSpecs [:maybe [:map
                                        [:command-description {:optional true} [:maybe :string]]
                                        [:property-order {:optional true} [:maybe [:sequential :string]]]]]]
        :map]])

(m/=> command-docs [:=> [:cat :string CanonicalHandlers] [:map-of :string cli/CommandDoc]])

(m/=> response-text [:=> [:cat ToolResponse] :string])

(m/=> response-error? [:=> [:cat ToolResponse] :boolean])

(m/=> fallback-answer
      [:=> [:cat :string ToolResponse
            [:fn {:gen/elements [(constantly {:type "text" :text "core"})]} ifn?]
            FallbackPolicy]
       ToolResponse])

(m/=> build-merged-handler
      [:function
       [:=> [:cat :string CanonicalHandlers] core/ToolHandler]
       [:=> [:cat :string CanonicalHandlers [:maybe :map]] core/ToolHandler]])

(m/=> build-composite-tool [:=> [:cat :string [:maybe :string]] ToolDef])

(m/=> contribution-summary [:=> [:cat [:maybe ContributionSpec]] [:maybe :string]])

(m/=> contributed-commands-text
      [:=> [:cat [:maybe [:map-of :string ContributionSpec]]] [:maybe :string]])

(m/=> contributed-command-names
      [:=> [:cat [:maybe [:map-of :string ContributionSpec]]] [:vector :string]])

(m/=> fold-verb-contributions [:=> [:cat ToolDef] ToolDef])

(m/=> build-merged-tool [:=> [:cat ToolDef] ToolDef])

(m/=> discoverability-gaps
      [:=> [:cat ToolDef]
       [:vector [:map [:tool :string] [:command :string] [:addon :any]
                 [:gap [:enum :no-summary :no-help :not-in-description :unadvertised-verb]]
                 [:verb {:optional true} :string]]]])

(m/=> build-composite-handlers [:=> [:cat :string] [:map-of :keyword :any]])

(m/=> build-merged-handlers [:=> [:cat :string CanonicalHandlers] [:maybe :map]])

(m/=> build-all-composite-tools [:=> [:cat [:maybe :map]] [:vector ToolDef]])