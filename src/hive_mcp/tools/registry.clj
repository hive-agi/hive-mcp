(ns hive-mcp.tools.registry
  "MCP tool definitions registry — aggregates consolidated tool definitions.

   Domain-grouped tool roots: code, swarm, memory, project, fs, git, web, preset, multi.
   Core subdomains are statically defined. Addon subdomains injected at runtime (OCP).

   The advertised surface is shrunk to <=10 roots via a visibility gate
   (apply-visibility-gate + config [:tool-roots :visible]): non-allowlisted
   tools are marked :deprecated so tools/list hides them while tools/call
   keeps them callable (back-compat)."
  ;; The two consolidated namespaces below are loaded for their REGISTRATION
  ;; side effect: each registers its handlers at load time and multi routing
  ;; resolves them by name, so nothing here calls them through their alias.
  ;; Excluded by name rather than by switching the linter off, so a genuinely
  ;; dead require in this ns still reports. The domain namespaces that used to
  ;; be listed here are declared in resources/hive-mcp/tool-contributions.edn
  ;; and resolved at load instead of required.
  {:clj-kondo/config
   '{:linters
     {:unused-namespace
      {:exclude [hive-mcp.tools.consolidated.hivemind
                 hive-mcp.tools.consolidated.config
                 hive-mcp.tools.composite]}}}}
  (:require [hive-mcp.channel.core :as channel]
   ;; Domain-grouped tool roots
            [hive-mcp.tools.consolidated.code :as c-code]
            [hive-mcp.tools.consolidated.swarm :as c-swarm]
            [hive-mcp.tools.consolidated.project :as c-project]
            [hive-mcp.tools.consolidated.fs :as c-fs]
            [hive-mcp.tools.consolidated.web :as c-web]
            [hive-mcp.tools.consolidated.multi :as c-multi]
   ;; Keep old modules loaded for backward compat (multi routing)
            [hive-mcp.tools.consolidated.hivemind :as c-hivemind]
            [hive-mcp.tools.consolidated.config :as c-config]
            [hive-mcp.tools.events.core :as c-events]
            [hive-mcp.tools.composite :as composite]
            [hive-mcp.extensions.registry :as ext]
            [taoensso.timbre :as log]
            [hive-mcp.tools.consolidated.hot :as c-hot]
            [hive-mcp.spi.contributions :as contrib]
            [hive-mcp.tools.schema-keys :as schema-keys]
            [hive-mcp.tools.async-params :as async-params]
            [hive-spi.tool.contract :as tool-contract]
            [malli.core :as m]
            [hive-spi.swarm.guards :as guards]
            [hive-mcp.addons.core :as addons]
            [hive-mcp.dispatch.handler :as dispatch]
            [hive-mcp.resilience.swallow :as swallow]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; 9 Domain-Grouped Tool Roots
;; =============================================================================

(defn absorbed-root-names
  "Read absorbed tool names from config.edn :tool-roots :absorbed.
   These are addon tool names that should not appear as standalone roots
   because they are contributed as subcommands to domain roots instead.
   Returns a set, #{} when unconfigured or unreadable."
  []
  (try
    (let [cfg ((requiring-resolve 'hive-mcp.config.core/get-global-config))
          names (get-in cfg [:tool-roots :absorbed])]
      (cond
        (set? names) names
        (sequential? names) (set names)
        :else #{}))
    (catch Exception _ #{})))

;; =============================================================================
;; Visibility gate (surface-shrink without breaking back-compat)
;;
;; tools/list (server.registration) hides :deprecated tools, while
;; tools/call still dispatches them. So marking a tool :deprecated removes
;; it from the discovered surface yet keeps it callable by its old name.
;; We use an allowlist (config.edn [:tool-roots :visible]) of root tool
;; names that stay visible; everything else is gated to :deprecated.
;; =============================================================================

(defn visible-root-names
  "Allowlist of tool names that remain visible in tools/list.
   Read from config.edn [:tool-roots :visible]. Returns a set, or nil
   when unconfigured — nil means NO gating (current/legacy behavior)."
  []
  (swallow/attempt-ex (let [cfg   ((requiring-resolve 'hive-mcp.config.core/get-global-config))
          names (get-in cfg [:tool-roots :visible])]
      (cond
        (set? names)        names
        (sequential? names) (set names)
        :else               nil))))

(defn apply-visibility-gate
  "Mark every tool whose :name is NOT in the visible allowlist as
   `:deprecated true`. Deprecated tools stay callable (tools/call) but are
   hidden from tools/list. Pure over the tool-def seq: preserves order,
   handlers, and any pre-existing :deprecated flag; NEVER drops a tool.

   When `visible` is nil/empty, returns the tools unchanged (no gating)."
  ([tools] (apply-visibility-gate tools (visible-root-names)))
  ([tools visible]
   (if (seq visible)
     (mapv (fn [t]
             (if (contains? visible (:name t))
               t
               (assoc t :deprecated true)))
           tools)
     (vec tools))))

(def tool-manifest-resource
  "Classpath resource naming the consolidated tool domains still shipped
   inside core."
  "hive-mcp/tool-contributions.edn")

(defonce ^:private manifest-loaded
  ^{:doc "Outcome of the one manifest load, for diag/tests. Resolving a
          domain's symbol is what loads it, and loading is what registers its
          handlers, so this happens once at namespace load."}
  (delay (contrib/load-manifest! tool-manifest-resource
                                 {:resolve-keys #{:load :tool-defs}
                                  :required-key :load})))

(defn loaded-tool-domains
  "{:contributed [key ...] :absent [key ...]} for the in-core tool manifest.
   An absent key is a domain that has left for its addon."
  []
  (get @manifest-loaded :tools {}))

(defn- defs-of
  "Tool defs behind a contributed :tool-defs value: a var is dereferenced, a
   fn is called (the memory root builds its registry-backed enum at
   advertisement time), a vector is itself."
  [x]
  (let [v (if (var? x) @x x)]
    (if (fn? v) (v) v)))

(defn contributed-roots
  "Tool roots contributed by the in-core domains, in manifest order. Empty for
   a domain that is not in this build, which is how a root disappears together
   with its addon instead of throwing."
  []
  (into [] (comp (filter (comp some? :tool-defs val))
                 (mapcat (fn [[_ entry]] (defs-of (:tool-defs entry)))))
        (contrib/ordered :tools)))

(defn- domain-roots
  "The domain-grouped tool roots this build advertises: the KERNEL's own,
   then whatever the in-core tool domains contributed (see
   `tool-manifest-resource`). Deterministic in both halves, which is what the
   caller's prompt cache depends on.

   Each root is read through `dispatch/current`, so a root whose folded
   subdomain params came from a failed load (composite/fold-subdomain-props)
   is advertised as it stands NOW, with the params of a recovered subdomain.

   Dereferencing `manifest-loaded` is what loads those domains, and loading is
   what registers their handlers, so it must happen before the roots are read."
  []
  @manifest-loaded
  (mapv dispatch/current
        (concat c-code/tools
                c-swarm/tools
                c-project/tools
                c-fs/tools
                c-web/tools
                c-events/tools
                c-multi/tools
                c-hot/tools
                (contributed-roots))))

(defn core-tools
  "The host's OWN tool defs: channel tools + domain roots, never an
   extension- or addon-registered tool. Independent of the caller's role, so
   a name the child-ling set leaves out is still a core name."
  []
  (vec (concat channel/channel-tools (domain-roots))))

(defn ^:private get-base-tools
  "Get domain-grouped tool roots + channel tools + addon-registered tools.

   Filters addon-registered tools via merged exclusion:
   1. Dynamic: addon tool name collides with a domain root name
   2. Dynamic: addon tool marked :consolidated (legacy standalone)
   3. Config:  tool name listed in :tool-roots :absorbed in config.edn

   Novel addon tools that pass all three filters appear as additional roots,
   ORDERED BY NAME. `core` is a concat of literal vectors and is deterministic
   already, but the addon tail arrives as the vals of a PersistentHashMap, so
   its order is incidental: it follows the hash layout of whichever key set
   happens to be registered. Register or drop a single addon tool and the whole
   tail can reshuffle without one tool actually changing.

   That is expensive, because the tool array is the FIRST span of an LLM
   request, ahead of the system prompt and ahead of the messages. A provider
   caches a prefix on its BYTES, so re-advertising the same tools in a
   different order invalidates every cached span behind them and the caller
   re-pays for the entire prompt. Sorting makes a genuinely changed tool SET
   the only thing that can cost anything, which is the same reason
   hive-agent's catalog/delegated-schemas sorts."
  []
  (let [core           (core-tools)
        domain-names   (into #{} (map :name) core)
        cfg-absorbed   (absorbed-root-names)
        addon-tools    (->> (ext/get-registered-tools)
                            (remove #(or (domain-names (:name %))
                                         (:consolidated %)
                                         (cfg-absorbed (:name %))))
                            (sort-by :name))]
    (vec (concat core addon-tools))))

(declare get-all-tools)

(def child-excluded-tool-names
  "Tool names excluded from child ling MCP servers.
   Prevents recursive spawning and coordinator-only operations."
  #{"swarm"     ;; contains agent spawn/kill, olympus
    "multi"     ;; meta-facade routes to excluded tools
    "emacs"})   ;; Emacs grid control — coordinator-only

(defn child-ling-excluded?
  "True when TOOL's :name is a member of `child-excluded-tool-names`.

   Exact-name membership — a prefix does not match and :deprecated is not
   consulted."
  [{:keys [name]}]
  (contains? child-excluded-tool-names name))

(defn get-child-ling-tools
  "Get restricted tools for child ling MCP servers."
  []
  (let [all (get-all-tools :include-deprecated? true)]
    (filterv (complement child-ling-excluded?) all)))

(defn get-all-tools
  "Get ALL tools including deprecated shims (for dispatch/calling)."
  [& {:keys [include-deprecated?] :or {include-deprecated? true}}]
  (let [all-tools (get-base-tools)]
    (if include-deprecated?
      all-tools
      (filterv #(not (:deprecated %)) all-tools))))

(defn get-consolidated-tools
  "Get only the 9 domain-grouped root tools for minimal tool listing.

   Each carries the `async` params (`async-params/with-async-params`): bb-mcp's
   compact mode advertises exactly these schemas, and without the declaration
   a client strips `async:false` before it reaches the server."
  []
  (into [] (comp (filter :consolidated) (map async-params/with-async-params))
        (get-all-tools :include-deprecated? false)))

(defn get-filtered-tools
  "Get tools for MCP tools/list response."
  []
  (let [visible-tools (get-all-tools :include-deprecated? false)]
    (log/info "Filtered tools for listing:" (count visible-tools))
    visible-tools))

(defn- merge-schema-ext
  "Fold addon-contributed schema extensions into a tool's :inputSchema, mirroring
   server.routes/make-tool. External loaders (bb-mcp) read :inputSchema straight
   from this surface and never run make-tool, so without this they advertise the
   bare core schema and addon params (e.g. carto's new-body/scope/array params)
   are invisible to the client. Kanban 588762d0."
  [{:keys [name inputSchema] :as tool}]
  (if-let [schema-ext (and name (ext/get-schema-extensions name))]
    (assoc tool :inputSchema (update inputSchema :properties merge schema-ext))
    tool))

(defn- fold-contributions
  "A consolidated root with the commands addons contributed to it folded into
   its advertised surface (composite/build-merged-tool): their :params join the
   properties and `<cmd> <verb>` joins the `command` enum. Any other tool is
   returned unchanged.

   server.routes/make-tool does this for the server's own tool table, but
   external loaders (bb-mcp) read this surface and never run make-tool.
   Without the fold they advertised the bare core enum and none of the
   contributed params. Measured 2026-10-01 on the `git` root: the server's
   table listed ship/belt and their params, and bb-mcp's tools/list did not.
   Read from the commands registry on every call, so a (re)contribution is
   visible to the next fetch."
  [tool]
  (if (:consolidated tool) (composite/build-merged-tool tool) tool))

(defn- subcommand-scoped?
  "True when a property documents itself as belonging to particular subcommands,
   by the leading `[subcommand]` tag the consolidated tools use in :description."
  [prop]
  (boolean (re-find #"^\s*\[" (str (:description prop)))))

(defn- compact-schema
  "Drop subcommand-scoped properties from one tool's :inputSchema, keeping every
   required one. Property keys are STRINGS on this surface, so membership is
   tested through `name` rather than against a keyword set.

   Narrows what is ADVERTISED only. Dispatch still accepts every dropped param."
  [tool]
  (let [required (set (get-in tool [:inputSchema :required]))
        props    (get-in tool [:inputSchema :properties])]
    (if (empty? props)
      tool
      (assoc-in tool [:inputSchema :properties]
                (into (empty props)
                      (remove (fn [[k v]]
                                (and (not (contains? required (name k)))
                                     (not= "async" (name k))
                                     (subcommand-scoped? v))))
                      props)))))

;; =============================================================================
;; The advertised surface: ONE pure function (Collect -> PROMOTE)
;;
;; Every transport, the agent-delegation registry and every refresh derive the
;; tool table from `advertised-tools`. Its input is a SurfaceInputs value the
;; caller collected; nothing in here reads config, registries or the role.
;; =============================================================================

(def ToolDef
  "A tool definition as the surface folds it. Open: only :name is load-bearing
   for the fold, the rest travels untouched."
  [:map [:name :string]])

(def SurfaceInputs
  "Everything the advertised surface is computed from.

   :base / :dynamic / :addon are the source layers (see `surface-precedence`).
   :absorbed are names contributed as subcommands of a domain root, and
   :excluded names the caller's role may not see; both are DROPPED from the
   surface. :visible is the visibility allowlist, nil for no gating."
  [:map
   [:base     [:sequential ToolDef]]
   [:dynamic  [:sequential ToolDef]]
   [:addon    [:sequential ToolDef]]
   [:absorbed [:set :string]]
   [:excluded [:set :string]]
   [:visible  [:maybe [:set :string]]]])

(def surface-precedence
  "Source layers, LOWEST precedence first. A tool in a later layer replaces a
   same-named tool of an earlier one: addon > dynamic > base. An addon that
   claims a core name therefore holds it by precedence alone."
  [:base :dynamic :addon])

(defn- winners-by-name
  "name -> the highest-precedence tool of that name."
  [inputs]
  (reduce (fn [acc t] (assoc acc (:name t) t))
          {}
          (sequence (comp (mapcat #(get inputs %))
                          (filter (comp string? :name)))
                    surface-precedence)))

(defn- surface-order
  "Deterministic name order: the base layer's own order, then every other name
   sorted. A provider caches the tool array by its bytes, so the order may only
   change when the set does."
  [inputs winners]
  (let [base-names (into [] (comp (keep :name) (filter winners) (distinct))
                         (:base inputs))
        in-base    (set base-names)]
    (into base-names (sort (remove in-base (keys winners))))))

(defn advertised-tools
  "The advertised tool surface for INPUTS (a SurfaceInputs): every name once,
   the highest-precedence tool of each name, absorbed and excluded names
   dropped, the visibility gate applied. Pure; returns a vector of tool defs
   (handlers untouched)."
  [{:keys [absorbed excluded visible] :as inputs}]
  (let [winners (winners-by-name inputs)
        dropped (into (set absorbed) excluded)]
    (apply-visibility-gate
     (into [] (comp (remove dropped) (map winners))
           (surface-order inputs winners))
     visible)))

(defn collect-surface-inputs
  "COLLECT: read every source of the advertised surface once, into a
   `SurfaceInputs` value. The only impure step of the surface; everything
   after it is `advertised-tools`.

   The :addon layer is the addon tools the claim rules installed
   (`addons/resolve-addon-tools`), so a name an addon claims over core is
   held by the addon through `surface-precedence`.

   A child ling sees the same layers with `child-excluded-tool-names`
   dropped, whichever layer would have supplied them."
  []
  {:base     (core-tools)
   :dynamic  (vec (ext/get-registered-tools))
   :addon    (vec (:installed (addons/resolve-addon-tools)))
   :absorbed (absorbed-root-names)
   :excluded (if (guards/child-ling?) child-excluded-tool-names #{})
   :visible  (visible-root-names)})

(defn advertised-tool-defs
  "The ONE advertised tool surface (raw handlers, claims applied, deduped and
   gated): boot, every refresh, every transport, agent delegation, external
   loaders (`get-advertised-tools`) and the dispatch coherence check all read
   it."
  []
  (advertised-tools (collect-surface-inputs)))

(defn get-advertised-tools
  "Canonical MCP surface for external loaders (e.g. the bb-mcp dynamic loader).

   = `advertised-tool-defs`, the very surface the server spec is built from
   (addon claims over core names applied), with addon command contributions
   (`fold-contributions`), addon schema extensions and the `async` params
   (`async-params/with-async-params`, after the fold so a contributed
   default-async verb gets the opt-out wording) merged into each
   :inputSchema. Non-allowlisted tools are KEPT in the list but marked
   :deprecated, so a consumer can hide them from tools/list while still
   dispatching them via tools/call (back-compat).

   Every property key is provider-legal (`schema-keys/legal-tool`): a client
   forwards this surface to an LLM provider, which rejects the whole request
   over one key like `kg-rank?`.

   Each tool carries its :title and :annotations (`tool-contract/presented`):
   its own, else the ones its root registers on the hive-spi
   `tool-presentation` multimethod. A tool's own :outputSchema passes through
   untouched.

   With opts {:compact-schema? true} each advertised :inputSchema omits its
   subcommand-scoped params. Opt-in per request; the zero-arity surface and
   every dispatch path are unchanged."
  ([] (get-advertised-tools nil))
  ([{:keys [compact-schema?]}]
   (let [tools (mapv (comp tool-contract/presented
                           schema-keys/legal-tool async-params/with-async-params
                           merge-schema-ext fold-contributions)
                     (advertised-tool-defs))]
     (if compact-schema?
       (mapv compact-schema tools)
       tools))))

(def tools
  "Static aggregation (deprecated — use get-filtered-tools)."
  (get-base-tools))

(defn get-tool-by-name
  "Find a tool definition by name."
  [name]
  (first (filter #(= (:name %) name) (get-all-tools))))

;; -----------------------------------------------------------------------------
;; Contracts
;; -----------------------------------------------------------------------------

(def ToolDefs
  "A realized tool table: always a vector of tool defs."
  [:vector ToolDef])

(m/=> collect-surface-inputs [:=> [:cat] SurfaceInputs])

(m/=> advertised-tool-defs [:=> [:cat] ToolDefs])

(m/=> get-base-tools [:=> [:cat] ToolDefs])

(m/=> absorbed-root-names [:=> [:cat] [:set :any]])

(m/=> visible-root-names [:=> [:cat] [:maybe [:set :any]]])

(m/=> apply-visibility-gate
      [:function
       [:=> [:cat [:maybe [:sequential :map]]] [:vector :map]]
       [:=> [:cat [:maybe [:sequential :map]] [:maybe [:set :any]]] [:vector :map]]])

(m/=> loaded-tool-domains
      [:=> [:cat] [:map
                   [:contributed {:optional true} [:sequential :keyword]]
                   [:absent {:optional true} [:sequential :keyword]]]])

(m/=> contributed-roots [:=> [:cat] ToolDefs])

(m/=> core-tools [:=> [:cat] ToolDefs])

(m/=> child-ling-excluded? [:=> [:cat [:maybe :map]] :boolean])

(m/=> get-child-ling-tools [:=> [:cat] ToolDefs])

(m/=> get-all-tools [:=> [:cat [:* :any]] ToolDefs])

(m/=> get-consolidated-tools [:=> [:cat] ToolDefs])

(m/=> get-filtered-tools [:=> [:cat] ToolDefs])

(m/=> get-advertised-tools
      [:function
       [:=> [:cat] ToolDefs]
       [:=> [:cat [:maybe [:map [:compact-schema? {:optional true} :any]]]] ToolDefs]])

(m/=> advertised-tools [:=> [:cat SurfaceInputs] ToolDefs])

(m/=> get-tool-by-name [:=> [:cat :any] [:maybe ToolDef]])

;; =============================================================================
;; Sub-command introspection
;; =============================================================================

