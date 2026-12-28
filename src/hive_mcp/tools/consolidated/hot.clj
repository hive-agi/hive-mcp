(ns hive-mcp.tools.consolidated.hot
  "Consolidated `hot` tool — hot-reload of mounted IAddon instances.

   `hive hot reload <addon-id>` rebuilds one addon from its mount manifest and
   cascades to every addon that was handed its instance at mount time. The work
   itself lives in hive-addon.hot; this namespace is only the MCP edge:
   resolve which addons are actually mounted, drive the bridge, render a report.

   hive-addon.hot is resolved SOFTLY. hive-mcp pins hive-addon by version, and
   the bridge lands in a later release than the pin — a hard `:require` would
   make this namespace fail to compile against the pinned jar. Until the pin is
   bumped every command answers with an actionable :unavailable message instead
   of breaking the tool surface.

   Only addons that are CURRENTLY REGISTERED in the host are reloadable. The
   classpath manifests are the superset; the composer's plug layers may have
   deliberately dropped some of them, and remounting a dropped addon from its raw
   manifest would resurrect something the system chose not to run.

   hive-hot is the namespace-level engine. It MUST be initialized with the addon
   source dirs this system actually derived (`:hot/dirs`) and with the protocol
   interlock (`:no-reload`) — see `ensure-hot-init!` for why letting it
   self-initialize is a bug, not a convenience."
  (:require [hive-mcp.addons.core :as addon-core]
            [hive-mcp.addons.manifest :as manifest]
            [hive-mcp.tools.composite :as composite]
            [hive-mcp.tools.core :as tc :refer [mcp-json mcp-error]]
            [taoensso.timbre :as log]
            [hive-mcp.hot.core :as core-hot]
            [hive-mcp.hot.claims :as claims]
            [hive-mcp.extensions.runtime :as runtime]
            [malli.core :as m]
            [malli.error :as me]
            [clojure.string :as str]
            [hive-mcp.tools.consolidated.hot-eject-fallback :as eject-fallback]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.tools.consolidated.hot-memory-gate :as memory-gate]
            [hive-spi.tool.contract :as tool-contract]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Soft resolution of the bridge
;; =============================================================================

(defn- soft
  "Resolve a var, or nil. Re-resolved per call so a pin bump takes effect without
   restarting this namespace."
  [sym]
  (swallow/attempt (requiring-resolve sym)))

(defn- bridge-available? []
  (some? (soft 'hive-addon.hot/reload-addon!)))

(def ^:private unavailable-msg
  (str "hive-addon.hot is not on the classpath. The hot-reload bridge ships in "
       "hive-addon >= 0.3.5; bump io.github.hive-agi/hive-addon in deps.edn "
       "(or point local.deps.edn at ../hive-addon) and restart the server."))

;; =============================================================================
;; What is actually mounted
;; =============================================================================

(defn- mounted-ids
  "Ids of addons currently in the host registry."
  []
  (into #{} (map :name) (addon-core/list-addons)))

(defn effective-specs
  "MountSpecs for the addons that are actually mounted right now.

   Classpath discovery is the superset; intersecting it with the live registry is
   what keeps a reload from resurrecting an addon the composer dropped."
  []
  (if-let [discover (soft 'hive-addon.mount/discover-specs)]
    (let [live (mounted-ids)]
      (into [] (filter #(contains? live (:addon/id %))) (:specs (discover))))
    []))

(def MountSpec
  "A hive-addon MountSpec as `effective-specs` filters it: open, keyed by id."
  [:map [:addon/id :string]])

(m/=> effective-specs [:=> [:cat] [:vector MountSpec]])

(defn- host []
  (when-let [ctor (soft 'hive-mcp.extensions.mount-host/addon-registry-host)]
    (ctor)))

;; =============================================================================
;; hive-hot initialization — the dirs matter
;; =============================================================================

(defn- jvm-start-ms
  "When this JVM started. Everything on disk newer than that is newer than the
   image — the baseline a first reload should measure change against, not the
   moment somebody first ran `hot`."
  []
  (swallow/attempt (.getStartTime (java.lang.management.ManagementFactory/getRuntimeMXBean))))

(defn ensure-hot-init!
  "Initialize hive-hot with THIS system's addon source dirs, or extend it.

   Without this, the first reload calls `hive-hot.core/reload!` on an
   uninitialized clj-reload, which self-initializes with its default
   `{:dirs [\"src\"]}` — resolved against the SERVER's working directory, not the
   addon repos. clj-reload then watches the wrong tree: it can neither see the
   addon sources that actually changed nor protect the protocol namespaces, and
   every subsequent reload reports success while reloading nothing relevant.

   The dirs come from `hive-addon.hot/plan`, which derives them from where each
   addon's constructor namespace physically resolves — so only `:local/root`
   addons contribute, which is exactly the set whose bytes can change.
   `:no-reload` carries the protocol interlock. `:since` is the JVM start time:
   an edit made after boot but before the first `hot` call is a change, not
   the baseline (hive-hot >= 0.1.9 honours it; older versions ignore it).

   With hive-hot's `ensure-init!` (>= 0.1.9) an already-initialized registry is
   EXTENDED with any new dirs instead of reset, so a `hot inject` adds its
   source root without discarding pending changes.

   With ensure-init! the dirs are claimed PER ADDON: the baseline carries no
   addon dir (one would become a hive-hot core dir no unmount releases) and
   each addon extends hive-hot under its own id as :owner
   (hive-mcp.hot.claims), so remove-dirs! releases exactly that claim.

   Returns {:initialized? bool :dirs [...] :already? bool}. Never throws."
  [plan]
  (let [status  (soft 'hive-hot.core/status)
        init!   (soft 'hive-hot.core/init!)
        ensure! (soft 'hive-hot.core/ensure-init!)
        extend! (soft 'hive-hot.core/extend-init!)
        opts    (cond-> {:dirs (vec (:hot/dirs plan))
                         :no-reload (:hot/no-reload plan)}
                  (jvm-start-ms) (assoc :since (jvm-start-ms)))]
    (cond
      (nil? init!) {:initialized? false :dirs [] :reason :hive-hot-absent}

      ensure!
      (try
        (let [r  (ensure! (claims/base-opts (:hot/no-reload plan) (jvm-start-ms)))
              cl (if extend!
                   (claims/claim! extend! (claims/owner-claims plan))
                   {:claims {} :added [] :errors []})]
          (when (:fresh? r)
            (log/info "hive-hot initialized for addon hot-reload"
                      {:owners (count (:claims cl))}))
          (when (seq (:added cl))
            (log/info "hive-hot extended with addon dirs" {:added (:added cl)}))
          (cond-> {:initialized? true :already? (not (:fresh? r))
                   :dirs (vec (distinct (into (vec (:dirs r)) (:added cl))))
                   :added (vec (:added cl))
                   :claims (:claims cl)}
            (seq (:errors cl)) (assoc :claim-errors (:errors cl))))
        (catch Throwable t
          (log/warn "hive-hot init failed" {:error (ex-message t)})
          {:initialized? false :dirs [] :reason (ex-message t)}))

      (:initialized? (status)) {:initialized? true :already? true
                                :dirs (vec (:hot/dirs plan))}

      :else
      (try
        (init! opts)
        (log/info "hive-hot initialized for addon hot-reload"
                  {:dirs (count (:hot/dirs plan))})
        {:initialized? true :already? false :dirs (vec (:hot/dirs plan))}
        (catch Throwable t
          (log/warn "hive-hot init failed" {:error (ex-message t)})
          {:initialized? false :dirs [] :reason (ex-message t)})))))

(def HotInit
  "What `ensure-hot-init!` reports: whether hive-hot is initialized and over
   which dirs, plus why not, or what an extension added and claimed."
  [:map
   [:initialized? :boolean]
   [:dirs [:vector :string]]
   [:already? {:optional true} :boolean]
   [:reason {:optional true} [:or :keyword :string :nil]]
   [:added {:optional true} [:vector :string]]
   [:claims {:optional true} :map]
   [:claim-errors {:optional true} [:sequential :any]]])

(def HotPlan
  "The slice of a hive-addon.hot/plan verdict this namespace reads."
  [:map
   [:hot/dirs {:optional true} [:maybe [:sequential :string]]]
   [:hot/no-reload {:optional true} [:maybe [:or [:set :any] [:sequential :any]]]]
   [:hot/registered {:optional true} [:sequential [:map [:addon/id :string]]]]
   [:hot/skipped {:optional true} [:sequential [:map [:addon/id :string]]]]])

(m/=> ensure-hot-init! [:=> [:cat HotPlan] HotInit])

(defn- reload-opts
  "Options handed to the bridge.

   :resolve-config MUST sit under :mount-opts \u2014 that is the key the bridge
   threads into boundary/mount!. Passing it at the top level is silently
   ignored: mount! then falls back to port/resolve-config-default, which returns
   the bare manifest :addon/config with NO config.edn merge and NO
   :runtime/ports. The addon still constructs, still initializes, still reports
   :success? true \u2014 and comes back DEGRADED, having lost the host adapters it
   needs to contribute its own MCP commands. Measured: remounting hive.carto
   that way left it :active with runtime-ports :configured [] and dropped the
   `code carto \u2026` subdomain entirely.

   manifest/prepare-config is what the original mount used; anything less hands
   a remounted addon a thinner config than its first mount received.

   :provision (hive-mcp.extensions.runtime/mount-opts) rides along so a reload
   or an inject refreshes the addon's client runtime too."
  []
  {:mount-opts (merge {:resolve-config manifest/prepare-config}
                      (runtime/mount-opts))})

(defn- prepared
  "Resolve specs + host + plan and make sure hive-hot is initialized correctly.
   Returns {:specs :host :plan :hot-init} or {:error <mcp-error>}."
  []
  (let [specs (effective-specs)
        h     (host)]
    (cond
      (empty? specs)
      {:error (mcp-error "no mounted addons discovered — is the mount-compose loader enabled?")}

      (nil? h)
      {:error (mcp-error "mount-host adapter unavailable")}

      :else
      (let [plan ((soft 'hive-addon.hot/plan) h specs)]
        {:specs specs :host h :plan plan :hot-init (ensure-hot-init! plan)}))))

(defn- override-strategy
  "Apply an explicit :addon/reload-strategy to the targeted spec."
  [specs addon-id strategy]
  (if-not strategy
    specs
    (mapv (fn [s]
            (cond-> s
              (= addon-id (:addon/id s))
              (assoc :addon/reload-strategy (keyword strategy))))
          specs)))

(def remount-report-keys
  "The RemountReport keys a terminal reader gets. A key hive-addon adds to the
   report is shown by adding it here."
  [:hot/strategy :hot/seeds :hot/roots :hot/affected
   :hot/torn-down :hot/cycles :hot/widened
   :hot/ns-reloaded :hot/ns-skipped :hot/ns-dragged
   :hot/ns-unchanged? :hot/multi-file :hot/stale-ctors
   :hot/refused? :hot/preflight :hot/restored :hot/down :hot/restored?
   :hot/reload-failures :hot/quarantined
   :ok? :errors :diagnostic :diagnostics :teardown/data-preserved?])

(def inject-report-keys
  "The InjectReport keys `inject` answers with."
  [:hot/path :hot/paths :hot/classpath
   :hot/discovered :hot/already-mounted
   :hot/injected :hot/affected :hot/torn-down
   :hot/missing :hot/dirs-added :hot/registered
   :hot/remembered :hot/adopted
   :hot/failed-init :hot/refresh
   :hot/deps :discovery-errors :ok? :errors :diagnostic :diagnostics
   :teardown/data-preserved?])

(def eject-report-keys
  "The EjectReport keys `eject` answers with: what was removed and what stays,
   and the wait for calls in flight that ran first. :hot/fallback and
   :retained come from the host-native fallback (hot-eject-fallback)."
  [:hot/target :hot/ejected :hot/unknown :hot/failed-cleared :hot/refused? :hot/blocking
   :hot/drain :hot/busy? :hot/forced?
   :hot/torn-down :hot/unregistered :hot/unsupported :hot/ungoverned
   :hot/unhot :hot/forgotten :hot/dirs-removed :hot/dirs-retained
   :hot/dirs-reason :hot/classpath-retained :hot/namespaces-retained
   :hot/remounted :hot/fallback :retained
   :teardown/data-preserved? :ok? :errors])

(defn plug-out-opts
  "Pure. The eject!/plug-out! opts an `eject` or `unmount` call asks for:
   :cascade? and :force? from the booleans, :drain-ms when drain_ms is a
   positive integer (otherwise hive-addon's default bound)."
  [{:keys [cascade force drain_ms]}]
  (cond-> {:cascade? (true? cascade) :force? (true? force)}
    (pos-int? drain_ms) (assoc :drain-ms drain_ms)))

(def PlugOutOpts
  "The eject!/plug-out! opts: both flags always, :drain-ms only when given."
  [:map [:cascade? :boolean] [:force? :boolean] [:drain-ms {:optional true} pos-int?]])

(m/=> plug-out-opts [:=> [:cat [:maybe :map]] PlugOutOpts])

(def mount-result-keys
  "The per-addon MountResult keys shown under :mounted."
  [:addon/id :success? :phase :errors :diagnostic])

(defn- summarize
  "Trim a RemountReport to what is worth reading in a terminal."
  [report]
  (cond-> (select-keys report remount-report-keys)
    (seq (:mounted report))
    (assoc :mounted (mapv #(select-keys % mount-result-keys) (:mounted report)))))

(defn report-with-surface
  "Keep remount status and diagnostics, but never claim a fresh MCP surface
   when the server refresh failed or did not refresh any surface."
  [report surface]
  (let [server (:server-tools surface)
        failure (cond
                  (nil? surface) "MCP surface stale: surface refresh unavailable"
                  (and (map? server) (contains? server :error))
                  (str "MCP surface stale: server refresh failed: "
                       (or (:cause server) (:error server)))
                  (not (seq (get-in server [:ok :surfaces])))
                  "MCP surface stale: server refresh returned no refreshed surface"
                  (false? (get-in surface [:agent-tools :ok?]))
                  (str "tool registry refresh failed: " (get-in surface [:agent-tools :error])))]
    (cond-> (assoc report :surface surface)
      failure (-> (assoc :ok? false :surface-stale? true)
                  (update :errors (fnil conj []) failure)))))

(m/=> report-with-surface [:=> [:cat :map [:maybe :map]]
                           [:map [:surface [:maybe :map]]
                            [:surface-stale? {:optional true} [:= true]]
                            [:errors {:optional true} [:sequential :any]]]])

(defn- surface-refreshed!
  "After a remount or an injection the addon's contributions are live in
   dispatch but the advertised surface — composites, tools/list, schema
   extensions — was assembled earlier. Bring it up to date. Never throws;
   failures are returned as diagnostics, not mistaken for a successful refresh."
  []
  (if-let [refresh! (soft 'hive-mcp.extensions.reactive/refresh-surface!)]
    (try (refresh! nil)
         (catch Throwable t
           (log/warn "surface refresh after hot op failed" {:error (ex-message t)})
           {:agent-tools {:ok? false :error (ex-message t)}}))
    {:agent-tools {:ok? false :error "surface refresh unavailable"}}))

;; =============================================================================
;; Handlers
;; =============================================================================

(defn reload-call-opts
  "Pure. The reload opts for a `reload` call: FORCE re-reads the addon's source
   roots even when disk is unchanged, and runs that namespace pass itself, so a
   namespace-seeded reload does not take the callback's already-reloaded path."
  [base force]
  (cond-> base
    (contains? #{true "true"} force) (assoc :force? true :ns-reloaded? false)))

(m/=> reload-call-opts [:=> [:cat :map :any] :map])

(def ^:dynamic *read-meminfo*
  "The memory reader the heavy-reload gate uses; tests rebind it."
  memory-gate/read-meminfo)

(defn memory-gate-opts
  "Options for `memory-gate/refusal` from config.edn [:services :hot] and the
   caller. Config and the ling test are resolved softly, so this namespace
   gains no hard edge to config or the DSL layer."
  [params]
  (let [cfg   (swallow/attempt
               (when-let [get-in-config (soft 'hive-mcp.config.core/get-in-config)]
                 (get-in-config [:services :hot])))
        ling? (swallow/attempt
               (when-let [ling-caller? (soft 'hive-mcp.dsl.response/ling-caller?)]
                 (ling-caller? (:_caller_id params))))]
    {:read-mem            *read-meminfo*
     :floor-gb            (:memory-floor-gb cfg)
     :min-swap-free-ratio (:min-swap-free-ratio cfg)
     :ling?               (boolean ling?)}))

(m/=> memory-gate-opts [:=> [:cat [:maybe :map]] memory-gate/RefusalOpts])

(defn- memory-refusal
  "The heavy-reload refusal for this call, or nil."
  [command params]
  ;; :reason goes on the wire as the qualified string "hot/memory-low", the same
  ;; convention unmount-outcome uses: JSON would drop a keyword's namespace.
  (some-> (memory-gate/refusal command params (memory-gate-opts params))
          (update :reason #(subs (str %) 1))))

(defn handle-reload
  "Reload one addon (or every addon built from one namespace) plus dependents."
  [{:keys [addon namespace strategy force] :as params}]
  (cond
    (not (bridge-available?)) (mcp-error unavailable-msg)
    (and (nil? addon) (nil? namespace))
    (mcp-error "addon (or namespace) is required — e.g. {:command \"reload\" :addon \"hive.carto\"}")

    (memory-refusal :reload params)
    (mcp-json (memory-refusal :reload params))

    :else
    (let [{:keys [specs host hot-init error]} (prepared)]
      (if error
        error
        (let [specs  (override-strategy specs addon strategy)
              opts   (reload-call-opts (reload-opts) force)
              report (if namespace
                       ((soft 'hive-addon.hot/reload-namespace!) host specs namespace opts)
                       ((soft 'hive-addon.hot/reload-addon!) host specs addon opts))
              surface (surface-refreshed!)
              result (report-with-surface (summarize report) surface)]
          (log/info "hot reload" {:addon addon :namespace namespace
                                  :force? (:force? opts)
                                  :ok? (:ok? result)
                                  :affected (:hot/affected report)})
          (mcp-json (assoc result :hive-hot hot-init)))))))

(m/=> handle-reload [:=> [:cat [:maybe :map]] tc/McpResponse])

(defmulti skip-reason
  "Why `reload-all` leaves an addon out, from its AddonSource (a row of
   hive-addon.hot/plan's :hot/skipped). Dispatches on :hot/source-kind; a new
   source kind is one defmethod."
  :hot/source-kind)

(defmethod skip-reason :jar [_]
  "jar-backed: its bytes cannot change without a restart (restart-required)")

(defmethod skip-reason :absent [_]
  "constructor namespace has no source on the classpath (AOT-only or generated)")

(defmethod skip-reason :default [{kind :hot/source-kind}]
  (str "not reloadable (source-kind " (pr-str kind) ")"))

(def ReloadAllSeeds
  "What `reload-all` reloads and what it leaves out, with why."
  [:map
   [:seeds [:set :string]]
   [:skipped [:vector [:map [:addon/id :string] [:hot/source-kind :any] [:reason :string]]]]])

(defn reload-all-seeds
  "Pure. Partition hive-addon.hot/plan's verdict into reload-all SEEDS (the
   addons it marks reloadable) and SKIPPED ones, each with a reason.

   reload-all used to seed every mounted addon, and a single jar-backed addon
   in the set failed the whole pass. A jar addon can still be REMOUNTED as the
   dependent of a seed; it is only never a seed itself."
  [plan]
  {:seeds   (into (sorted-set) (map :addon/id) (:hot/registered plan))
   :skipped (mapv (fn [src]
                    {:addon/id        (:addon/id src)
                     :hot/source-kind (:hot/source-kind src)
                     :reason          (skip-reason src)})
                  (:hot/skipped plan))})

(m/=> reload-all-seeds [:=> [:cat HotPlan] ReloadAllSeeds])

(defn handle-reload-all
  "Reload every mounted addon that hive-addon.hot/plan marks reloadable, in
   dependency order. The rest are reported under :skipped with a reason."
  [params]
  (cond
    (not (bridge-available?))
    (mcp-error unavailable-msg)

    (memory-refusal :reload-all params)
    (mcp-json (memory-refusal :reload-all params))

    :else
    (let [{:keys [specs host plan hot-init error]} (prepared)]
      (if error
        error
        (let [{:keys [seeds skipped]} (reload-all-seeds plan)]
          (if (empty? seeds)
            (mcp-json {:ok? true :hot/seeds [] :skipped skipped :hive-hot hot-init
                       :note "no mounted addon has reloadable source; nothing to reload"})
            (let [report  ((soft 'hive-addon.hot/reload-seeds!) host specs seeds (reload-opts))
                  surface (surface-refreshed!)]
              (mcp-json (assoc (report-with-surface (summarize report) surface)
                               :skipped skipped :hive-hot hot-init)))))))))

(m/=> handle-reload-all [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn flag?
  "Pure. Is the boolean param V set? true or \"true\", as reload-call-opts reads force."
  [v]
  (contains? #{true "true"} v))

(m/=> flag? [:=> [:cat :any] :boolean])

(defn inject-undo-gate
  "Pure. Whether `hot inject` may mount given UNDO (eject-fallback/undo-report)
   and the caller's flags: {:refuse msg} or {:warning msg-or-nil}.

   Refused before anything is mounted when:
     - require_undo is set and the undo would not go through hive-addon's
       eject!/plug-out! (:mode :bridge: registry, surface and dir claims
       released, drained, cascading). No mode undoes the classpath or the
       loaded namespaces; :hot/undo :retains says so in every answer;
     - the image cannot undo it at all (:mode :none) and force is not set.
   Otherwise it proceeds, and a fallback-only undo is stated as :warning.
   Flags are true or \"true\" (`flag?`)."
  [undo {:keys [require_undo force]}]
  (cond
    (and (flag? require_undo) (not= :bridge (:mode undo)))
    {:refuse (str "inject refused before mounting (require_undo needs hive-addon's "
                  "eject!/plug-out!): " (:message undo))}

    (and (not (:undoable? undo)) (not (flag? force)))
    {:refuse (str "inject refused before mounting: " (:message undo)
                  ". Pass force=true to inject anyway and restart to remove it.")}

    (= :bridge (:mode undo)) {:warning nil}
    :else                    {:warning (:message undo)}))

(m/=> inject-undo-gate [:=> [:cat eject-fallback/UndoReport [:maybe :map]]
                        [:or [:map [:refuse :string]] [:map [:warning [:maybe :string]]]]])

(def InjectPorts
  "What `run-inject` reaches the image through. Stubbed in tests, so a default
   suite never mounts anything (convention 20261111105238-0ceaa524)."
  [:map
   [:inject! [:maybe ifn?]]
   [:host ifn?]
   [:specs ifn?]
   [:undo ifn?]
   [:hot-init! ifn?]
   [:reload-opts ifn?]
   [:refresh! ifn?]])

(defn default-inject-ports
  "The InjectPorts the tool runs on, resolved now, each local one through its var."
  []
  {:inject!     (soft 'hive-addon.hot.inject/inject!)
   :host        #'host
   :specs       #'effective-specs
   :undo        #'eject-fallback/undo-preflight
   :hot-init!   (fn [h specs] (when (seq specs)
                                (ensure-hot-init! ((soft 'hive-addon.hot/plan) h specs))))
   :reload-opts #'reload-opts
   :refresh!    #'surface-refreshed!})

(m/=> default-inject-ports [:=> [:cat] InjectPorts])

(defn run-inject
  "`hot inject` over PORTS: preflight the undo (`inject-undo-gate`) and refuse
   BEFORE inject! is called, or mount and answer the report with :hot/undo
   (the undo report), :hot/undo-mode (its mode keyword, the shape older
   callers read) and, for a fallback-only undo, :warning."
  [{:keys [inject!] :as ports} {:keys [path resolve_deps] :as params}]
  {:pre [(m/validate InjectPorts ports)]}
  (if-not inject!
    (mcp-error (str "hive-addon.hot.inject is not on the classpath — injection ships in "
                    "hive-addon >= 0.3.8; bump the pin (or point local.deps.edn at "
                    "../hive-addon) and restart the server."))
    (let [specs ((:specs ports))
          h     ((:host ports))]
      (if (nil? h)
        (mcp-error "mount-host adapter unavailable")
        (let [undo ((:undo ports) h)
              gate (inject-undo-gate undo params)]
          (if-let [refusal (:refuse gate)]
            (do (log/info "hot inject refused by undo preflight" {:path path :undo (:mode undo)})
                (mcp-json {:ok? false :hot/refused? true :reason "hot/undo-unavailable"
                           :message refusal :hot/undo undo :hot/undo-mode (:mode undo)
                           :path path}))
            (let [hot-init ((:hot-init! ports) h specs)
                  opts     (cond-> ((:reload-opts ports))
                             (flag? resolve_deps) (assoc :resolve-deps? true))
                  report   (inject! h specs path opts)
                  surface  ((:refresh! ports))
                  result   (report-with-surface
                            (cond-> (assoc (select-keys report inject-report-keys)
                                           :mounted (mapv #(select-keys % mount-result-keys)
                                                          (:mounted report))
                                           :hot/undo undo
                                           :hot/undo-mode (:mode undo)
                                           :hive-hot hot-init)
                              (:warning gate) (assoc :warning (:warning gate)))
                            surface)]
              (log/info "hot inject" {:path path
                                      :ok? (:ok? result)
                                      :undo (:mode undo)
                                      :injected (:hot/injected report)
                                      :already (:hot/already-mounted report)})
              (mcp-json result))))))))

(m/=> run-inject [:=> [:cat :map [:maybe :map]] tc/McpResponse])

(defn handle-inject
  "Mount an addon that was NOT on the classpath at boot.

   `path` is a project dir (its deps.edn :paths become classpath entries), a
   plain source dir, or a jar. Its manifests — and only its — are discovered,
   solved against the mounted addons, mounted through the ordinary pipeline
   with the same config resolver the boot used, registered with hive-hot, and
   advertised on the MCP surface. An addon already mounted is left alone.

   Before mounting, an undo PREFLIGHT reads how this image could take the
   inject back (`eject-fallback/undo-preflight`) and `inject-undo-gate`
   decides (see `run-inject`, which this runs over `default-inject-ports`).

   The classpath is extended on the highest DynamicClassLoader above this
   thread; a thread without one refuses rather than mounting code the next
   require could not find. Surface failures are reported separately from mount."
  [{:keys [path] :as params}]
  (cond
    (not (bridge-available?)) (mcp-error unavailable-msg)

    (nil? path)
    (mcp-error "path is required — a project dir (deps.edn :paths), a source dir, or a jar")

    :else (run-inject (default-inject-ports) params)))

(m/=> handle-inject [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-list
  "Per-addon hot-reload readiness: strategy, where its source lives, and whether
   it can be reloaded at all. Effect-free apart from hive-hot init."
  [_params]
  (if-not (bridge-available?)
    (mcp-error unavailable-msg)
    (let [{:keys [plan error]} (prepared)]
      (if error
        error
        (mcp-json
         {:reloadable (mapv #(select-keys % [:addon/id :hot/strategy-id
                                             :addon/init-ns :hot/source-kind])
                            (:hot/registered plan))
          :not-reloadable (mapv #(select-keys % [:addon/id :addon/init-ns
                                                 :hot/source-kind])
                                (:hot/skipped plan))
          :watch-dirs (vec (:hot/dirs plan))
          :never-reload (mapv str (:hot/no-reload plan))
          :hive-hot-available? (:hot/available? plan)})))))

(m/=> handle-list [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-watch
  "Register every reloadable addon with hive-hot and START the file watcher, so
   editing an addon's source remounts it automatically.

   This is the standing-subscription form of `reload`: hive-hot's watcher and
   debouncer detect the change, clj-reload brings the new namespaces in, and the
   registered component callback remounts the affected addons."
  [_params]
  (if-not (bridge-available?)
    (mcp-error unavailable-msg)
    (let [{:keys [specs host plan error]} (prepared)]
      (if error
        error
        (let [report ((soft 'hive-addon.hot/hot!) host specs (reload-opts))
              watch! (soft 'hive-hot.core/init-with-watcher!)]
          (if-not watch!
            (mcp-error "hive-hot is not on the classpath — cannot start the watcher.")
            (let [res (try
                        (watch! {:dirs (vec (:hot/dirs plan))
                                 :no-reload (:hot/no-reload plan)})
                        (catch Throwable t {:error (ex-message t)}))]
              (log/info "hot watch started" {:dirs (count (:hot/dirs plan))
                                             :components (count (:hot/registered report))})
              (mcp-json {:watching (if (map? res) res (str res))
                         :dirs (vec (:hot/dirs plan))
                         :registered (mapv :addon/id (:hot/registered report))
                         :skipped (mapv :addon/id (:hot/skipped report))
                         :never-reload (mapv str (:hot/no-reload plan))
                         :ok? (:ok? report)
                         :errors (:errors report)}))))))))

(m/=> handle-watch [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-unwatch
  "Stop the hive-hot file watcher and deregister every addon component."
  [_params]
  (if-not (bridge-available?)
    (mcp-error unavailable-msg)
    (let [specs (effective-specs)
          stop! (soft 'hive-hot.core/stop-watcher!)
          un    ((soft 'hive-addon.hot/unhot!) specs)]
      (mcp-json {:watcher (if stop! (str (stop!)) "hive-hot absent")
                 :unregistered (:hot/unregistered un)}))))

(m/=> handle-unwatch [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn no-reload-split
  "Pure. The effective no-reload set, split by who pins it: CORE-PINS are
   hive-mcp's own protocol definers (hive-mcp.hot.core's interlock), ADDON-PINS
   hive-addon.hot's protocol interlock. Everything is rendered as sorted
   strings; :effective is their union."
  [core-pins addon-pins]
  (let [core  (into (sorted-set) (map str) core-pins)
        addon (into (sorted-set) (map str) addon-pins)]
    {:effective (vec (into core addon))
     :core      (vec core)
     :addon     (vec addon)
     :counts    {:core (count core) :addon (count addon)
                 :effective (count (into core addon))}}))

(def NoReloadSplit
  "The no-reload set split by pinner, as sorted strings with counts."
  [:map
   [:effective [:vector :string]]
   [:core [:vector :string]]
   [:addon [:vector :string]]
   [:counts [:map [:core nat-int?] [:addon nat-int?] [:effective nat-int?]]]])

(m/=> no-reload-split [:=> [:cat [:maybe [:or [:sequential :any] [:set :any]]]
                                 [:maybe [:or [:sequential :any] [:set :any]]]]
                       NoReloadSplit])

(defn- core-pins
  "hive-mcp core's protocol pins, as the core reload would apply them. [] when
   they cannot be classified; never throws."
  []
  (try (:no-reload (core-hot/interlock (core-hot/classify)))
       (catch Throwable t
         (log/warn "core pin classification failed" {:error (ex-message t)})
         [])))

(defn boot-status
  "What :hive/addon-hot did at boot: its BootReport, its error, or
   :not-booted when the key never ran (a profile without it, a REPL)."
  []
  (if-let [last-report (soft 'hive-mcp.system.addon-hot/last-report)]
    (let [res (last-report)]
      (cond (nil? res)        {:state :not-booted}
            (contains? res :ok) (assoc (:ok res) :state :initialized)
            :else             (assoc res :state :failed)))
    {:state :not-booted}))

(m/=> boot-status [:=> [:cat] [:map [:state [:enum :not-booted :initialized :failed]]]])

(defn handle-status
  "hive-hot availability + watcher state, the installed strategy chain, and the
   protocol interlock: the effective no-reload set, split into core and addon
   pins."
  [_params]
  (if-not (bridge-available?)
    (mcp-error unavailable-msg)
    (let [s ((soft 'hive-addon.hot/status))
          watcher (soft 'hive-hot.core/watcher-status)
          split   (no-reload-split (core-pins) (:hot/no-reload s))]
      (mcp-json (-> s
                    (assoc :hot/no-reload (:effective split)
                           :hot/no-reload-split (dissoc split :effective)
                           :mounted-addon-count (count (effective-specs))
                           :watcher (when watcher (watcher))
                           :boot (boot-status)))))))

(m/=> handle-status [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-strategies
  "The installed reload-strategy chain, in selection order."
  [_params]
  (if-not (bridge-available?)
    (mcp-error unavailable-msg)
    (let [chain ((soft 'hive-addon.hot/installed-strategies))
          sid   (soft 'hive-addon.hot.strategy/-strategy-id)]
      (mcp-json {:ids (mapv sid chain)
                 :note (str "Selection order. A spec may name one explicitly via "
                            ":addon/reload-strategy; modules add their own with "
                            "hive-addon.hot/register-strategy!.")}))))

(m/=> handle-strategies [:=> [:cat [:maybe :map]] tc/McpResponse])

;; =============================================================================
;; Tool definition
;; =============================================================================

(def ^:private lifecycle-off-msg
  "Addon lifecycle is not running. Enable it with {:services {:addons {:lifecycle {:enabled? true}}}} in config.edn (or HIVE_MCP_ADDON_LIFECYCLE=1) and restart, or the hive-addon on the classpath predates hive-addon.lifecycle.")

(defn- lifecycle-manager []
  (when-let [f (soft 'hive-addon.lifecycle/installed-manager)] (f)))

(defn- with-manager
  [f]
  (if-let [mgr (lifecycle-manager)]
    (f mgr)
    (mcp-error lifecycle-off-msg)))

(defn handle-lifecycle
  "Per-addon lifecycle phase, policy, last use and parts."
  [_params]
  (with-manager #(mcp-json ((soft 'hive-addon.lifecycle/status) %))))

(m/=> handle-lifecycle [:=> [:cat [:maybe :map]] tc/McpResponse])

;; -----------------------------------------------------------------------------
;; Lifecycle bridge verbs — the registration seam
;;
;; A verb that forwards to a hive-addon.lifecycle function is DATA: which
;; bridge symbol to call, which params it needs, how params become the call's
;; trailing args. `lifecycle-verb` turns that descriptor into a handler, so a
;; new verb is ONE entry in `canonical-handlers`, e.g. (illustrative):
;;
;;   :forget (lifecycle-verb {:bridge   'hive-addon.lifecycle/forget!
;;                            :requires [:addon]
;;                            :args     (fn [{:keys [addon]}] [[addon]])
;;                            :example  "{:command \"forget\" :addon \"hive.rss\"}"})
;;
;; (`unmount` is NOT one of these: it plugs out of the mount host, so it is a
;; host verb over hive-addon.hot.inject/plug-out!, see handle-unmount.)
;;
;; The bridge is held as a SYMBOL and resolved on every call (Capture-by-Var,
;; 20260817195749-0d407e9c): a hive-addon that gains the fn later, or is
;; reloaded, is reached without touching this namespace, and one that lacks it
;; answers an actionable error instead of breaking the tool surface.
;; -----------------------------------------------------------------------------

(def LifecycleVerb
  [:map
   [:bridge qualified-symbol?]
   [:requires {:optional true} [:vector :keyword]]
   [:args {:optional true} ifn?]
   [:render {:optional true} ifn?]
   [:example {:optional true} :string]])

(defn- missing-param-error
  [k example]
  (mcp-error (str (name k) " is required" (when example (str ", e.g. " example)))))

(defn run-lifecycle-verb
  "Run a LifecycleVerb descriptor against PARAMS: check the required params,
   require the installed lifecycle manager, resolve the bridge now and call it
   as (bridge mgr & (args params)). `args` defaults to [(:addon params)];
   `render` (default identity) projects the bridge's answer before it is sent."
  [{:keys [bridge requires args render example] :as verb} params]
  {:pre [(m/validate LifecycleVerb verb)]}
  (if-let [k (some #(when (nil? (get params %)) %) requires)]
    (missing-param-error k example)
    (with-manager
      (fn [mgr]
        (if-let [f (soft bridge)]
          (mcp-json ((or render identity) (apply f mgr ((or args (juxt :addon)) params))))
          (mcp-error (str bridge " is not on the classpath; the hive-addon in this "
                          "image predates it. Bump the hive-addon pin and restart.")))))))

(m/=> run-lifecycle-verb [:=> [:cat :map [:maybe :map]] tc/McpResponse])

(defn lifecycle-verb
  "A `hot` handler for the LifecycleVerb DESCRIPTOR. The returned fn closes over
   data only and calls `run-lifecycle-verb` through its var, so a reload of
   this namespace reaches it."
  [descriptor]
  {:pre [(m/validate LifecycleVerb descriptor)]}
  (fn lifecycle-verb-handler [params]
    (run-lifecycle-verb descriptor params)))

;; Input is :map, not LifecycleVerb: the fn's own :pre refuses a malformed
;; descriptor with an AssertionError, which callers (hot-test) pin.
(m/=> lifecycle-verb [:=> [:cat :map] tc/ToolHandler])

(def handle-activate
  "Mount a dormant addon now, with the dependencies it lacks."
  (lifecycle-verb {:bridge   'hive-addon.lifecycle/activate!
                   :requires [:addon]
                   :example  "{:command \"activate\" :addon \"hive.carto\"}"}))

(defn eviction-outcome
  "Pure. An EvictionReport with a refusal stated, never dressed as success: a
   report that is :refused?, or that did not evict and names a :reason, answers
   :ok? false :refused? true. Anything else passes through."
  [report]
  (if (and (map? report)
           (or (:refused? report)
               (and (false? (:evicted? report)) (some? (:reason report)))))
    (assoc report :ok? false :refused? true)
    report))

(m/=> eviction-outcome [:=> [:cat :any] :any])

(def handle-evict
  "Release an addon to dormant stubs (force for pinned/eager). A refusal
   answers :ok? false :refused? true with its :reason."
  (lifecycle-verb {:bridge   'hive-addon.lifecycle/evict!
                   :requires [:addon]
                   :args     (fn [{:keys [addon force]}] [addon {:force? (true? force)}])
                   :render   #'eviction-outcome
                   :example  "{:command \"evict\" :addon \"hive.carto\"}"}))

;; -----------------------------------------------------------------------------
;; Host bridge verbs — the second registration seam
;;
;; A verb that forwards to a hive-addon.hot fn of shape
;; (bridge host specs target opts) is DATA too: which bridge, how params name
;; the target, which opts it adds, which report keys it answers with. The
;; effects it needs (the mount host, the mounted specs, the bridge options,
;; the surface refresh) arrive as HostPorts, so a test hands it stubs and the
;; tool hands it the vars below.
;; -----------------------------------------------------------------------------

(def HostVerb
  [:map
   [:bridge qualified-symbol?]
   [:target ifn?]
   [:opts {:optional true} ifn?]
   [:report-keys [:vector :keyword]]
   [:project {:optional true} ifn?]
   [:fallback {:optional true} ifn?]
   [:example {:optional true} :string]])

(def HostPorts
  [:map
   [:host ifn?]
   [:specs ifn?]
   [:reload-opts ifn?]
   [:refresh! ifn?]])

(defn default-host-ports
  "The HostPorts the tool runs on, each reached through its var."
  []
  {:host        #'host
   :specs       #'effective-specs
   :reload-opts #'reload-opts
   :refresh!    #'surface-refreshed!})

(m/=> default-host-ports [:=> [:cat] HostPorts])

(defn unsupported-report
  "Pure. What a host verb answers when BRIDGE is absent from this image."
  [bridge]
  {:ok?     false
   :reason  :unsupported
   :bridge  (str bridge)
   :message (str bridge " is not on the classpath; the hive-addon in this image "
                 "predates it. Bump the hive-addon pin (or point local.deps.edn at "
                 "../hive-addon) and restart.")})

(m/=> unsupported-report [:=> [:cat [:or :symbol :string]]
                          [:map [:ok? [:= false]] [:reason [:= :unsupported]]
                           [:bridge :string] [:message :string]]])

(defn run-host-verb
  "Run a HostVerb descriptor against PARAMS over PORTS: derive the target,
   resolve the bridge now, call (bridge host specs target opts), refresh the
   surface, answer the report's :report-keys plus :surface. An absent bridge
   runs the descriptor's :fallback (same arguments) when it has one, else
   answers `unsupported-report`; nothing here throws."
  [{:keys [bridge target opts report-keys project fallback example] :as verb} ports params]
  {:pre [(m/validate HostVerb verb) (m/validate HostPorts ports)]}
  (let [t (target params)
        f (or (soft bridge) fallback)
        h (when (and (some? t) f) ((:host ports)))]
    (cond
      (nil? t) (mcp-error (str "a target is required" (when example (str ", e.g. " example))))
      (nil? f) (mcp-json (unsupported-report bridge))
      (nil? h) (mcp-error "mount-host adapter unavailable")
      :else
      (let [report  (try ((or project identity)
                          (f h ((:specs ports)) t
                             (merge ((:reload-opts ports)) (when opts (opts params)))))
                         (catch Throwable e
                           (log/warn "host verb bridge threw" {:bridge bridge :error (ex-message e)})
                           {:ok? false :reason :bridge-threw :errors [(str bridge ": " (ex-message e))]}))
            surface ((:refresh! ports))]
        (log/info "hot host verb" {:bridge bridge :target t :ok? (:ok? report)
                                   :fallback? (true? (:hot/fallback report))})
        (mcp-json (cond-> (assoc (select-keys report report-keys) :surface surface)
                    (:reason report) (assoc :reason (:reason report))))))))

(m/=> run-host-verb [:=> [:cat :map :map [:maybe :map]] tc/McpResponse])

(defn host-verb
  "A `hot` handler for the HostVerb DESCRIPTOR over `default-host-ports`. The
   returned fn closes over data only and calls `run-host-verb` through its var."
  [descriptor]
  {:pre [(m/validate HostVerb descriptor)]}
  (fn host-verb-handler [params]
    (run-host-verb descriptor (default-host-ports) params)))

;; Input is :map, not HostVerb: the fn's own :pre refuses a malformed
;; descriptor with an AssertionError, which callers (hot-test) pin.
(m/=> host-verb [:=> [:cat :map] tc/ToolHandler])

(defn eject-target
  "Pure. What `eject` plugs out: the addon id, else the path it was injected from."
  [{:keys [addon path]}]
  (or addon path))

(m/=> eject-target [:=> [:cat [:maybe :map]] [:maybe [:or :string :keyword :symbol]]])

(def handle-eject
  "Plug an addon OUT of the running host (the inverse of inject). Calls in
   flight drain first (bounded by drain_ms; still running answers busy unless
   force). Refused while mounted addons depend on it unless cascade, which
   remounts them without it. Without hive-addon's eject! the host-native
   fallback plugs it out (:hot/fallback true; no drain, no cascade, and what
   stays until a restart under :retained)."
  (host-verb {:bridge      'hive-addon.hot.inject/eject!
              :target      #'eject-target
              :opts        #'plug-out-opts
              :fallback    #'eject-fallback/eject-fallback
              :report-keys eject-report-keys
              :example     "{:command \"eject\" :addon \"hive.rss\"}"}))

;; -----------------------------------------------------------------------------
;; unmount — plug-out! on the railway, projected for the wire
;; -----------------------------------------------------------------------------

(def unmount-report-keys
  "What `unmount` answers: the EjectReport keys plus the refusal it states."
  (into eject-report-keys [:hot/unknown :hot/dirs-shared :reason :message]))

(defn unmount-outcome
  "Pure. A hive-addon.hot.inject/plug-out! Result as the report the wire shows.
   (ok EjectReport) answers the report. An err Result (:hot/eject-refused,
   :hot/eject-unknown, :hot/eject-failed) carries the whole report: it answers
   :ok? false with :reason naming the category (as the qualified string
   \"hot/eject-refused\", which survives JSON) and :message its sentence, and a
   refusal is stated (:hot/refused? true). A bare EjectReport (a bridge that
   answers no Result) passes through. Never throws."
  [res]
  (cond
    (and (map? res) (contains? res :ok) (not (contains? res :error))) (:ok res)
    (and (map? res) (keyword? (:error res)))
    (cond-> (-> (dissoc res :error)
                (assoc :ok? false :reason (subs (str (:error res)) 1)))
      (= :hot/eject-refused (:error res)) (assoc :hot/refused? true)
      (nil? (:message res)) (assoc :message (str (:error res))))
    :else res))

(def UnmountOutcome
  "unmount-outcome's answer: an EjectReport, an err Result projected to
   {:ok? false :reason \"cat/egory\" :message ..}, or whatever a bridge that
   answers no Result handed in, passed through."
  [:or
   [:map [:ok? [:= false]] [:reason :string] [:message :any]]
   :map
   :any])

(m/=> unmount-outcome [:=> [:cat :any] UnmountOutcome])

(def unmount-verb
  "The HostVerb descriptor `unmount` runs."
  {:bridge      'hive-addon.hot.inject/plug-out!
   :target      #'eject-target
   :opts        #'plug-out-opts
   :project     #'unmount-outcome
   :fallback    #'eject-fallback/plug-out-fallback
   :report-keys unmount-report-keys
   :example     "{:command \"unmount\" :addon \"hive.rss\"}"})

(def handle-unmount
  "Plug an addon OUT through hive-addon.hot.inject/plug-out! over the effective
   specs: teardown (no data deleted), IMountUnregister, lifecycle forget!,
   hive-hot deregistration and owner-scoped dir release. A refusal (dependents
   without cascade, an unknown id) is answered plainly as :ok? false with
   :reason, never thrown."
  (host-verb unmount-verb))

;; -----------------------------------------------------------------------------
;; pin — a validated policy change
;; -----------------------------------------------------------------------------

(def ^:private fallback-policies
  "Used only when hive-addon.lifecycle.policy is not resolvable."
  #{:eager :lazy :pinned})

(def ^:private fallback-idle-ms
  "hive-addon.lifecycle.policy/default-idle-ms, when that is not resolvable."
  1800000)

(defn policy-schema
  "Malli enum of the lifecycle policies hive-addon knows, read from
   hive-addon.lifecycle.policy/policies at call time so a policy added there
   needs no edit here."
  []
  (into [:enum] (sort (or (some-> (soft 'hive-addon.lifecycle.policy/policies) deref)
                          fallback-policies))))

(m/=> policy-schema [:=> [:cat] [:vector {:min 2} :keyword]])

(defn pin-decl
  "Pure. The LifecycleDecl a `pin` call sets, or {:error msg}.

   POLICY is the raw string (default \"pinned\") and must be a member of
   POLICY-ENUM. IDLE-MS, when absent, is RESET to BASELINE-IDLE-MS: set-policy!
   MERGES its decl, so omitting :idle-ms used to keep whatever an earlier pin
   had set rather than what the addon declares."
  [{:keys [policy idle_ms]} policy-enum baseline-idle-ms]
  (let [p (keyword (or policy "pinned"))]
    (cond
      (not (m/validate policy-enum p))
      {:error (str "policy " (pr-str policy) " rejected: "
                   (str/join "; " (me/humanize (m/explain policy-enum p))))}

      (and (some? idle_ms) (not (pos-int? idle_ms)))
      {:error (str "idle_ms must be a positive integer; got " (pr-str idle_ms))}

      :else
      {:policy p :idle-ms (or idle_ms baseline-idle-ms)})))

(def PinDecl
  "pin-decl's answer: the LifecycleDecl to set, or the refusal text."
  [:or
   [:map [:policy :keyword] [:idle-ms :int]]
   [:map [:error :string]]])

(m/=> pin-decl [:=> [:cat [:maybe :map] :some :int] PinDecl])

(defmulti dormant-pin-note
  "What to tell the caller when POLICY is set on an addon in PHASE. A policy
   change never mounts anything; for a policy that implies mounted-ness, a
   dormant addon needs an explicit activate. Dispatches on the policy; a new
   policy that implies mounting is one defmethod."
  (fn [policy _phase _addon] policy))

(defmethod dormant-pin-note :default [_ _ _] nil)

(defn- mounted-policy-note
  [policy phase addon]
  (when (contains? #{:dormant :failed} phase)
    (str "policy " policy " recorded, but " addon " is " (name phase)
         ": a policy change does not mount it. Run {:command \"activate\" :addon \""
         addon "\"} to mount it now.")))

(defmethod dormant-pin-note :eager [p ph a] (mounted-policy-note p ph a))
(defmethod dormant-pin-note :pinned [p ph a] (mounted-policy-note p ph a))

(defn- baseline-idle-ms
  "The idle-ms ADDON's manifest and the host defaults resolve to, ignoring any
   runtime pin; hive-addon's default when that cannot be resolved."
  [mgr addon]
  (or (try
        (when-let [resolve-all (soft 'hive-addon.lifecycle.policy/resolve-all)]
          (get-in (resolve-all @(:specs mgr) (select-keys (:opts mgr) [:defaults :overrides]))
                  [addon :idle-ms]))
        (catch Throwable t
          (log/warn "declared idle-ms unresolvable; using hive-addon's default"
                    {:addon addon :error (ex-message t)})
          nil))
      (some-> (soft 'hive-addon.lifecycle.policy/default-idle-ms) deref)
      fallback-idle-ms))

(defn accepts-arity?
  "True when fn var V declares an arglist of exactly N params."
  [v n]
  (boolean (some #(= n (count %)) (:arglists (meta v)))))

(m/=> accepts-arity? [:=> [:cat :any nat-int?] :boolean])

(defn set-policy-call!
  "Call SET-POLICY! (a var) with the force flag when it takes one (4-arity);
   against an older hive-addon, call the 3-arity and say that force was not
   honoured. Returns {:lifecycle lc} plus :force-unsupported? when it mattered."
  [set-policy! mgr addon decl force?]
  (if (accepts-arity? set-policy! 4)
    {:lifecycle (set-policy! mgr addon decl {:force? force?})}
    (cond-> {:lifecycle (set-policy! mgr addon decl)}
      force? (assoc :force-unsupported? true))))

(m/=> set-policy-call! [:=> [:cat ifn? :any :any :map :any]
                        [:map [:lifecycle :any] [:force-unsupported? {:optional true} [:= true]]]])

(defn handle-pin
  "Set an addon's lifecycle policy at runtime (default :pinned). The policy is
   validated against hive-addon's policy enum; idle_ms, when absent, resets to
   the addon's declared value; and a mounting policy set on a dormant addon
   says so, because it does not mount it. A refused change (e.g. :lazy on a
   surface-less addon without force) answers :ok? false with :refused."
  [{:keys [addon force] :as params}]
  (if-not addon
    (missing-param-error :addon "{:command \"pin\" :addon \"hive.carto\" :policy \"lazy\"}")
    (with-manager
      (fn [mgr]
        (let [decl (pin-decl params (policy-schema) (baseline-idle-ms mgr addon))]
          (if-let [msg (:error decl)]
            (mcp-error msg)
            (let [{lc :lifecycle :keys [force-unsupported?]}
                  (set-policy-call! (soft 'hive-addon.lifecycle/set-policy!) mgr addon decl (true? force))
                  refused (:refused lc)
                  phase   (some-> (soft 'hive-addon.lifecycle/phase) (apply [mgr addon]))
                  note    (dormant-pin-note (:policy decl) phase addon)]
              (mcp-json (cond-> {:addon/id addon :lifecycle lc :phase phase :ok? (nil? refused)}
                          refused            (assoc :refused refused)
                          note               (assoc :note note)
                          force-unsupported? (assoc :force-unsupported? true
                                                    :force-note "this hive-addon's set-policy! takes no force flag; force was not applied"))))))))))

(m/=> handle-pin [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-sweep
  "Evict every idle lazy addon and close idle parts now."
  [_params]
  (with-manager #(mcp-json (update ((soft 'hive-addon.lifecycle/sweep!) %) :plan dissoc :kept))))

(m/=> handle-sweep [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn- core-remounter
  "The addon widening a core reload hands hive-mcp.hot.core: remount every
   mounted addon whose constructor namespace the pass loaded, plus its
   dependents, through the same bridge `reload` uses. nil when no addon is
   mounted, so the core reload proceeds without widening."
  []
  (let [{:keys [specs host error]} (prepared)]
    (when-not error
      (fn [loaded]
        (let [loaded (set loaded)
              seeds  (into #{}
                           (comp (filter #(contains? loaded (str (:addon/init-ns %))))
                                 (map :addon/id))
                           specs)]
          (if (seq seeds)
            (summarize ((soft 'hive-addon.hot/reload-seeds!) host specs seeds
                        (assoc (reload-opts) :ns-reloaded? true :trigger :core-reload)))
            {:seeds [] :note "no mounted addon's constructor namespace was loaded"}))))))

(defn handle-core-plan
  "What a reload of hive-mcp's own source would do: the pending namespaces,
   the cascade, what the interlock pins and what state it keeps. Effect-free
   apart from extending hive-hot with core's root."
  [_params]
  (mcp-json (core-hot/plan)))

(m/=> handle-core-plan [:=> [:cat [:maybe :map]] tc/McpResponse])

(defn handle-core-reload
  "Reload the changes under hive-mcp's own source root: protocol definers
   pinned, state holders kept, then the live records re-seated (:reseated),
   the tool table and the surface refreshed and every addon whose constructor
   namespace was loaded remounted."
  [_params]
  (let [report (core-hot/reload! {:ports (assoc (core-hot/default-ports)
                                                :host/remount! (core-remounter))})]
    (log/info "hot core-reload" (select-keys report [:ok? :loaded :failed :error :ms :reseated]))
    (mcp-json report)))

(m/=> handle-core-reload [:=> [:cat [:maybe :map]] tc/McpResponse])

(def canonical-handlers
  "The `hot` verbs, stored as VARS so a reload of this namespace reaches the
   table (20260817195749-0d407e9c). The first of hive-mcp's 55 dispatch maps to
   be converted, and the worked example the rest follow: flat, every value a
   bare symbol naming a local defn, nothing here that inspects a handler rather
   than calling it.

   Reading it through a var is safe because `tools/cli.clj` classifies every
   tree node through `dispatch/current` (commit cdd876f7). It was NOT safe
   before that, which is the precondition the conversion card names.

   Extending it is ONE entry, never an edit elsewhere:
     - a verb that forwards to hive-addon.lifecycle is a `lifecycle-verb`
       descriptor (see the seam above handle-activate);
     - a verb that forwards to a (bridge host specs target opts) fn is a
       `host-verb` descriptor, as `eject` is;
     - the advertised `command` enum is derived from these keys (tool-def);
     - an addon adds a verb WITHOUT touching this map by contributing a
       command under \"hot\" (hive-addon.registry.commands), which
       build-merged-handler merges in per call."
  {:reload      #'handle-reload
   :reload-all  #'handle-reload-all
   :inject      #'handle-inject
   :eject       #'handle-eject
   :unmount     #'handle-unmount
   :watch       #'handle-watch
   :unwatch     #'handle-unwatch
   :list        #'handle-list
   :status      #'handle-status
   :strategies  #'handle-strategies
   :core-plan   #'handle-core-plan
   :core-reload #'handle-core-reload
   :lifecycle   #'handle-lifecycle
   :activate    #'handle-activate
   :evict       #'handle-evict
   :pin         #'handle-pin
   :sweep       #'handle-sweep})


(def handlers canonical-handlers)

(def handle-hot
  "Routes the core `hot` commands plus whatever addons contribute under
   \"hot\". Named, so the tool-def can register it BY VAR: a handler folded
   into the tool map by value never sees a reload of its own namespace
   (20260817195749-0d407e9c). The tool that performs reloads is the one it
   would be most absurd to leave unreloadable."
  (composite/build-merged-handler "hot" #'canonical-handlers))

(defn command-enum
  "The advertised `command` values: every canonical verb, sorted, plus help.
   Derived, so registering a verb in canonical-handlers advertises it."
  []
  (conj (vec (sort (map name (keys canonical-handlers)))) "help"))

(m/=> command-enum [:=> [:cat] [:vector {:min 1} :string]])

(def tool-def
  {:name "hot"
   :consolidated true
   :description
   (str "Hot-reload and inject IAddon instances via hive-hot. reload (rebuild one "
        "addon from its mount manifest and cascade to every addon holding its "
        "instance; the namespace reload is scoped to the addon's own source roots "
        "and reports what it declined under :hot/ns-skipped; force re-reads those "
        "roots even when disk is unchanged), reload-all (every "
        "mounted addon with reloadable source, in dependency order; the rest are "
        "reported under :skipped with a reason), inject (mount an addon that was NOT on "
        "the classpath at boot: a project dir, source dir or jar; it first checks how the image could "
        "undo it and answers :hot/undo (what an eject would retain until a restart), refusing when "
        "nothing can undo it unless force, or when require_undo asks for hive-addon's eject! and the "
        "image lacks it), eject (plug an addon "
        "OUT by id or by the path it was injected from; refused with :hot/blocking while "
        "mounted addons depend on it unless cascade, which remounts them without it; what "
        "cannot be removed, e.g. classpath URLs, is reported as retained), unmount (eject on "
        "the railway via plug-out!: the same plug-out, its refusals answered as :ok? false with "
        ":reason :hot/eject-refused | :hot/eject-unknown | :hot/eject-failed and :message), watch/unwatch "
        "(file-watcher: edit an addon's source and it remounts itself), list "
        "(per-addon strategy + source-kind + whether it is reloadable at all), "
        "status (includes the no-reload set split into core and addon pins), "
        "strategies. Only addons wired as :local/root deps have reloadable "
        "source; jar-backed addons report :restart-required. "
        "core-plan / core-reload: hive-mcp's OWN source, the same way. core-plan lists the "
        "pending namespaces, the cascade, what the interlock pins (protocol definers) and "
        "keeps (state holders); core-reload runs it, re-seats live records (:reseated), then "
        "refreshes the tool table and the surface and remounts any addon whose constructor "
        "namespace was loaded. "
        "Addon lifecycle (when :services :addons :lifecycle :enabled?): lifecycle (per-addon "
        "phase, policy, idle time, parts), activate (mount a dormant addon now), evict (release "
        "an addon to dormant stubs; force for pinned/eager; a refusal is :ok? false :refused? "
        "true with :reason), pin (set a validated policy at runtime; it never mounts a dormant "
        "addon; force allows :lazy on a surface-less addon), "
        "sweep (evict every idle lazy addon and close idle parts now). "
        "Use command='help' to list all.")
   :inputSchema
   {:type "object"
    :properties
    {"command" {:type "string"
                :enum (command-enum)
                :description "Hot-reload operation to perform"}
     "addon" {:type "string"
              :description "[reload/eject/unmount/lifecycle verbs] Addon id, e.g. \"hive.carto\". Dependents cascade automatically on reload."}
     "namespace" {:type "string"
                  :description "[reload] Constructor namespace to reload instead of an addon id — seeds every addon built from it."}
     "strategy" {:type "string"
                 :description "[reload] Override the reload strategy for this addon (e.g. \"remount\", \"in-place\", \"inert\"). Omit to let the chain select."}
     "path" {:type "string"
             :description "[inject/eject/unmount] Absolute path of the addon: a project dir (its deps.edn :paths go on the classpath), a source dir, or a jar. inject mounts its META-INF/hive-addons manifests (addons already mounted are left alone); eject plugs out what was injected from it."}
     "resolve_deps" {:type "boolean"
                     :description "[inject] Also hand the project's deps.edn :deps to clojure.repl.deps/add-libs before mounting (needs a tools.deps basis in the running image). Default false."}
     "require_undo" {:type "boolean"
                     :description "[inject] Refuse before mounting unless hive-addon's eject!/plug-out! can take the inject back out (registry, surface and hive-hot dir claims released, drained, cascading). No undo removes classpath entries or loaded namespaces: :hot/undo :retains lists what stays until a restart. Without it an inject that only the host-native fallback can undo proceeds with a :warning, and one nothing can undo is refused unless force. true or \"true\". Every inject answer carries :hot/undo {mode undoable? drains? cascades? retains restart-required? message} and :hot/undo-mode."}
     "cascade" {:type "boolean"
                :description "[eject/unmount] Also tear down the mounted addons that depend on the target and remount them without it. Default false: such an eject is refused."}
     "force" {:type "boolean"
              :description "[reload] Re-read every file under the addon's source roots, and reload their dependents, even when nothing changed on disk: repairs an image that diverged from its mounted source (a load-file from another checkout). [eject/unmount] Plug out even when calls are still in flight after drain_ms (the report says :forced?). [evict] Also evict a pinned or eager addon. [pin] Allow :lazy on an addon with no surface a stub could advertise. [inject] Mount even when this image cannot undo the inject (only a restart removes it). Default false."}
     "force_memory" {:type "boolean"
                     :description "[reload/reload-all] Operator override: run a forced reload or reload-all even when the host is short of memory (MemAvailable under 15 GB, or SwapFree under 10% of SwapTotal). Without it such a call is refused with :reason :hot/memory-low and the numbers; a plain reload of one changed addon is never gated. Default false."}
     "drain_ms" {:type "integer"
                 :description "[eject/unmount] How long to wait for the addon's calls in flight before teardown; new calls are refused meanwhile. Still running after it: refused as busy (nothing torn down) unless force. Default 30000."}
     "policy" {:type "string"
               :enum (mapv name (rest (policy-schema)))
               :description "[pin] Lifecycle policy to set at runtime; pin defaults to \"pinned\"."}
     "idle_ms" {:type "integer"
                :description "[pin] Idle time in ms before a lazy addon may be evicted. Omitted: reset to the addon's declared value."}}
    :required ["command"]}
   :handler #'handle-hot})

(defmethod tool-contract/tool-presentation "hot" [_]
  ;; reload and eject replace or remove loaded code.
  {:title "Hot reload"
   :annotations {:destructiveHint true :openWorldHint false}})

(def tools [tool-def])

(malli.core/=> bridge-available? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat] :boolean])

(m/=> soft [:=> [:cat :qualified-symbol]
            [:maybe [:fn {:gen/elements [#'clojure.core/inc]} var?]]])
