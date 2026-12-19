(ns hive-mcp.addons.runtime-ports
  "Composition-root adapters injected into IAddon config under :runtime/ports.

   This namespace is the only place where the generic addon port vocabulary is
   bound to hive-mcp implementations. Adapters resolve lazily to keep manifest
   parsing free of startup-order and require-cycle hazards."
  (:require [malli.core :as m]
            [hive-mcp.addons.schema :as schema]
            [hive-mcp.addons.metrics :as addon-metrics]))

(defn- resolve!
  [sym]
  (or (requiring-resolve sym)
      (throw (ex-info (str "Runtime port target unavailable: " sym)
                      {:error :addon/runtime-port-target-unavailable
                       :symbol sym}))))

(defn- call
  [sym & args]
  (apply (resolve! sym) args))

(defn invoke-registered-tool!
  "Invoke a registered callable tool from a fresh catalog, including hidden tools.
   The call is timed under [:addon/invoke <tool-name>] (hive-mcp.addons.metrics)."
  [catalog tool-name arguments]
  (let [spec (some #(when (= tool-name (:name %)) %) (catalog))]
    (when-not (and spec (ifn? (:handler spec)))
      (throw (ex-info "Host tool unavailable." {:error :addon/tool-unavailable})))
    (addon-metrics/timed-call [:addon/invoke (addon-metrics/label tool-name)]
                              #((:handler spec) arguments))))

(defn host-catalog
  "Pure. The tools a :tools/invoke caller can reach: `advertised` (the MCP
   surface) first, then each `roster` row ([name handler-sym], the
   consolidated leaf tools) the surface does not advertise. `hivemind` is such
   a leaf: reached through multi and swarm, never advertised, so an addon's
   (invoke \"hivemind\" {:command \"shout\" ...}) found no tool and its shout
   went nowhere. A roster handler is resolved through `resolve-fn` only when
   called, so building the catalog loads no tool namespace; one that does not
   resolve refuses like an unknown tool."
  [advertised roster resolve-fn]
  (let [seen (into #{} (map :name) advertised)]
    (into (vec advertised)
          (keep (fn [[tool-name sym]]
                  (when-not (contains? seen tool-name)
                    {:name    tool-name
                     :handler (fn [arguments]
                                (if-let [h (resolve-fn sym)]
                                  (h arguments)
                                  (throw (ex-info "Host tool unavailable."
                                                  {:error :addon/tool-unavailable
                                                   :tool tool-name}))))})))
          roster)))

(defn shared-jvm?
  "True when an Integrant system is up in THIS JVM: the process that serves
   every agent. An addon must not run code under analysis here (instrumenting a
   var or load-file'ing a patch hits every other agent), so it routes that work
   to a worker JVM instead. Only the host can answer this; an addon that probed
   for hive-mcp namespaces itself would be coupled to one host.

   Resolves the system var only if `hive-mcp.server.core` is ALREADY loaded: a
   dev, test or worker JVM must not load the server (and its store components)
   just to be told it is not the server. Arity 1 injects the var lookup."
  ([] (shared-jvm? #(some-> (find-ns 'hive-mcp.server.core) (ns-resolve 'system))))
  ([system-var-fn]
   (boolean (some-> (system-var-fn) deref))))

(defn slave->ling
  "Project a swarm slave map onto the :hive-emacs/ling shape. Pure; nil in,
   nil out. hive-emacs speaks :ling/*, the swarm DataScript speaks :slave/*."
  [slave]
  (when slave
    (cond-> {:ling/id (:slave/id slave)}
      (contains? slave :slave/status)     (assoc :ling/status (:slave/status slave))
      (contains? slave :slave/project-id) (assoc :ling/project-id (:slave/project-id slave)))))

(defn ling-updates->slave
  "Rename :ling/* UPDATES to the raw :slave/* attributes `update-slave!`
   takes (unlike `add-slave!`, which takes short keys). Pure."
  [updates]
  (cond-> {}
    (contains? updates :ling/status)     (assoc :slave/status (:ling/status updates))
    (contains? updates :ling/project-id) (assoc :slave/project-id (:ling/project-id updates))))

(defn emacs-ling-ports
  "The :emacs/* swarm adapters hive-emacs.runtime-ports needs for daemon
   redistribution and autoheal (hive-emacs.addon/direct-port-keys maps
   :emacs/lookup-ling-fn -> :lookup-ling-fn etc). CALL-FN resolves and calls
   a host symbol; arity 0 uses the lazy `call` over the swarm datascript
   delegates."
  ([] (emacs-ling-ports call))
  ([call-fn]
   {:emacs/lookup-ling-fn
    (fn [ling-id]
      (slave->ling (call-fn 'hive-mcp.swarm.datascript.queries/get-slave ling-id)))

    :emacs/tasks-for-ling-fn
    (fn [ling-id status]
      (vec (call-fn 'hive-mcp.swarm.datascript.queries/get-tasks-for-slave ling-id status)))

    :emacs/fail-task-fn
    (fn [task-id status]
      (call-fn 'hive-mcp.swarm.datascript.lings/fail-task! task-id status)
      {:success true})

    :emacs/release-claims-fn
    (fn [ling-id]
      (call-fn 'hive-mcp.swarm.datascript.lings/release-claims-for-slave! ling-id))

    :emacs/update-ling-fn
    (fn [ling-id updates]
      (call-fn 'hive-mcp.swarm.datascript.lings/update-slave!
               ling-id (ling-updates->slave updates)))}))

(defn terminal-ports
  "The terminal and spawn-context ports a vessel addon uses to contribute a
   ling terminal without naming the host: hive-emacs registers its :claude
   terminal through :terminal/register!. CALL-FN resolves and calls a host
   symbol; arity 0 uses the lazy `call`."
  ([] (terminal-ports call))
  ([call-fn]
   {:terminal/register!
    (fn [terminal-id terminal]
      (call-fn 'hive-mcp.agent.ling.terminal-registry/register-terminal! terminal-id terminal))

    :terminal/deregister!
    (fn [terminal-id]
      (call-fn 'hive-mcp.agent.ling.terminal-registry/deregister-terminal! terminal-id))

    :catchup/spawn-context
    (fn [cwd]
      (call-fn 'hive-mcp.tools.catchup/spawn-context cwd))}))

(defn embed-interactive
  "Embed `texts` for `memory-type` in the CALLER's admission lane: an
   interactive caller (a search query embedded once and reused across scopes)
   must not queue behind bulk chunks, which is what the :embedding/embed-batch
   port does on purpose (hive-mcp.embeddings.bulk, :batch lane). One provider
   call, no chunking, no lane rebinding. Answers one vector per text in order,
   or nil when no provider is configured for the type. CALL-FN resolves and
   calls a host symbol; arity 2 uses the lazy `call`."
  ([memory-type texts] (embed-interactive call memory-type texts))
  ([call-fn memory-type texts]
   (when-let [provider (:provider
                        (call-fn 'hive-mcp.embeddings.service/resolve-provider-for-type
                                 memory-type))]
     (vec (call-fn 'hive-mcp.embeddings.protocol/embed-batch provider (vec texts))))))

(defn runtime-ports
  "Return a fresh map of host-neutral function ports for addon injection."
  []
  (merge
  {:workflow/engine
   (fn [] (call 'hive-workflows.mcp/engine))

   :tools/invoke
   ;; The advertised surface plus the unadvertised consolidated leaves
   ;; (hivemind): hive-emacs's cider reaper shouts through this port.
   (partial invoke-registered-tool!
            #(host-catalog (call 'hive-mcp.tools.registry/get-advertised-tools)
                           @(resolve! 'hive-mcp.tools.consolidated.roster/consolidated-tools)
                           requiring-resolve))

   :memory/store
   (fn [slot]
     (get (call 'hive-mcp.protocols.memory/registered-stores) slot))

   :embedding/embed-batch
   (fn [memory-type texts]
     (when-let [provider (:provider
                          (call 'hive-mcp.embeddings.service/resolve-provider-for-type
                                memory-type))]
       ;; Bulk work: :batch lane, chunked, so it cannot starve interactive embeds.
       (call 'hive-mcp.embeddings.bulk/embed-batch! provider texts)))

   :embedding/embed-interactive
   ;; Interactive work (a query vector): the caller's lane, one provider call.
   ;; Never the :batch lane, so a search does not wait behind bulk chunks.
   (fn [memory-type texts]
     (embed-interactive memory-type texts))

   :embedding/provider
   (fn []
     (call 'hive-mcp.embeddings.active/get-embedding-provider))

   :embedding/configured?
   (fn []
     (call 'hive-mcp.embeddings.active/embedding-configured?))

   :kg/register-schema!
   (fn [schema]
     (call 'hive-mcp.knowledge-graph.schema/register-kg-schema! schema))

   :kg/infer-scope
   (fn [path]
     (call 'hive-mcp.project.scope/infer-scope-from-path path))

   :kg/resolve-project-id
   (fn [project-id]
     (call 'hive-mcp.project.scope/resolve-project-id project-id))

   :kg/query
   (fn
     ([slot query]
      (call 'hive-mcp.knowledge-graph.slots/query slot query))
     ([slot query inputs]
      (call 'hive-mcp.knowledge-graph.slots/query slot query inputs)))

   :host/shared-jvm?
   (fn [] (shared-jvm?))

   :extension/get
   (fn [k]
     (call 'hive-mcp.extensions.registry/get-extension k))

   :extension/keys
   (fn []
     (call 'hive-mcp.extensions.registry/registered-keys))

   :extension/register!
   (fn [k value]
     (call 'hive-mcp.extensions.registry/register! k value))

   :extension/contribute-commands!
   (fn [tool-name addon-id commands]
     (call 'hive-mcp.extensions.registry/contribute-commands!
           tool-name addon-id commands))

   :extension/retract-contributions!
   (fn [addon-id]
     (call 'hive-mcp.extensions.registry/retract-all-by-addon! addon-id))}
  ;; hive-emacs daemon redistribution / autoheal swarm ports (:emacs/*), and
  ;; the terminal ports a vessel contributes its ling terminal through.
  (merge (emacs-ling-ports) (terminal-ports))))

;; Contracts

(def Ports
  "A map of keyword -> callable port."
  [:map-of :keyword schema/Invokable])

(m/=> invoke-registered-tool! [:=> [:cat schema/Invokable :any :any] :any])

(m/=> host-catalog [:=> [:cat [:maybe [:sequential :map]]
                         [:maybe [:sequential [:tuple :string :symbol]]]
                         schema/Invokable]
                    [:vector [:map [:name :string]]]])

(m/=> shared-jvm?
      [:function
       [:=> [:cat] :boolean]
       [:=> [:cat schema/Invokable] :boolean]])

(m/=> slave->ling [:=> [:cat [:maybe :map]] [:maybe :map]])

(m/=> ling-updates->slave [:=> [:cat :map] :map])

(m/=> emacs-ling-ports
      [:function
       [:=> [:cat] Ports]
       [:=> [:cat schema/Invokable] Ports]])

(m/=> runtime-ports [:=> [:cat] Ports])

(m/=> embed-interactive
      [:function
       [:=> [:cat :any [:sequential :string]] [:maybe [:vector :any]]]
       [:=> [:cat schema/Invokable :any [:sequential :string]] [:maybe [:vector :any]]]])

(m/=> terminal-ports
      [:function
       [:=> [:cat] Ports]
       [:=> [:cat schema/Invokable] Ports]])

(m/=> call [:=> [:cat :qualified-symbol [:* :any]] :any])
