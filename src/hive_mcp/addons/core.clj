(ns hive-mcp.addons.core
  "Addon registry — domain operations on addon instances.

   Addons implement the IAddon protocol from addons.protocol.
   This module provides the registry lifecycle:
   - register-addon! / unregister-addon!
   - init-addon! / shutdown-addon! / init-all! / shutdown-all!
   - list-addons / active-addon-tools / addons-with-capability
   - registry-status / reset-registry!"
  (:require [clojure.set]
            [hive-addon.protocol :as proto]
            [hive-mcp.addons.tool-claims :as claims]
            [hive-mcp.dns.result :as r]
            [hive-mcp.extensions.registry :as ext]
            [hive-spi.guard.ports :as gp]
            [taoensso.timbre :as log]
            [hive-mcp.addons.runtime-ports :as runtime-ports]
            [hive-mcp.extensions.dispatch-wrap :as dispatch-wrap]
            [hive-mcp.addons.schema :as schema]
            [malli.core :as m]
            [hive-mcp.addons.metrics :as addon-metrics]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defonce ^:private addon-registry (atom {}))

(defonce ^:private registration-seq (atom 0))

(defn- registry-core-tools
  "The host's core tool defs from hive-mcp.tools.registry, resolved at call
   time. [] (with an error logged) when the registry cannot be loaded."
  []
  (if-let [f (r/rescue nil (requiring-resolve 'hive-mcp.tools.registry/core-tools))]
    (vec (f))
    (do (log/error "Core tool registry unavailable; addon tools are resolved against no core names")
        [])))

(def ^:dynamic *core-tools*
  "Port: 0-arity fn answering the host's core tool defs, read on every tool
   resolution. Addon tools are resolved against the names it returns."
  registry-core-tools)

(defn register-addon!
  "Register an addon in the global registry."
  [addon]
  {:pre [(satisfies? proto/IAddon addon)]}
  (let [id (proto/addon-id addon)]
    (if (some? (get-in @addon-registry [id :addon]))
      (do
        (log/warn "Addon already registered" {:addon id})
        {:success? false
         :addon-name id
         :errors [(str "Addon " id " is already registered")]})
      (do
        (swap! addon-registry assoc id
               {:addon addon
                :state :registered
                :registered-at (java.time.Instant/now)
                :reg-seq (swap! registration-seq inc)
                :init-time nil
                :init-result nil})
        (log/info "Addon registered" {:addon id
                                      :type (proto/addon-type addon)
                                      :capabilities (proto/capabilities addon)})
        {:success? true
         :addon-name id}))))

(m/=> register-addon! [:=> [:cat schema/AddonCandidate] schema/AddonOutcome])

(defn get-addon
  "Get addon by id from the registry."
  [id]
  (get-in @addon-registry [id :addon]))

(defn get-addon-entry
  "Get full addon registry entry with state metadata."
  [id]
  (get @addon-registry id))

(defn addon-registered?
  "Check if an addon is registered."
  [id]
  (contains? @addon-registry id))

(defn list-addons
  "List all registered addons with their state."
  []
  (->> @addon-registry
       (mapv (fn [[id {:keys [addon state registered-at init-time]}]]
               (cond-> {:name id
                        :type (when addon (proto/addon-type addon))
                        :state state
                        :registered-at registered-at
                        :init-time init-time
                        :capabilities (when addon (proto/capabilities addon))}
                 (nil? addon) (assoc :addon nil))))))

(def kept-hook-keys
  "Hook keys a teardown leaves registered. The next mount replaces them in one
   step (`ext/register!`), so a caller never finds the seam empty while its
   addon is remounted. Only for a hook whose addon keeps answering after its
   shutdown!, as hive.guard does: its last guard judges until the next one is
   seated. A remount used to take the seam away first, and every call that
   arrived before the new guard was up ran unjudged."
  #{gp/decide-ext-key})

(defn- retract-hook!
  "Deregister the extension hook `k`, unless a teardown keeps it."
  [k]
  (when-not (contains? kept-hook-keys k)
    (ext/deregister! k)))

(declare shutdown-addon!)

(defn- retract-owned-by!
  "Retract every owner-keyed registration addon `id` may have made, without
   calling the addon's own shutdown!. For an entry that is not :active (an
   init that failed part-way), where `shutdown-addon!` skips teardown.
   Each step is idempotent: retracting what was never registered is a no-op."
  [id]
  (let [{:keys [addon init-result hook-keys]} (get-addon-entry id)]
    (when-let [exts (:extensions (:metadata init-result))]
      (when (map? exts)
        (doseq [k (keys exts)] (ext/deregister! k))))
    (doseq [k hook-keys
            :when (not (#{"multi" "saa" "plan" "wf" "op-schema"} (namespace k)))]
      (retract-hook! k))
    (doseq [sym '[hive-mcp.multi.registry/deregister-by-owner!
                  hive-mcp.saa.registry/deregister-by-owner!
                  hive-mcp.plan.field-registry/deregister-by-owner!
                  hive-mcp.workflows.strategy-registry/deregister-by-owner!
                  hive-mcp.spi.op-schema-registry/deregister-by-owner!]]
      ((requiring-resolve sym) id))
    (when addon
      (doseq [t (r/rescue [] (proto/tools addon))]
        ;; OWNER-scoped: withdraw only this addon's claim on the name, so a
        ;; tool a merged partner or the host also holds survives the teardown.
        (ext/deregister-tool! id (:name t))))
    (ext/retract-all-by-addon! id)
    (ext/retract-schemas-by-owner! id)
    nil))

(defn unregister-addon!
  "Unregister an addon, calling shutdown! first if active.

   Teardown is owner-safe and goes through the same path as `shutdown-addon!`,
   so tools, schema extensions, composite contributions, hooks, workflow
   strategies and every other owner-keyed registration are retracted BEFORE
   the registry entry is removed. An addon left in :error may have registered
   part of its surface before failing, so its owner-keyed contributions are
   retracted best-effort as well, and so are those of an active addon whose
   shutdown failed part-way. A shutdown failure is logged and reported
   under :shutdown-errors; the entry is removed regardless, so a second
   unregister answers not-registered instead of failing again."
  [id]
  (if-let [{:keys [state]} (get-addon-entry id)]
    (let [retract! (fn []
                     (let [result (r/try-effect* :addon/retract-error
                                                 (retract-owned-by! id))]
                       (when (r/err? result)
                         (log/error "Addon retraction failed during unregister"
                                    {:addon id :error (:message result)})
                         (:message result))))
          shutdown-errors
          (case state
            :active
            (let [result (shutdown-addon! id)]
              (when-not (:success? result)
                (log/warn "Addon shutdown had errors during unregister"
                          {:addon id :errors (:errors result)})
                ;; A shutdown that threw part-way skipped the steps after the
                ;; throw (schema retraction runs after the addon's own
                ;; shutdown!), so retract the owner-keyed surface again before
                ;; the entry, and with it the ownership record, is removed.
                (let [retract-error (retract!)]
                  (cond-> (vec (:errors result))
                    retract-error (conj retract-error)))))

            :error
            (when-let [retract-error (retract!)]
              [retract-error])

            nil)]
      (swap! addon-registry dissoc id)
      (log/info "Addon unregistered" {:addon id})
      (cond-> {:success? true :addon-name id}
        (seq shutdown-errors) (assoc :shutdown-errors shutdown-errors)))
    (do
      (log/warn "Addon not found for unregister" {:addon id})
      {:success? false
       :addon-name id
       :errors [(str "Addon " id " is not registered")]})))

(defn addon-declared-config
  "Declarative config for addon `id`, read from the global config's `:addons`
   map. Returns {} when absent, non-map, or unreadable.

   requiring-resolve rather than a static :require: hive-mcp.config.core pulls
   in the whole config stack, and this namespace sits on the addon boot path."
  [id]
  (or (try
        (when-let [get-in-config (requiring-resolve 'hive-mcp.config.core/get-in-config)]
          (let [m (get-in-config [:addons id])]
            (when (map? m) m)))
        (catch Throwable _ nil))
      {}))

(defn- init-config
  "Addon init config, composed at start-time from three layers, weakest first:

     1. the addon's declared config under `:addons <id>` in the global config
     2. `opts` handed in by the caller
     3. `:runtime/ports`, filled in when neither layer carries one

   Later layers win. An addon mounted programmatically therefore receives the
   same declared configuration as one mounted from a manifest, so a setting is
   not silently lost by choosing one mount path over the other."
  [id opts]
  (let [merged (merge (addon-declared-config id) (or opts {}))]
    (if (contains? merged :runtime/ports)
      merged
      (assoc merged :runtime/ports (runtime-ports/runtime-ports)))))

;; -----------------------------------------------------------------------------
;; init-addon! stages (CPPB): initialize -> register surface -> record outcome
;; -----------------------------------------------------------------------------

(def ^:private owner-keyed-registrars
  "Hook-key namespace -> the owner-keyed registry its hooks register into.
   A hook key outside these namespaces goes to the extension registry."
  {"multi"     'hive-mcp.multi.registry/register-by-key!
   "saa"       'hive-mcp.saa.registry/register-by-key!
   "plan"      'hive-mcp.plan.field-registry/register-by-key!
   "wf"        'hive-mcp.workflows.strategy-registry/register-by-key!
   "op-schema" 'hive-mcp.spi.op-schema-registry/register-by-key!})

(defn- register-schema-extensions!
  "Register the addon's per-tool schema extensions under its id."
  [id addon]
  (let [schema-exts (proto/schema-extensions addon)]
    (when (seq schema-exts)
      (doseq [[tool-name props] schema-exts]
        (ext/register-schema! id tool-name props))
      (log/debug "Addon registered schema extensions"
                 {:addon id :tools (keys schema-exts)}))
    nil))

(m/=> register-schema-extensions! [:=> [:cat :any :any] :nil])

(defn- register-metadata-extensions!
  "Register the opaque {keyword fn} extensions an init result carries under
   [:metadata :extensions]. Any other shape registers nothing and warns."
  [id result]
  (when-let [exts (:extensions (:metadata result))]
    (if (map? exts)
      (do (ext/register-many! exts)
          (log/debug "Addon registered extensions" {:addon id :keys (keys exts)}))
      (log/warn "Addon init metadata :extensions is not a {keyword fn} map; nothing registered"
                {:addon id :type (type exts)})))
  nil)

(m/=> register-metadata-extensions! [:=> [:cat :any :map] :nil])

(defn- register-hooks!
  "Register the hooks declared by the IAddon `hooks` method (legacy addons
   without it rescue to {}), each into the registry its key namespace names,
   and record the keys so shutdown removes only this addon's hooks."
  [id addon]
  (let [hooks-map (r/rescue {} (proto/hooks addon))]
    (when (seq hooks-map)
      (doseq [[k v] hooks-map]
        (if-let [registrar (get owner-keyed-registrars (namespace k))]
          ((requiring-resolve registrar) id k v)
          (ext/register! k v)))
      (swap! addon-registry assoc-in [id :hook-keys] (set (keys hooks-map)))
      (log/debug "Addon registered hooks" {:addon id :keys (keys hooks-map)}))
    nil))

(m/=> register-hooks! [:=> [:cat :any :any] :nil])

(defn- register-addon-surface!
  "Pipeline: everything an initialized addon contributes, in order: schema
   extensions, metadata extensions, root tools, hooks. Then rebuild the
   advertised surface, so a remount re-seats the registry WITH the addon's
   root tools (the refresh its initialize! triggered ran before they were
   registered; tool-friction 20261020202536-3357f82c)."
  [id addon result]
  (register-schema-extensions! id addon)
  (register-metadata-extensions! id result)
  (doseq [t (proto/tools addon)]
    ;; The ADDON is the owner of its root tools (hive-mcp.extensions.tool-clash):
    ;; a name the host or the core already holds is refused and logged, and a
    ;; reload of the SAME addon replaces its own claim.
    (ext/register-tool! id t))
  (register-hooks! id addon)
  (when-let [names (seq (keep :name (r/rescue [] (proto/tools addon))))]
    (ext/notify-tools-registered! id names))
  nil)

(m/=> register-addon-surface! [:=> [:cat :any :any :map] :nil])

(defn- activate-addon!
  "Boundary: an initialize! that succeeded marks the addon :active, records
   when and what, and registers its surface."
  [id addon result elapsed-ms]
  (swap! addon-registry update id assoc
         :state :active :init-time (java.time.Instant/now) :init-result result)
  (register-addon-surface! id addon result)
  (log/info "Addon initialized" {:addon id :elapsed-ms elapsed-ms})
  (assoc result :addon-name id :elapsed-ms elapsed-ms))

(m/=> activate-addon! [:=> [:cat :any :any :map :double] :map])

(defn- reject-addon!
  "Boundary: an initialize! that answered failure marks the addon :error."
  [id result]
  (swap! addon-registry update id assoc :state :error :init-result result)
  (log/warn "Addon init failed" {:addon id :errors (:errors result)})
  (assoc result :addon-name id))

(m/=> reject-addon! [:=> [:cat :any :map] :map])

(defn- run-initialize!
  "Collect: call the addon's initialize! with its composed config, timed, and
   settle the outcome into the registry."
  [id addon opts]
  (let [start-time (System/nanoTime)
        result (addon-metrics/timed-call
                [:addon/init (addon-metrics/label id)]
                #(proto/initialize! addon (init-config id opts)))
        elapsed-ms (/ (- (System/nanoTime) start-time) 1e6)]
    (if (:success? result)
      (activate-addon! id addon result elapsed-ms)
      (reject-addon! id result))))

(m/=> run-initialize! [:=> [:cat :any :any [:maybe :map]] :map])

(defn- init-threw
  "The outcome for an init that threw: the addon is marked :error."
  [id err]
  (swap! addon-registry assoc-in [id :state] :error)
  (log/error "Addon init threw exception" {:addon id :error (:message err)})
  {:success? false :addon-name id :errors [(:message err)]})

(m/=> init-threw [:=> [:cat :any :map] schema/AddonOutcome])

(defn init-addon!
  "Initialize a registered addon.

   On success, also registers any extensions returned by the addon's
   `(proto/hooks addon)` into the extension registry, and tracks the
   set of registered keys per-addon so shutdown can remove only the
   hooks owned by this addon.

   Stages: `run-initialize!` (-> `activate-addon!` | `reject-addon!`), with
   a throw answered by `init-threw`."
  [id & [opts]]
  (if-let [{:keys [addon state]} (get-addon-entry id)]
    (if (= state :active)
      (do
        (log/info "Addon already active, skipping init" {:addon id})
        {:success? true :addon-name id :already-active? true})
      (let [init-result (r/try-effect* :addon/init-exception
                                       (run-initialize! id addon opts))]
        (if (r/err? init-result)
          (init-threw id init-result)
          (:ok init-result))))
    {:success? false
     :addon-name id
     :errors [(str "Addon " id " is not registered")]}))

(defn shutdown-addon!
  "Shutdown an active addon.

   Deregisters extensions, tools, composite contributions, schema extensions
   and hooks that were registered for this addon during init. Hook ownership
   is tracked per-addon (entry's `:hook-keys`) so shutdown only removes hooks
   this addon registered; schema extensions are owned by addon id in the
   extension registry, so only this addon's params are withdrawn.
   `kept-hook-keys` stay registered."
  [id]
  (if-let [{:keys [addon state init-result hook-keys]} (get-addon-entry id)]
    (if (not= state :active)
      (do
        (log/info "Addon not active, skipping shutdown" {:addon id :state state})
        {:success? true :addon-name id :already-inactive? true})
      (let [shutdown-result
            (r/try-effect* :addon/shutdown-exception
              ;; Deregister extensions stored during init
                           (when-let [exts (:extensions (:metadata init-result))]
                             (when (map? exts)
                               (doseq [k (keys exts)] (ext/deregister! k))
                               (log/debug "Addon deregistered extensions" {:addon id :keys (keys exts)})))
              ;; Deregister hooks (only those owned by this addon)
                           (when (seq hook-keys)
                             (doseq [k hook-keys]
                               (case (namespace k)
                                 "multi" ((requiring-resolve 'hive-mcp.multi.registry/deregister-by-key!)
                                          id k)
                                 "saa" ((requiring-resolve 'hive-mcp.saa.registry/deregister-by-key!)
                                        id k)
                                 "plan" ((requiring-resolve 'hive-mcp.plan.field-registry/deregister-by-owner!)
                                         id)
                                 "wf" ((requiring-resolve 'hive-mcp.workflows.strategy-registry/deregister-by-owner!)
                                       id)
                                 "op-schema" ((requiring-resolve 'hive-mcp.spi.op-schema-registry/deregister-by-owner!)
                                              id)
                                 (retract-hook! k)))
                             ;; Belt-and-suspenders: clear any leftover :multi/*, :saa/*, :plan/*, :wf/*, :op-schema/* entries by owner
                             ((requiring-resolve 'hive-mcp.multi.registry/deregister-by-owner!) id)
                             ((requiring-resolve 'hive-mcp.saa.registry/deregister-by-owner!) id)
                             ((requiring-resolve 'hive-mcp.plan.field-registry/deregister-by-owner!) id)
                             ((requiring-resolve 'hive-mcp.workflows.strategy-registry/deregister-by-owner!) id)
                             ((requiring-resolve 'hive-mcp.spi.op-schema-registry/deregister-by-owner!) id)
                             (log/debug "Addon deregistered hooks" {:addon id :keys hook-keys}))
              ;; Deregister tools
                           (doseq [t (proto/tools addon)]
                             (ext/deregister-tool! (:name t)))
              ;; Retract composite tool contributions
                           (ext/retract-all-by-addon! id)
                           (let [result (proto/shutdown! addon)]
                             (swap! addon-registry assoc-in [id :state] :registered)
                             (swap! addon-registry assoc-in [id :init-time] nil)
                             (swap! addon-registry update id dissoc :hook-keys)
                             ;; Retract schema extensions AFTER the state leaves
                             ;; :active. The retraction notifies the surface
                             ;; listeners, whose refresh re-drains schema
                             ;; extensions from every addon still :active; done
                             ;; earlier, that re-drain would republish this
                             ;; addon's params in the same breath.
                             (ext/retract-schemas-by-owner! id)
                             (log/info "Addon shut down" {:addon id})
                             (assoc result :addon-name id)))]
        (if (r/err? shutdown-result)
          (do (swap! addon-registry assoc-in [id :state] :error)
              (log/error "Addon shutdown threw exception"
                         {:addon id :error (:message shutdown-result)})
              {:success? false
               :addon-name id
               :errors [(:message shutdown-result)]})
          (:ok shutdown-result))))
    {:success? false
     :addon-name id
     :errors [(str "Addon " id " is not registered")]}))

(defn init-all!
  "Initialize all registered addons that are not yet active."
  [& [opts]]
  (->> @addon-registry
       (filter (fn [[_id {:keys [state]}]] (not= state :active)))
       (map (fn [[id _]]
              [id (init-addon! id opts)]))
       (into {})))

(defn shutdown-all!
  "Shutdown all active addons."
  []
  (->> @addon-registry
       (filter (fn [[_id {:keys [state]}]] (= state :active)))
       (map (fn [[id _]]
              [id (shutdown-addon! id)]))
       (into {})))

(defn- safe-excluded-tools
  "Get excluded-tools set from addon, returning #{} for legacy addons
   that don't implement the method."
  [addon]
  (r/rescue #{} (proto/excluded-tools addon)))

(defn active-contributions
  "Active tool-capable addons as `tool-claims` Contributions, in REGISTRATION
   order. Order is the tie-breaker for every first-wins rule, so it is taken
   from the monotonic `:reg-seq` stamped at register-addon! time, never from
   the registry map's own (hash) order."
  []
  (->> @addon-registry
       (filter (fn [[_id {:keys [state addon]}]]
                 (and (= state :active)
                      (contains? (proto/capabilities addon) :tools))))
       (sort-by (fn [[_id entry]] (or (:reg-seq entry) 0)))
       (mapv (fn [[id {:keys [addon]}]]
               {:addon-id   id
                :addon-type (r/rescue nil (proto/addon-type addon))
                :tools      (vec (r/rescue [] (proto/tools addon)))
                :excluded   (set (safe-excluded-tools addon))}))))

(defn resolve-addon-tools
  "Full resolution of active addon tools against the host's core tools: a
   `tool-claims` Resolution (`:installed` / `:refused` / `:claims`). The
   diagnostic form of `active-addon-tools`, which returns only `:installed`."
  []
  (claims/resolve-claims ((or *core-tools* registry-core-tools))
                         (active-contributions)))

(defn claimed-core-names
  "Tool names an addon holds OVER a core tool of the same name, from a
   `resolve-addon-tools` Resolution. Re-exported so the server seam talks to
   this namespace only; the rule itself lives in `tool-claims`."
  [resolution]
  (claims/claimed-core-names resolution))

(defn active-addon-tools
  "Get all MCP tools from active addons, each tagged `:addon-source`.

   Names are resolved by `hive-mcp.addons.tool-claims`: an addon that both
   PROVIDES a name and lists it in `excluded-tools` CLAIMS it, over a core
   tool of that name and over every other addon; an exclusion without a
   provider only refuses other addons; otherwise a core tool of that name
   wins and the addon tool is refused as `:shadows-core`. Refusals are
   dropped here: use `resolve-addon-tools` to see them.

   Each tool's :handler is dispatched through
   hive-mcp.extensions.dispatch-wrap/wrap-addon-handler: the registered
   :addon/wrap-handler extension, then the drain gate an unmount waits on.
   Outermost, each call is timed under [:addon/tool <addon-id> <tool-name>]
   (hive-mcp.addons.metrics)."
  []
  (mapv (fn [t] (if (ifn? (:handler t))
                  (update t :handler
                          #(addon-metrics/wrap-handler
                            [:addon/tool (addon-metrics/label (:addon-source t)) (addon-metrics/label (:name t))]
                            (dispatch-wrap/wrap-addon-handler (:addon-source t) %)))
                  t))
        (:installed (resolve-addon-tools))))

(defn addon-tools-by-name
  "Get MCP tools contributed by a specific addon."
  [id]
  (if-let [{:keys [addon state]} (get-addon-entry id)]
    (if (and (= state :active)
             (contains? (proto/capabilities addon) :tools))
      (vec (proto/tools addon))
      [])
    []))

(defn addons-with-capability
  "Find all active addons providing a specific capability."
  [capability]
  (->> @addon-registry
       (filter (fn [[_id {:keys [state addon]}]]
                 (and (= state :active)
                      (contains? (proto/capabilities addon) capability))))
       (mapv first)))

(defn all-capabilities
  "Get capability summary from all active addons."
  []
  (let [active (->> @addon-registry
                    (filter (fn [[_id {:keys [state]}]] (= state :active))))]
    (->> active
         (mapcat (fn [[id {:keys [addon]}]]
                   (map (fn [cap] [cap id]) (proto/capabilities addon))))
         (reduce (fn [acc [cap id]]
                   (update acc cap (fnil conj []) id))
                 {}))))

(defn check-dependencies
  "Check if all dependencies for an addon are satisfied.
   Dependencies come from health details: {:details {:dependencies #{...}}}"
  [id]
  (if-let [addon (get-addon id)]
    (let [h (r/guard Exception {} (proto/health addon))
          deps (or (get-in h [:details :dependencies]) #{})
          available (set (keys @addon-registry))
          missing (clojure.set/difference deps available)]
      {:satisfied? (empty? missing)
       :missing missing
       :available (clojure.set/intersection deps available)})
    {:satisfied? false
     :missing #{id}
     :available #{}}))

(defn reset-registry!
  "Reset the addon registry, shutting down active addons first.
   Also clears all composite tool contributions."
  []
  (let [shutdown-results (shutdown-all!)]
    (reset! addon-registry {})
    (log/info "Addon registry reset")
    shutdown-results))

(defn registry-status
  "Get comprehensive status of the addon registry."
  []
  (let [entries (vals @addon-registry)
        by-state (group-by :state entries)]
    {:total (count entries)
     :active (count (:active by-state))
     :registered (count (:registered by-state))
     :error (count (:error by-state))
     :tool-count (count (active-addon-tools))
     :capabilities (all-capabilities)
     :addons (list-addons)}))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> get-addon [:=> [:cat schema/RegistryId] [:maybe schema/IAddonInstance]])

(m/=> get-addon-entry [:=> [:cat schema/RegistryId] [:maybe schema/AddonEntry]])

(m/=> addon-registered? [:=> [:cat schema/RegistryId] :boolean])

(m/=> list-addons [:=> [:cat] [:vector schema/AddonListing]])

(m/=> unregister-addon! [:=> [:cat schema/RegistryId] schema/AddonOutcome])

(m/=> addon-declared-config [:=> [:cat schema/RegistryId] :map])

(m/=> init-addon!
      [:function
       [:=> [:cat schema/RegistryId] schema/AddonOutcome]
       [:=> [:cat schema/RegistryId [:maybe :map]] schema/AddonOutcome]])

(m/=> shutdown-addon! [:=> [:cat schema/RegistryId] schema/AddonOutcome])

(m/=> init-all!
      [:function
       [:=> [:cat] [:map-of schema/RegistryId schema/AddonOutcome]]
       [:=> [:cat [:maybe :map]] [:map-of schema/RegistryId schema/AddonOutcome]]])

(m/=> shutdown-all! [:=> [:cat] [:map-of schema/RegistryId schema/AddonOutcome]])

(m/=> active-contributions [:=> [:cat] [:vector claims/Contribution]])

(m/=> resolve-addon-tools [:=> [:cat] claims/Resolution])

(m/=> claimed-core-names [:=> [:cat [:map [:claims [:sequential claims/Claim]]]] [:set :string]])

(m/=> active-addon-tools [:=> [:cat] [:vector schema/InstalledTool]])

(m/=> addon-tools-by-name [:=> [:cat schema/RegistryId] [:vector :map]])

(m/=> addons-with-capability [:=> [:cat schema/Capability] [:vector schema/RegistryId]])

(m/=> all-capabilities
      [:=> [:cat] [:map-of schema/Capability [:vector schema/RegistryId]]])

(m/=> check-dependencies [:=> [:cat schema/RegistryId] schema/Dependencies])

(m/=> reset-registry! [:=> [:cat] [:map-of schema/RegistryId schema/AddonOutcome]])

(m/=> registry-status [:=> [:cat] schema/RegistryStatus])

(malli.core/=> retract-owned-by! [:=> {:provenance/kind :inferred-static, :provenance/source "hive-carto.candidate.mallify.static"} [:cat :any] :nil])
