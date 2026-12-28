(ns hive-mcp.multi.registry
  "Façade over the four child registries (tools / verbs / aliases / batchables).

   Single SOLID-clean dispatch surface for the IAddon hooks-walk:
   `addons/core.clj` routes any `(hooks [this])` map entry whose key
   namespace is `\"multi\"` here via `register-by-key!` / `deregister-by-key!`.

   Owner = addon-id keyword (or :multi/core for boot-seeded entries).
   Per-owner ownership tagging means `deregister-by-owner!` is O(owner-keys)
   and never clobbers another addon's entries.

   Resolve chain (collapsed from 3 layers to 2):
     1. registry.tools/lookup    — covers core seed AND addon contributions
     2. flat-tool fallback        — for non-consolidated legacy tools

   Decision: 20260429230453-7e7627cc"
  (:require [malli.core :as m]
            [hive-mcp.multi.registry.tools :as r-tools]
            [hive-mcp.multi.registry.verbs :as r-verbs]
            [hive-mcp.multi.registry.aliases :as r-aliases]
            [hive-mcp.multi.registry.batchables :as r-batchables]
            [hive-mcp.multi.batchable-adapter :as adapter]
            [hive-dsl.result :as r :refer [rescue]]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Hook-key dispatch (called from addons/core.clj namespace-routed walk)
;; =============================================================================

(defn- register-tool-entry! [owner {:keys [tool-name handler batchable]}]
  (let [outcome (r-tools/register! owner tool-name {:handler handler :batchable batchable})]
    (when batchable
      (r-batchables/register! owner tool-name {:record batchable}))
    outcome))

(defn- register-verb-entry! [owner {:keys [code tool command]}]
  (r-verbs/register! owner code {:tool tool :command command}))

(defn- register-alias-entry! [owner {:keys [short full]}]
  (r-aliases/register! owner short {:full full}))

(defn- register-batchable-entry! [owner {:keys [tool-name record]}]
  (r-batchables/register! owner tool-name {:record record}))

(defn register-by-key!
  "Route an IAddon `(hooks)` map entry whose key namespace is \"multi\"
   to the right child registry.

   `entries` is a vector of RegistryEntry maps (per multi.types/RegistryEntry).
   Owner stamp is the addon-id passed by the lifecycle.

   Returns a vector of per-entry outcomes (`:ok` | `:replaced` | `:conflict`)."
  [owner k entries]
  (let [entries (cond (sequential? entries) entries
                      (map? entries)        [entries]
                      :else                  nil)]
    (when (nil? entries)
      (log/warn "[multi.registry] non-vector value for hook key — skipping"
                {:owner owner :key k}))
    (mapv (fn [entry]
            (case k
              :multi/tool         (register-tool-entry! owner entry)
              :multi/verb         (register-verb-entry! owner entry)
              :multi/param-alias  (register-alias-entry! owner entry)
              :multi/batchable    (register-batchable-entry! owner entry)
              (do (log/warn "[multi.registry] unknown :multi/* key — ignored"
                            {:owner owner :key k})
                  :ignored)))
          (or entries []))))

(m/=> register-by-key! [:=> [:cat [:or :keyword :string] :keyword [:or [:sequential :map] :map :any]] [:vector [:enum :ok :replaced :conflict :ignored]]])

(defn deregister-by-key!
  "Remove every entry an addon registered under a particular :multi/* key.

   Currently the per-owner deregister is keyed by registry, not by hook key —
   addons rarely register two `:multi/*` keys mixed across registries, and the
   addon's full set is cleared on shutdown via `deregister-by-owner!` anyway.

   Provided for symmetry with register-by-key!. Calling it is equivalent to
   `deregister-by-owner! owner` scoped to the relevant child registry."
  [owner k]
  (case k
    :multi/tool         (r-tools/deregister-by-owner! owner)
    :multi/verb         (r-verbs/deregister-by-owner! owner)
    :multi/param-alias  (r-aliases/deregister-by-owner! owner)
    :multi/batchable    (r-batchables/deregister-by-owner! owner)
    nil))

(m/=> deregister-by-key! [:=> [:cat [:or :keyword :string] :keyword] [:maybe [:set :string]]])

(defn deregister-by-owner!
  "Clear every entry across all four child registries owned by `owner`.

   Called from the IAddon shutdown lifecycle for full cleanup."
  [owner]
  {:tools       (r-tools/deregister-by-owner! owner)
   :verbs       (r-verbs/deregister-by-owner! owner)
   :aliases     (r-aliases/deregister-by-owner! owner)
   :batchables  (r-batchables/deregister-by-owner! owner)})

(m/=> deregister-by-owner! [:=> [:cat [:or :keyword :string]] [:map [:tools [:set :string]] [:verbs [:set :string]] [:aliases [:set :string]] [:batchables [:set :string]]]])

;; =============================================================================
;; Resolve chain
;; =============================================================================

(defn resolve-tool-handler
  "Resolve a tool name to its handler fn.

   Order:
     1. multi.registry.tools (covers :multi/core seed + addon contributions)
     2. Flat-tool fallback via hive-mcp.tools/get-tool-by-name (legacy)

   Returns nil if neither layer has the tool."
  [tool-name]
  (or
   ;; 1. Registry hit
   (some-> (r-tools/lookup tool-name) :handler)

   ;; 2. Flat-tool fallback (legacy non-consolidated tools)
   (rescue nil
           (when-let [resolver (requiring-resolve 'hive-mcp.tools.registry/get-tool-by-name)]
             (when-let [tool-def (resolver tool-name)]
               (:handler tool-def))))))

(m/=> resolve-tool-handler [:=> [:cat :string] [:maybe [:fn {:gen/elements [identity]} ifn?]]])

(defn advertised-surface
  "The ONE advertised tool surface (`hive-mcp.tools.registry/advertised-tool-defs`:
   addon claims over core names applied, raw handlers), resolved at call time
   because the tool registry loads this namespace. [] when it cannot be loaded."
  []
  (vec (rescue []
               (when-let [f (requiring-resolve 'hive-mcp.tools.registry/advertised-tool-defs)]
                 (f)))))

(defn- handler-value
  "The fn a handler names: a var compares by the value it holds, so the seed
   (which registers `@v`) and an advertised surface carrying the var itself
   are the same handler."
  [h]
  (if (var? h) @h h))

(defn- unclaimed-addon-tool?
  "An advertised tool an addon contributed WITHOUT claiming the name (the
   surface tags a claim `:addon-claim`). Such a tool never displaces the
   :multi/core entry: a clash between different owners keeps the first."
  [t]
  (boolean (and (:addon-source t) (not (:addon-claim t)))))

(defn dispatch-divergences
  "Coherence check between the advertised tool surface and the multi dispatch
   registry. Returns a vector of {:tool name :advertised-handler h :dispatch-owner o}
   for every tool whose multi-dispatch entry is still :multi/core-owned while its
   advertised handler differs from that seed — an addon override that never reached
   `multi` (no reconciling :multi/tool hook). Handlers compare by value: a var
   and the fn it holds are the same handler.

   Zero-arity reads `advertised-surface`, the surface the server actually serves,
   so a name an addon CLAIMS over core is compared with the addon's handler.
   `dispatch-lookup` resolves a tool-name to its multi.registry.tools entry
   (defaults to r-tools/lookup); injectable for tests."
  ([] (dispatch-divergences (advertised-surface)))
  ([advertised-tools] (dispatch-divergences advertised-tools r-tools/lookup))
  ([advertised-tools dispatch-lookup]
   (into []
         (keep (fn [{:keys [name handler] :as t}]
                 (let [entry (dispatch-lookup name)]
                   (when (and entry
                              (= :multi/core (:owner entry))
                              (not (unclaimed-addon-tool? t))
                              (not= (handler-value handler) (handler-value (:handler entry))))
                     {:tool name
                      :advertised-handler handler
                      :dispatch-owner (:owner entry)}))))
         advertised-tools)))

(defn dispatch-clashes
  "Name clashes between DIFFERENT owners that `multi` resolved by keeping the
   first: an advertised tool from an addon that did NOT claim the name, while
   the `multi` entry is still :multi/core-owned with another handler. Returns
   [{:tool :kept-owner :rejected-owner}]. `dispatch-lookup` defaults to
   r-tools/lookup."
  ([advertised-tools] (dispatch-clashes advertised-tools r-tools/lookup))
  ([advertised-tools dispatch-lookup]
   (into []
         (keep (fn [{:keys [name handler addon-source] :as t}]
                 (let [entry (dispatch-lookup name)]
                   (when (and entry
                              (unclaimed-addon-tool? t)
                              (= :multi/core (:owner entry))
                              (not= (handler-value handler) (handler-value (:handler entry))))
                     {:tool name
                      :kept-owner (:owner entry)
                      :rejected-owner addon-source}))))
         advertised-tools)))

(m/=> dispatch-clashes [:function [:=> [:cat [:sequential :map]] [:vector :map]] [:=> [:cat [:sequential :map] [:fn {:gen/elements [(constantly nil)]} ifn?]] [:vector :map]]])

(m/=> dispatch-divergences [:function [:=> [:cat] [:vector :map]] [:=> [:cat [:sequential :map]] [:vector :map]] [:=> [:cat [:sequential :map] [:fn {:gen/elements [(constantly nil)]} ifn?]] [:vector :map]]])

(m/=> advertised-surface [:=> [:cat] [:vector :map]])

(defn check-dispatch-coherence!
  "Log a WARN for every advertised/dispatch divergence (see dispatch-divergences)
   and return the divergence vector. Zero-arity checks `advertised-surface`.
   Effect: logging only; never throws."
  ([] (check-dispatch-coherence! (advertised-surface)))
  ([advertised-tools]
   (let [divs (rescue [] (dispatch-divergences advertised-tools))]
     (doseq [{:keys [tool kept-owner rejected-owner]} (rescue [] (dispatch-clashes advertised-tools))]
       (log/warn "[multi.registry] tool name clash between owners: `multi` keeps the first owner's handler; the later owner's tool is advertised but not dispatched by `multi`"
                 {:tool tool :kept-owner kept-owner :rejected-owner rejected-owner}))
     (doseq [{:keys [tool]} divs]
       (log/warn "[multi.registry] advertised tool overrides core but `multi` dispatches the :multi/core seed — override unreachable via `multi tool`; add a :multi/tool hook from the owning addon"
                 {:tool tool}))
     divs)))

(m/=> check-dispatch-coherence! [:function [:=> [:cat] [:vector :map]] [:=> [:cat [:sequential :map]] [:vector :map]]])

(defn reconcile-core-dispatch!
  "Re-seat every divergence (see dispatch-divergences) so `multi` dispatches the
   handler the server advertises. The entry stays :multi/core-owned, so an
   addon's own :multi/tool hook still overrides it. Addon-owned entries and
   tools multi never seeded are left alone. Zero-arity reconciles against
   `advertised-surface`. Returns the re-seated tool names; never throws."
  ([] (reconcile-core-dispatch! (advertised-surface)))
  ([advertised-tools]
   (rescue []
           (into []
                 (keep (fn [{:keys [tool advertised-handler]}]
                         (when (#{:ok :replaced}
                                (r-tools/register! :multi/core tool
                                                   {:handler (handler-value advertised-handler)}))
                           tool)))
                 (dispatch-divergences advertised-tools)))))

(m/=> reconcile-core-dispatch! [:function [:=> [:cat] [:vector :string]] [:=> [:cat [:sequential :map]] [:vector :string]]])

(defn lookup-batchable-or-default
  "Return the explicit Batchable record for a tool, or a DefaultBatchableAdapter
   bound to `resolve-tool-handler` so the caller cannot tell which path is in use
   (LSP guarantee)."
  ([tool-name]
   (lookup-batchable-or-default tool-name nil))
  ([tool-name emit-fx]
   (or (some-> (r-batchables/lookup tool-name) :record)
       (adapter/make-default-adapter tool-name resolve-tool-handler emit-fx))))

(m/=> lookup-batchable-or-default [:function [:=> [:cat :string] [:fn {:gen/elements [(adapter/make-default-adapter "tool" (constantly nil))]} #(satisfies? hive-mcp.batch.protocol/Batchable %)]] [:=> [:cat :string [:maybe [:fn {:gen/elements [identity]} ifn?]]] [:fn {:gen/elements [(adapter/make-default-adapter "tool" (constantly nil))]} #(satisfies? hive-mcp.batch.protocol/Batchable %)]]])

;; =============================================================================
;; Snapshot — pure value for deterministic plan compilation
;; =============================================================================

(defn snapshot
  "Immutable snapshot across all four child registries.

   `:version` is a hash that callers can stamp onto compiled plans; replaying
   a plan against a registry whose hash differs raises :multi/registry-stale."
  []
  (let [tools (r-tools/snapshot)
        verbs (r-verbs/snapshot)
        aliases (r-aliases/snapshot)
        batchables (r-batchables/snapshot)]
    {:tools tools :verbs verbs :aliases aliases :batchables batchables
     :version (hash [(:version tools) (:version verbs)
                     (:version aliases) (:version batchables)])}))

(m/=> snapshot [:=> [:cat] [:map [:tools :map] [:verbs :map] [:aliases :map] [:batchables :map] [:version :int]]])

(defn reset-for-test!
  "Clear all four child registries. Test-only."
  []
  (r-tools/reset-for-test!)
  (r-verbs/reset-for-test!)
  (r-aliases/reset-for-test!)
  (r-batchables/reset-for-test!))

(m/=> reset-for-test! [:=> [:cat] :map])

;; =============================================================================
;; Bootstrap: seed :multi/core owner before first registration arrives
;; =============================================================================
;;
;; Lazy `require` (not top-level :require) breaks the load-order cycle:
;;   core-seed -> registry  (top-level)
;;   registry -> core-seed  (deferred until registry is fully loaded)
;;
;; This defonce fires exactly once when the registry namespace finishes
;; loading. Any path that reaches us via `requiring-resolve` (the addons
;; lifecycle, tools/multi.clj re-export, tests, REPL) is guaranteed to see
;; a populated registry on the very next call.

(defonce ^:private __core-seeded__
  (rescue
   {:status :failed :reason "core-seed load threw — :multi/core entries absent"}
   (require 'hive-mcp.multi.core-seed)
   ;; A refresh recreates this namespace (so this defonce runs again) and the
   ;; child stores (empty) while core-seed stays in *loaded-libs*, making the
   ;; require a no-op. install! deregisters :multi/core and seeds again, so
   ;; the seed converges on a cold load and a warm one alike.
   ((requiring-resolve 'hive-mcp.multi.core-seed/install!))
   {:status :ok}))