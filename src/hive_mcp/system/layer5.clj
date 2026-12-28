(ns hive-mcp.system.layer5
  "Integrant key implementations — Layer 5: hot-reload, schedulers, stdio.

   These keys manage background processes and the MCP stdio server:
     - :hive/hot-reload      — File watcher for hot-reload with claim-aware debounce
     - :hive/decay-scheduler — Periodic memory/edge/disc staleness decay
     - :hive/housekeeping    — Periodic GC sweep + stale resource cleanup
     - :hive/registry-sync   — Lings registry sync (elisp ↔ Clojure)
     - :hive/mcp-stdio       — MCP stdio server (Phase 7). nil in K8s profiles.

   Each init-key wraps existing functions from:
     - server/init.clj       → init-hot-reload-watcher!, start-decay-scheduler!,
                                stop-decay-scheduler!, start-housekeeping-scheduler!,
                                stop-housekeeping-scheduler!, start-registry-sync!
     - server/routes.clj     → build-server-spec
     - server/lifecycle.clj  → read-project-config
     - hive-hot.core         → stop-watcher!
     - swarm/registry        → stop-registry-sync!

   halt-key! stops each component and logs shutdown."
  (:require [integrant.core :as ig]
            [hive-mcp.server.init :as init]
            [hive-mcp.server.lifecycle :as lifecycle]
            [hive-mcp.dns.result :as result]
            [clojure.core.async :as async]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-mcp.system.sweep-coordinator :as sweep-coordinator]
            [hive-mcp.extensions.soft :as ext-soft]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; :hive/hot-reload — File watcher for hot-reload
;; =============================================================================

(defmethod ig/init-key :hive/hot-reload
  [_ config]
  (log/info ":hive/hot-reload init — starting hot-reload watcher" config)
  ;; The auto-heal listener reads THE server context (server.core's
  ;; server-context-atom) through its var on every reload event; nothing is
  ;; captured here. The component hands that same atom to :hive/mcp-stdio,
  ;; which wires its context into it (nil when server.core is not loaded).
  (let [project-config (lifecycle/read-project-config)]
    (result/rescue nil
      (init/init-hot-reload-watcher! project-config))
    {:server-context-atom (init/server-context-atom)
     :status              :running}))

(defmethod ig/halt-key! :hive/hot-reload
  [_ state]
  (log/info ":hive/hot-reload halt — stopping file watcher")
  (result/rescue nil
    (when-let [stop! (requiring-resolve 'hive-hot.core/stop-watcher!)]
      (stop!)
      (log/info ":hive/hot-reload stopped"))))

;; =============================================================================
;; :hive/decay-scheduler — Periodic memory/edge/disc staleness decay
;; =============================================================================

(defmethod ig/init-key :hive/decay-scheduler
  [_ config]
  (log/info ":hive/decay-scheduler init — starting decay scheduler" config)
  (result/rescue nil
    (init/start-decay-scheduler!))
  ;; The recall canary's boot arm rides here because this key initializes after
  ;; the memory addon has registered its store — the canary needs a store to
  ;; read back from. Off-thread; a fault lands on the log at ERROR.
  (result/rescue nil
    (init/run-recall-canary-async!))
  {:status :running})

(defmethod ig/halt-key! :hive/decay-scheduler
  [_ state]
  (when (= :running (:status state))
    (log/info ":hive/decay-scheduler halt — stopping decay scheduler")
    (result/rescue nil
      (init/stop-decay-scheduler!)
      (log/info ":hive/decay-scheduler stopped"))))

;; =============================================================================
;; :hive/housekeeping — Periodic GC sweep + stale resource cleanup
;; =============================================================================

(defmethod ig/init-key :hive/housekeeping
  [_ config]
  (log/info ":hive/housekeeping init — starting housekeeping scheduler" config)
  (result/rescue nil
    (init/start-housekeeping-scheduler!))
  {:status :running})

(defmethod ig/halt-key! :hive/housekeeping
  [_ state]
  (when (= :running (:status state))
    (log/info ":hive/housekeeping halt — stopping housekeeping scheduler")
    (result/rescue nil
      (init/stop-housekeeping-scheduler!)
      (log/info ":hive/housekeeping stopped"))))

;; =============================================================================
;; :hive/await-registry — Parked awaiter registry, restored at boot
;; =============================================================================
;; Every awaiter is persisted, but nothing restored them until somebody
;; happened to call `swarm await list`: a restart while a ling was parked left
;; the wait asleep, deadlines that passed during the downtime never fired, and
;; a wake that was mid-resume was never re-driven. This key is that boot hook
;; (review B4), and its halt releases the single-writer lock so a restart in
;; the same JVM can take it again.
;;
;; Resolved by symbol: the wake context is a tool surface, not a kernel
;; dependency, and a build without it must still boot.

(defn- resolve-soft
  "The var `sym` resolves to, or nil when the namespace is not in this build."
  [sym]
  (ext-soft/resolve-soft sym))

(defmethod ig/init-key :hive/await-registry
  [_ config]
  (log/info ":hive/await-registry init — restoring parked awaiters" config)
  (let [boot!      (resolve-soft 'hive-mcp.await.registry/boot!)
        shut!      (resolve-soft 'hive-mcp.await.registry/shutdown-process!)
        install!   (resolve-soft 'hive-mcp.await.ling-events/install!)
        uninstall! (resolve-soft 'hive-mcp.await.ling-events/uninstall!)
        report     (when boot!
                     (try (boot!)
                          (catch Throwable t
                            (log/warn t ":hive/await-registry — boot restore failed (non-fatal)")
                            nil)))
        ;; The :parked listener arms a parked ling's awaiter and cancels the
        ;; pending awaiters of a ling that ended any other way. Installed even
        ;; when the restore failed: the registry still answers lazily.
        listener   (when (and boot! install!)
                     (try (install!)
                          (catch Throwable t
                            (log/warn t ":hive/await-registry — ling-event listener not installed (non-fatal)")
                            nil)))]
    (when-not boot!
      (log/info ":hive/await-registry — no await context in this build; nothing to restore"))
    {:shutdown!            shut!
     :uninstall-listener!  (when listener uninstall!)
     :listener             listener
     :report               report
     :status               (cond (nil? boot!)                        :absent
                                 (contains? (or report {}) :loaded)   :restored
                                 :else                               :failed)}))

(defmethod ig/halt-key! :hive/await-registry
  [_ state]
  (when-let [uninstall! (:uninstall-listener! state)]
    (result/rescue nil (uninstall!)))
  (when (and (:shutdown! state) (not= :absent (:status state)))
    (log/info ":hive/await-registry halt — releasing the registry and its lock")
    (result/rescue nil ((:shutdown! state)))))


;; =============================================================================
;; :hive/sweep-coordinator — ISweepable registry heartbeat
;; =============================================================================

(defmethod ig/init-key :hive/sweep-coordinator
  [_ config]
  (log/info ":hive/sweep-coordinator init — starting sweep coordinator" config)
  (result/rescue nil
    ;; A sweeper registers from the `defonce` in its OWN namespace, so a sweeper
    ;; nobody requires never registers and is silently absent from the
    ;; heartbeat. Requiring them here is what puts them on the load path.
    ;; Deleting a line below deletes a sweep, with no other symptom.
    ;;
    ;; The two sweeps NOT listed here (headless/watchdog, lings/terminal-liveness)
    ;; register incidentally, because their host namespaces load for unrelated
    ;; reasons. That is not a design, it is how it happens to work today.
    (doseq [sweeper-ns '[hive-mcp.system.sweepers.orphan-channel
                         hive-mcp.system.sweepers.async-result
                         hive-mcp.system.sweepers.heap-pressure
                         hive-mcp.system.sweepers.orphan-edge]]
      (require sweeper-ns))
    ;; ONE OWNER PER SWEEP, enforced at the REGISTRATION SITE, not here.
    ;; :hive/housekeeping owns terminal liveness on its own 5 minute timer, so
    ;; hive-mcp.swarm.lifecycle.terminal-sweep deliberately does not register.
    ;; This used to unregister it at start instead, which silently did nothing:
    ;; the registration had not happened yet, because housekeeping's own
    ;; resolve-and-call is what loads that namespace, so the defonce fired
    ;; afterwards and re-armed the duplicate. Ownership cannot be enforced by
    ;; timing.
    (sweep-coordinator/start!))
  {:status :running})

(defmethod ig/halt-key! :hive/sweep-coordinator
  [_ state]
  (when (= :running (:status state))
    (log/info ":hive/sweep-coordinator halt — stopping sweep coordinator")
    (result/rescue nil
      (sweep-coordinator/stop!)
      (log/info ":hive/sweep-coordinator stopped"))))

;; =============================================================================
;; :hive/registry-sync — Lings registry sync (elisp ↔ Clojure)
;; =============================================================================

(defmethod ig/init-key :hive/registry-sync
  [_ config]
  (log/info ":hive/registry-sync init — starting lings registry sync" config)
  (result/rescue nil
    (init/start-registry-sync!))
  {:status :running})

(defmethod ig/halt-key! :hive/registry-sync
  [_ state]
  (when (= :running (:status state))
    (log/info ":hive/registry-sync halt — stopping registry sync")
    (result/rescue nil
      (when-let [stop! (requiring-resolve 'hive-mcp.tools.swarm.registry/stop-registry-sync!)]
        (stop!)
        (log/info ":hive/registry-sync stopped")))))

;; =============================================================================
;; :hive/mcp-stdio — MCP stdio server (Phase 7)
;;
;; Creates the MCP server spec, starts the stdio JSON-RPC server, and stores
;; the context in :hive/hot-reload's server-context-atom for auto-heal.
;;
;; In K8s profiles this key is nil (excluded via profile overlay).
;;
;; Integration with :hive/keepalive:
;;   init-key returns the join promise so that server/core.clj (or dev/user.clj)
;;   can pass it to keepalive/await-shutdown-or-stdio! for clean blocking.
;;   halt-key! is a no-op — keepalive handles shutdown signaling.
;; =============================================================================

(def stdio-surface-id
  "The id the stdio context's tool table is registered under as a live tool
   surface (hive-mcp.server.routes/register-surface!)."
  :mcp-stdio)

(defn register-stdio-surface!
  "Register CONTEXT's :tools atom as the :mcp-stdio tool surface, so every
   refresh (reactive evict/activate as well as a hot reload) installs the one
   advertised table into it. REGISTER! is routes/register-surface!, injected
   for tests. Returns the surface id, nil when the context has no :tools atom.
   Notify the connected client through JSON-RPC after a changed table installs."
  [register! context]
  (when-let [tools-atom (:tools context)]
    (register! stdio-surface-id
               {:surface/kind :tools-atom
                :surface/tools-atom tools-atom
                :surface/notify! (fn []
                                   (when-let [server (:server context)]
                                     ((requiring-resolve 'jsonrpc4clj.server/send-notification)
                                      server "notifications/tools/list_changed" {})))})))

;; answers REGISTER!'s answer: the surface id for routes/register-surface!;
;; nil when the context carries no :tools atom
(m/=> register-stdio-surface!
  [:=> [:cat [:fn {:gen/elements [(fn [id _surface] id)]} ifn?]
        [:maybe [:map [:tools {:optional true}
                       [:maybe [:fn {:gen/schema :nil :gen/fmap (fn [_] (atom {}))}
                                #(instance? clojure.lang.IAtom %)]]]]]]
   :any])

(defmethod ig/init-key :hive/mcp-stdio
  [_ {:keys [hot-reload] :as _config}]
  (log/info ":hive/mcp-stdio init — building MCP server spec and starting stdio server")
  (let [server-id (random-uuid)
        result
        (try
          (let [;; Require at init time — these may not be loaded in K8s profiles
                routes-ns   (requiring-resolve 'hive-mcp.server.routes/build-server-spec)
                register!   (requiring-resolve 'hive-mcp.server.routes/register-surface!)
                io-server   (requiring-resolve 'io.modelcontext.clojure-sdk.stdio-server/stdio-server)
                create-ctx! (requiring-resolve 'io.modelcontext.clojure-sdk.server/create-context!)
                start!      (requiring-resolve 'jsonrpc4clj.server/start)
                spec        (assoc (routes-ns) :server-id server-id)
                log-ch      (async/chan (async/sliding-buffer 20))
                server      (io-server {:log-ch log-ch})
                ;; MCP-CONCURRENT-REQUESTS: request handlers run on a bounded
                ;; executor, not on jsonrpc4clj's read loop, so one stuck call
                ;; no longer holds later requests or $/cancelRequest.
                attach      (requiring-resolve 'hive-mcp.server.request-offload/attach)
                get-cfg     (requiring-resolve 'hive-mcp.config.core/get-in-config)
                context     (attach (assoc (create-ctx! spec) :server server)
                                    (result/rescue nil (get-cfg [:server :request-concurrency])))]
            ;; Wire server context into hot-reload for MCP auto-heal after reload
            (when-let [ctx-atom (:server-context-atom hot-reload)]
              (reset! ctx-atom context)
              (log/info ":hive/mcp-stdio — server context wired to :hive/hot-reload"))
            ;; One live tool surface: reactive refreshes reach stdio from boot on.
            (register-stdio-surface! register! context)
            ;; Start JSON-RPC server — returns a join promise (derefable)
            (let [join (start! server context)]
              (log/info ":hive/mcp-stdio — stdio server started, server-id:" server-id)
              {:server server :context context :join join :log-ch log-ch}))
          (catch Throwable t
            (log/error t ":hive/mcp-stdio init threw — MCP tools will be unavailable in this session")
            nil))]
    (merge {:server-id server-id
            :status    (if result :running :failed)}
           result)))

(defmethod ig/halt-key! :hive/mcp-stdio
  [_ state]
  (when (= :running (:status state))
    (log/info ":hive/mcp-stdio halt — closing log channel")
      (when-let [detach! (requiring-resolve 'hive-mcp.server.request-offload/detach!)]
        (detach! (:context state)))
    ;; Close the log channel. The actual stdio server shutdown is driven by
    ;; keepalive delivering :shutdown (which races the join promise).
    ;; We don't System/exit here — that's the caller's decision.
    (result/rescue nil
      (when-let [unregister! (requiring-resolve 'hive-mcp.server.routes/unregister-surface!)]
        (unregister! stdio-surface-id))
      (when-let [ch (:log-ch state)]
        (async/close! ch))
      (log/info ":hive/mcp-stdio halted"))))
