;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-mcp.spi.session
  "Session lifecycle the kernel TRIGGERS but does not implement: noting that a
   session started, and installing the hooks that wrap it at the end.

   HIVE-KERNEL E6a. `server.routes.middleware` marked every request's session
   start through `crystal.core`, and `server.lifecycle` registered the crystal
   hooks at boot; both are hive-memory extraction targets. Crystallizing a
   session is memory domain work, while KNOWING a session started is the
   kernel's business, so the kernel keeps the call and loses the require.

   `record-session-start!` runs on EVERY request, so the resolution is cached,
   misses included. `install!` / `uninstall!` / `reset-cache!` clear it, which
   is how a memory addon mounted after boot is picked up.

   With no memory domain both calls are no-ops: sessions are still served, and
   nothing is crystallized because there is nowhere to crystallize into."
  (:require [clojure.string :as str]
            [hive-mcp.extensions.soft :as soft]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(defprotocol ISessionLifecycle
  (-record-session-start! [this agent-id]
    "Note that AGENT-ID started a session. Called per request; must be cheap
     and must never throw.")
  (-register-session-hooks! [this registry]
    "Install the session hooks (auto-wrap on session end) into REGISTRY."))

(def noop
  "No memory domain: nothing records a session, nothing wraps one."
  (reify ISessionLifecycle
    (-record-session-start! [_ _] nil)
    (-register-session-hooks! [_ _] nil)))

(def ^:private host-syms
  {::record-start   'hive-mcp.crystal.core/record-session-start!
   ::register-hooks 'hive-mcp.crystal.hooks/register-hooks!})

(defonce ^:private cache
  ^{:doc "{port-key -> fn | ::absent}. Cleared by install!/uninstall!/reset-cache!."}
  (atom {}))

(defn- host-fn
  [port-key]
  (let [hit (get @cache port-key)]
    (cond
      (= ::absent hit) nil
      (some? hit)      hit
      :else            (let [f (soft/resolve-soft (host-syms port-key))]
                         (swap! cache assoc port-key (or f ::absent))
                         f))))

(def ^:private host-adapter
  "Delegates to `hive-mcp.crystal.*` while those namespaces are still in core,
   and to `noop` once they are not."
  (reify ISessionLifecycle
    (-record-session-start! [_ agent-id]
      (when-let [f (host-fn ::record-start)] (f agent-id)))
    (-register-session-hooks! [_ registry]
      (when-let [f (host-fn ::register-hooks)] (f registry)))))

(defonce ^:private installed (atom nil))

(defn reset-cache!
  "Forget which host functions resolved. Returns nil."
  []
  (reset! cache {})
  nil)

(defn install!
  "Install IMPL as the session lifecycle. Returns IMPL."
  [impl]
  (reset! installed impl)
  (reset-cache!)
  impl)

(defn uninstall!
  "Drop the installed implementation. Returns nil."
  []
  (reset! installed nil)
  (reset-cache!)
  nil)

(defn current
  "The implementation calls are routed to right now."
  []
  (or @installed host-adapter))

;; -- Session observers ---------------------------------------------------------
;;
;; KNOWING a session started is the kernel's business (see the ns doc), so the
;; kernel also tells whoever asked: an observer registers {:start f :end g}
;; under a key and hears (f session-id) the FIRST time a session id is seen
;; (the first request it makes), and (g session-id reason) when the session is
;; ended through `record-session-end!`. An ended id that calls again is a new
;; start, so a reconnect of the same session re-fires :start. Observers are
;; called synchronously on the request thread: they must be cheap and they
;; never throw into it (a throwing observer is logged and skipped).

(defonce ^:private known-sessions*
  ^{:doc "Session ids seen since boot and not ended."}
  (atom #{}))

(defonce ^:private last-seen*
  ^{:doc "{session-id ms}: when each known session last made a request."}
  (atom {}))

(defonce ^:private observers*
  ^{:doc "{key {:start (fn [id]) :end (fn [id reason])}}"}
  (atom {}))

(defn- fire! [phase id & args]
  (doseq [[k obs] @observers*]
    (when-let [f (get obs phase)]
      (try (apply f id args)
           (catch Throwable t
             (log/warn "[spi.session] observer" k phase "threw:" (.getMessage t)))))))

(defn add-session-observer!
  "Register observer `obs` {:start (fn [id]) :end (fn [id reason])} under
   `k` (same key replaces). Returns `k`."
  [k obs]
  (swap! observers* assoc k obs)
  k)

(defn remove-session-observer!
  "Remove the observer under `k`. Idempotent. Returns nil."
  [k]
  (swap! observers* dissoc k)
  nil)

(defn known-sessions
  "Session ids seen and not ended, as a set."
  []
  @known-sessions*)

(defn- note-start! [id]
  (when (and (string? id) (not (str/blank? id)) (not (contains? @known-sessions* id)))
    (let [[old _] (swap-vals! known-sessions* conj id)]
      (when-not (contains? old id)
        (fire! :start id)))))

(defn record-session-start!
  "Note that AGENT-ID started a session. The first call for an id also fires
   every observer's :start (see `add-session-observer!`)."
  [agent-id]
  (note-start! agent-id)
  (when (contains? @known-sessions* agent-id)
    (swap! last-seen* assoc agent-id (System/currentTimeMillis)))
  (-record-session-start! (current) agent-id))

(defn record-session-end!
  "Note that session `id` ended (`reason` a keyword or string): forget it and
   fire every observer's :end. An id not known is a no-op. Returns true when
   the session was known."
  [id reason]
  (let [[old _] (swap-vals! known-sessions* disj id)]
    (when (contains? old id)
      (swap! last-seen* dissoc id)
      (fire! :end id reason)
      true)))

(defn idle-sessions
  "The known sessions whose last request is at least `idle-ms` before
   `now-ms`, as a set. A session is seen on every `record-session-start!`;
   one known but never stamped (none in practice) counts as idle. There is
   no disconnect event for one coordinator session, so an idle sweep
   (hive-mcp.nats.session-mailbox) ends these through `record-session-end!`;
   a session that calls again is a new start."
  [now-ms idle-ms]
  (let [seen @last-seen*]
    (into #{}
          (filter #(<= (or (get seen %) 0) (- now-ms idle-ms)))
          @known-sessions*)))

(defn end-all-sessions!
  "`record-session-end!` every known session: the host's :session-end hook
   (shutdown, integrant halt) calls it so no observer resource outlives the
   host. Returns the count ended."
  [reason]
  (count (filter #(record-session-end! % reason) (known-sessions))))

(defn register-session-hooks!
  "Install the session hooks into REGISTRY."
  [registry]
  (-register-session-hooks! (current) registry))

;; Contracts

(def Impl
  "An `ISessionLifecycle` implementation. Generates as `noop`."
  [:fn {:error/message "should satisfy ISessionLifecycle"
        :gen/schema :nil
        :gen/fmap (fn [_] noop)}
   (fn [x] (satisfies? ISessionLifecycle x))])

(m/=> reset-cache! [:=> [:cat] :nil])
(m/=> install! [:=> [:cat Impl] Impl])
(m/=> uninstall! [:=> [:cat] :nil])
(m/=> current [:=> [:cat] Impl])
;; both forward the host's answer, which no caller reads; the agent id may
;; be nil (no swarm) and the registry is the host's opaque hook registry
(m/=> record-session-start! [:=> [:cat [:maybe :string]] :any])
(m/=> register-session-hooks! [:=> [:cat :any] :any])

(def SessionId
  "A session id as the kernel tracks it: the caller id of the session's
   requests (`coordinator:<s>`, a ling id, ...)."
  :string)

(def EndReason
  "Why a session ended (`:disconnect`, `:jvm-shutdown`, \"session-end\")."
  [:or :keyword :string])

(def ObserverKey
  "The key an observer is registered under; registering again replaces."
  :keyword)

(def SessionObserver
  "What an observer registers: either phase may be absent.
   :start is called (f session-id), :end (g session-id reason)."
  [:map [:start {:optional true} ifn?] [:end {:optional true} ifn?]])

(m/=> add-session-observer! [:=> [:cat ObserverKey SessionObserver] ObserverKey])
(m/=> remove-session-observer! [:=> [:cat ObserverKey] :nil])
(m/=> known-sessions [:=> [:cat] [:set SessionId]])
;; nil, not false, for an id that was not known
(m/=> record-session-end! [:=> [:cat SessionId EndReason] [:maybe [:= true]]])
(m/=> end-all-sessions! [:=> [:cat EndReason] [:int {:min 0}]])

(def EpochMs
  "A wall-clock instant in epoch milliseconds."
  :int)

(def IdleMs
  "How long a session may go without a request before it counts as idle."
  [:int {:min 0}])

(m/=> idle-sessions [:=> [:cat EpochMs IdleMs] [:set SessionId]])
