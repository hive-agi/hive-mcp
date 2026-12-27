(ns hive-mcp.tools.kanban.owner-liveness
  "hive-mcp's adapter for hive-spi.worktree IOwnerLiveness: whether a
   COORDINATOR that owns a worktree is still around, measured the way a card
   claim measures it (hive-mcp.tools.kanban.claim/token-live? over the Claude
   Code session records and the OS).

   Judged by SESSION: a pid-shaped token reaches the process now hosting its
   session through the session record they share.
   :live    a process of a session the token names runs, or the token is a
            running pid
   :dead    the token names at least one session and no process of any of
            them runs
   :unknown anything else: not a coordinator session id; a token no record
            names (a gone pid with no record may be a session that moved and
            whose record is gone too); a host that keeps no records; a
            missing :pid-alive? port; a port that fails

   Owners this adapter cannot answer (lings, coordinators it cannot see) are
   asked of the adapter that was installed BEFORE it, so the one slot of
   hive-spi.worktree.registry composes: the swarm addon's ling registry
   adapter and this one each answer what they know. Never throws."
  (:require [hive-mcp.channel.audience :as audience]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-spi.worktree :as wt]
            [hive-spi.worktree.registry :as wreg]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- session-pids
  "The pids of every record of the sessions `token` names in `records`: a
   session that moved to another process keeps its id, so a pid-shaped token
   reaches the process now hosting its session through the record they
   share."
  [token records]
  (let [sids (claim/token-session-ids token records)]
    {:sids sids
     :pids (into #{} (comp (filter #(contains? sids (:session-id %))) (map :pid)) records)}))

(defn- token-pid
  "The pid an all-digit token names, else nil."
  [token]
  (when (re-matches #"\d+" token) (parse-long token)))

(defn coordinator-status
  "Pure: the status of coordinator `owner` given the session `records` (nil
   when the host keeps none) and `pid-alive?`, judged by SESSION.
   :live when a process hosting any session the token names runs, or the
   token is a running pid. :dead only when the token names at least one
   session and no process of any of those sessions runs (nor the token's own
   pid). :unknown otherwise: a token no record names, or no records."
  [owner records pid-alive?]
  (let [token (when (string? owner) (audience/coordinator-session owner))
        {:keys [sids pids]} (when token (session-pids token records))
        own   (when token (token-pid token))
        live? (some pid-alive? (cond-> pids own (conj own)))]
    (cond
      (nil? token) :unknown
      live?        :live
      (seq sids)   :dead
      :else        :unknown)))

(defn- measure
  "This host's own answer for `owner` through `ports`. A missing
   :pid-alive? port, or any port that fails, is :unknown: a fact this host
   cannot read never makes an owner :dead."
  [{:keys [session-records pid-alive?]} owner]
  (if-not pid-alive?
    :unknown
    (try
      (coordinator-status owner (when session-records (session-records)) pid-alive?)
      (catch Throwable _ :unknown))))

(defn- ask
  "`prev`'s answer for `owner`, kept inside the vocabulary."
  [prev owner]
  (let [s (when prev
            (try (wt/owner-status prev owner) (catch Throwable _ :unknown)))]
    (if (contains? wt/owner-statuses s) s :unknown)))

(defrecord CoordinatorLiveness [ports prev]
  wt/IOwnerLiveness
  (owner-status [_ owner]
    (let [own (measure ports owner)]
      (if (= :unknown own) (ask prev owner) own))))

(defn adapter?
  "True when `x` is this adapter."
  [x]
  (instance? CoordinatorLiveness x))

(defn liveness
  "The adapter over `ports` (claim/LivenessPorts, default the live ones),
   falling back to `prev` (default the Noop). A `prev` that is this adapter
   is replaced by the one it wraps, so installing twice does not stack."
  ([] (liveness (claim/default-ports) wreg/noop-liveness))
  ([ports prev]
   (->CoordinatorLiveness ports (if (adapter? prev) (:prev prev) prev))))

(defn- replace-in-chain
  "`x` with the first of this adapter down its :prev chain rebuilt over
   `ports`, or nil when the chain holds none. Each adapter above it keeps its
   type and gets the rebuilt chain as its :prev."
  [x ports]
  (cond
    (adapter? x) (->CoordinatorLiveness ports (:prev x))
    (and (record? x) (contains? x :prev))
    (when-let [below (replace-in-chain (:prev x) ports)] (assoc x :prev below))
    :else nil))

(defn install!
  "Install the adapter into hive-spi.worktree.registry. When the chain
   already holds it (under an adapter that wrapped it, or on top), it is
   replaced in place, so a re-install adds no second copy whatever the
   order the adapters were installed in; otherwise it wraps whatever
   answered there before. Returns the installed top adapter."
  ([] (install! (claim/default-ports)))
  ([ports]
   (let [current (wreg/get-liveness)]
     (wreg/set-liveness! (or (replace-in-chain current ports) (liveness ports current))))))

(m/=> coordinator-status [:=> [:cat :any [:maybe [:sequential claim/SessionRecord]] ifn?]
                          wt/OwnerStatus])
(m/=> adapter? [:=> [:cat :any] :boolean])
(m/=> liveness [:function
                [:=> [:cat] wreg/Adapter]
                [:=> [:cat claim/LivenessPorts :any] wreg/Adapter]])
(m/=> install! [:function
                [:=> [:cat] wreg/Adapter]
                [:=> [:cat claim/LivenessPorts] wreg/Adapter]])
