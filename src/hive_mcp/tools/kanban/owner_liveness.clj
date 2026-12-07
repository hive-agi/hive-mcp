(ns hive-mcp.tools.kanban.owner-liveness
  "hive-mcp's adapter for hive-spi.worktree IOwnerLiveness: whether a
   COORDINATOR that owns a worktree is still around, measured the way a card
   claim measures it (hive-mcp.tools.kanban.claim/token-live? over the Claude
   Code session records and the OS).

   :live    the token names a session whose process runs, or is a running pid
   :dead    the token names session records and none of their processes runs
   :unknown anything else: not a coordinator session id, a token no record
            names (a pid that is gone may be a session that moved to another
            process), a host that keeps no records, a port that fails

   Owners this adapter cannot answer (lings, coordinators it cannot see) are
   asked of the adapter that was installed BEFORE it, so the one slot of
   hive-spi.worktree.registry composes: the ling registry adapter of
   hive-agent and this one each answer what they know. Never throws."
  (:require [hive-mcp.channel.audience :as audience]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-spi.worktree :as wt]
            [hive-spi.worktree.registry :as wreg]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn coordinator-status
  "Pure: the status of coordinator `owner` given the session `records` (nil
   when the host keeps none) and `pid-alive?`. Dead only when the token names
   at least one record and token-live? measures it not live; a token
   token-live? reads false but no record names is unknown, not dead."
  [owner records pid-alive?]
  (let [token (when (string? owner) (audience/coordinator-session owner))
        live  (when token (claim/token-live? token records pid-alive?))]
    (cond
      (true? live)                                      :live
      (and (false? live)
           (seq (claim/token-session-ids token records))) :dead
      :else                                             :unknown)))

(defn- measure
  "This host's own answer for `owner` through `ports`; a failing port is
   :unknown."
  [{:keys [session-records pid-alive?]} owner]
  (try
    (coordinator-status owner
                        (when session-records (session-records))
                        (or pid-alive? (constantly false)))
    (catch Throwable _ :unknown)))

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

(defn install!
  "Install the adapter into hive-spi.worktree.registry, wrapping whatever
   answered there before. Returns the installed adapter."
  ([] (install! (claim/default-ports)))
  ([ports]
   (wreg/set-liveness! (liveness ports (wreg/get-liveness)))))

(m/=> coordinator-status [:=> [:cat :any [:maybe [:sequential claim/SessionRecord]] ifn?]
                          wt/OwnerStatus])
(m/=> adapter? [:=> [:cat :any] :boolean])
(m/=> liveness [:function
                [:=> [:cat] wreg/Adapter]
                [:=> [:cat claim/LivenessPorts :any] wreg/Adapter]])
(m/=> install! [:function
                [:=> [:cat] wreg/Adapter]
                [:=> [:cat claim/LivenessPorts] wreg/Adapter]])
