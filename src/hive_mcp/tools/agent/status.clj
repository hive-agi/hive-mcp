(ns hive-mcp.tools.agent.status
  "Agent status query handler with DataScript and elisp fallback."
  (:require [hive-mcp.tools.core :refer [mcp-error mcp-json]]
            [hive-mcp.tools.agent.helpers :as helpers]
            [hive-mcp.agent.type-registry :as agent-type-registry]
            [hive-mcp.swarm.datascript.queries :as queries]
            [taoensso.timbre :as log]
            [hive-mcp.swarm.digest :as digest]
            [hive-mcp.hivemind.state :as hm-state]
            [hive-mcp.agent.ling.headless-registry :as headless-registry]
            [hive-spi.addon.headless :as headless]
            [malli.core :as m]
            [hive-mcp.tools.result-bridge :as rb]
            [hive-mcp.channel.heard-ledger :as heard]
            [hive-mcp.tools.agent.reconcile :as reconcile]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn annotate-liveness
  "Rows with `:slave/liveness-age-ms` set from `status-fn`, a function of one
   row returning the backend status map (or nil). Only a non-negative number
   is copied; a row the backend does not know, a status without an age and a
   status function that throws leave the row untouched. Pure given
   `status-fn`.

   A registered headless backend (hive-agent's agentic loop) reports how long
   ago its loop last made progress as `:liveness-age-ms` in its
   `headless-status`. The registry row alone says `:working` for as long as a
   dispatch has not finished, so a ling whose loop stalled kept reading
   \"working\"; copying the age onto the row lets `format-agent` show it.

   The same status carries the run's TELEMETRY (feedback 2026-12-15, item 7):
   `:backend` (the headless backend id), `:effort`, `:turns` and `:cost-usd`
   are copied onto the row when the backend reports them. A key the backend
   did not report is ABSENT, never a zero: a terminal-mode ling reports no
   turns and no cost, and \"0 turns spent\" is a different fact from \"this
   backend does not report turns\"."
  [status-fn rows]
  (mapv (fn [row]
          (let [status (try (status-fn row)
                            (catch Exception e
                              (log/debug "liveness status failed:" (ex-message e))
                              nil))
                age    (:liveness-age-ms status)
                turns  (:turns status)
                cost   (:cost-usd status)
                be     (:backend status)
                eff    (:effort status)]
            (cond-> row
              (and (number? age) (not (neg? age))) (assoc :slave/liveness-age-ms age)
              (some? turns) (assoc :slave/turns turns)
              (some? cost) (assoc :slave/cost-usd cost)
              (some? be) (assoc :ling/backend be)
              (some? eff) (assoc :ling/effort eff))))
        rows))

(defn backend-status-fn
  "Boundary: a row -> the headless status of its backend, or nil when the
   row's `:ling/spawn-mode` names no registered backend. `backend-for` maps a
   spawn-mode keyword to an IHeadlessBackend (default: the headless registry).
   Stratified: `annotate-liveness` is the pure calculation, this is the
   boundary that resolves the status function from the headless registry."
  ([] (backend-status-fn headless-registry/get-headless-backend))
  ([backend-for]
   (fn [row]
     (when-let [backend (some-> (:ling/spawn-mode row) backend-for)]
       (headless/headless-status backend {:id (:slave/id row)} nil)))))

(defn- with-hidden
  "ANSWER with the editor rows left out of it (`helpers/split-elisp-lings`)
   counted and named under :hidden, so \"none\" and \"hidden\" read
   differently; unchanged when none was."
  [answer hidden]
  (cond-> answer
    (seq hidden)
    (assoc :hidden {:count (count hidden)
                    :ids   (mapv :slave/id hidden)
                    :note  "rows whose run ended or went on under a later name, or with no live agent known behind them; include_stale=true lists them"})))

(defn- ended-message
  "The answer for an agent_id without a registry row whose run ended, by the
   rule of the list (`reconcile/ended-row?`): that it ended, how and when.
   nil when that rule does not say so."
  [id]
  (when-let [{:keys [how ended-at]} (heard/end-of id)]
    (when (reconcile/ended-row? (reconcile/live-evidence) {:slave/id id})
      (str "Agent " id " ended (" (name how) ") at "
           (java.time.Instant/ofEpochMilli ended-at)
           "; include_stale=true lists its row if it is an editor row"))))

(defn handle-status
  "Get agent status, optionally filtered by agent_id, type, or project_id.
   Stale/zombie rows, and orphan rows with no live agent behind them, are
   hidden by default; pass include_stale=true for diagnostics. An editor row
   is hidden for the reasons `reconcile/reconcile-split` names.

   An agent_id without a registry row whose run ended (`reconcile/ended-row?`)
   answers that it ended, how and when, not \"Agent not found\".

   A ling on a registered headless backend also carries `:liveness-age-ms`,
   the time since its loop last made progress, so a stalled ling no longer
   reads as plain \"working\". A silent row no headless backend knows carries
   `:unconfirmed true` and `:age-ms` (G2)."
  [{:keys [agent_id type project_id include_stale]}]
  (let [eid    (when (and agent_id (not= agent_id "coordinator")) agent_id)
        stale? (boolean include_stale)
        merge-elisp #(helpers/split-elisp-lings % {:include-stale? stale?})
        status-fn (backend-status-fn)
        with-age  #(annotate-liveness status-fn %)]
    (try
      (cond
        eid
        (if-let [agent-data (queries/get-slave eid)]
          (mcp-json {:agent (helpers/format-agent (first (with-age [agent-data])))})
          (if-let [msg (ended-message eid)]
            (mcp-error msg)
            (mcp-error (str "Agent not found: " eid))))
        type
        (let [agent-type (keyword type)
              depth (when (agent-type-registry/valid-type? agent-type)
                      (agent-type-registry/type-depth agent-type))
              {all-agents :agents :keys [hidden]}
              (if project_id
                {:agents (queries/get-slaves-by-project project_id :include-stale? stale?)}
                (if (= agent-type :ling)
                  (merge-elisp (queries/get-all-slaves :include-stale? stale?))
                  {:agents (queries/get-all-slaves :include-stale? stale?)}))
              filtered (if depth
                         (filter #(= depth (:slave/depth %)) all-agents)
                         all-agents)]
          (mcp-json (with-hidden (helpers/format-agents (with-age filtered)) hidden)))
        project_id
        (mcp-json (helpers/format-agents (with-age (queries/get-slaves-by-project project_id :include-stale? stale?))))
        :else
        (let [{:keys [agents hidden]} (merge-elisp (queries/get-all-slaves :include-stale? stale?))]
          (mcp-json (with-hidden (helpers/format-agents (with-age agents)) hidden))))
      (catch Exception e
        (log/error "Failed to get agent status" {:error (ex-message e)})
        (mcp-error (str "Failed to get status: " (ex-message e)))))))

(defn shout-ring
  "The swarm's agent shout ring as a plain {agent-id entry} map, resolved ON
   EVERY CALL (`hive-mcp.hivemind.state/current-agent-registry`), or nil when
   the swarm addon is not on the classpath.

   `hm-state/agent-registry` is a LOAD-TIME snapshot: after the addon reloads
   (or was absent when this host loaded) it names an atom nobody writes to, so
   reading it gave a digest with no rows while lings were working (feedback
   2026-12-15, item 6). The live registry is the one `hivemind status` reads."
  []
  (some-> (hm-state/current-agent-registry) :atom deref))

(m/=> shout-ring [:=> [:cat] [:maybe :map]])

(defn handle-digest
  "Compact per-agent status rows projected from the hivemind shout ring.

   The PULL side of the audience change. Shouts now reach only their spawner
   and a per-turn burst collapses to one rollup, so the running picture is no
   longer pushed into everybody's context — this is where you ask for it.

   Params:
     :agent_id — restrict to that agent's OWN children
     :verbose  — also return the rendered one-line-per-agent text

   Rows: {:a agent :e last-event :m last-message :t task :turn n
          :parent spawner :idle-s seconds :shouts ring-depth}, freshest first."
  [{:keys [agent_id verbose]}]
  (try
    (let [registry (or (shout-ring) {})
          rows (digest/roster (System/currentTimeMillis) registry
                              {:only-children-of agent_id})]
      (mcp-json
       (cond-> {:agents rows
                :count (count rows)
                :active (count (filter #(< (:idle-s %) 60) rows))}
         verbose (assoc :rendered (digest/render rows)))))
    (catch Exception e
      (log/warn "agent digest failed:" (.getMessage e))
      (mcp-error (str "Digest failed: " (.getMessage e))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def StatusParams
  "agent status / digest params: an open map, every key optional."
  [:maybe [:map
           [:agent_id {:optional true} [:maybe :string]]
           [:type {:optional true} [:maybe [:or :string :keyword]]]
           [:project_id {:optional true} [:maybe :string]]
           [:include_stale {:optional true} :any]
           [:verbose {:optional true} :any]]])

(def AnnotatedRow
  "A row after `annotate-liveness`: :slave/liveness-age-ms, when copied, is
   a non-negative number; :slave/turns and :slave/cost-usd, when the backend
   reported them, ride along and are absent otherwise."
  [:map
   [:slave/liveness-age-ms {:optional true} [:and number? [:>= 0]]]
   [:slave/turns {:optional true} number?]
   [:slave/cost-usd {:optional true} number?]
   [:ling/backend {:optional true} [:maybe [:or :keyword :string]]]
   [:ling/effort {:optional true} [:maybe [:or :keyword :string]]]])

(m/=> annotate-liveness
      [:=> [:cat helpers/Port [:maybe [:sequential :map]]] [:vector AnnotatedRow]])

(m/=> backend-status-fn
      [:function
       [:=> [:cat] helpers/Port]
       [:=> [:cat helpers/Port] helpers/Port]])

(m/=> handle-status [:=> [:cat StatusParams] rb/McpResponse])

(m/=> handle-digest [:=> [:cat StatusParams] rb/McpResponse])
