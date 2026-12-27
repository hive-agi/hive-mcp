(ns hive-mcp.hivemind.status
  "Hivemind status queries and agent lifecycle management."

  (:require [hive-dsl.bounded-atom :refer [bput! bget bounded-swap!]]
            [hive-mcp.channel.core :as channel]
            [hive-mcp.channel.websocket :as ws]
            [hive-mcp.swarm.delegate :as delegate]
            [hive-mcp.swarm.datascript.registry :as registry]
            [hive-mcp.swarm.logic :as logic]
            [hive-spi.swarm.protocol :as proto]
            [hive-mcp.project.scope :as project-scope]
            [taoensso.timbre :as log]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; Both resolved per CALL, never captured at load: a load-time capture is nil
;; offline and NPEs, and goes stale when the swarm addon reloads. Offline each
;; raises the delegate's documented :swarm/addon-missing.

(defn- swarm-registry
  "The swarm registry. Offline the shim call raises :swarm/addon-missing."
  []
  (registry/get-default-registry))

(defn- hivemind-state
  "The value of hive-agent's hivemind state var SYM (a bounded atom or an
   atom). Offline it raises :swarm/addon-missing rather than answering nil."
  [sym]
  (let [ns-str "hive-agent.swarm.hivemind.state"]
    (or (some-> (delegate/resolve-var ns-str sym) deref)
        (throw (delegate/addon-missing ns-str sym)))))

(defn- backend-runtime
  "What the headless backend reports for one row: {:turns :cost-usd}, only the
   keys it actually reported. A terminal-mode ling has no such telemetry, so
   both keys are ABSENT — never zero. Resolved lazily: the swarm addon's
   headless registry is optional."
  [slave]
  (let [status (try
                 (when-let [f (requiring-resolve 'hive-mcp.tools.agent.status/backend-status-fn)]
                   ((f) slave))
                 (catch Throwable _ nil))]
    (cond-> {}
      (some? (:turns status)) (assoc :turns (:turns status))
      (some? (:cost-usd status)) (assoc :cost-usd (:cost-usd status)))))

(defn- build-agents-map
  "Build agents map from DataScript merged with message history.

   Each row also carries WHAT the ling runs on (`:backend`, `:provider`,
   `:model`, `:effort`, stamped at spawn) and HOW MUCH it has spent
   (`:turns`, `:cost-usd`, from the backend's telemetry where it reports
   them), so `hivemind status` says the same thing with `summary` as without
   (feedback 2026-12-15, item 7)."
  ([]
   (build-agents-map nil))
  ([project-id]
   (let [reg (swarm-registry)
         ds-slaves (if project-id
                     (proto/get-slaves-by-project reg project-id)
                     (proto/get-all-slaves reg))
         ;; Unwrap bounded-atom entries to get raw agent-id -> data map
         msg-history (reduce-kv (fn [acc k entry]
                                  (assoc acc k (:data entry)))
                                {}
                                @(:atom (hivemind-state 'agent-registry)))]
     (reduce
      (fn [acc slave]
        (let [slave-id (:slave/id slave)
              messages (get-in msg-history [slave-id :messages] [])
              last-seen (get-in msg-history [slave-id :last-seen])]
          (assoc acc slave-id
                 (merge
                  {:status (:slave/status slave)
                   :name (:slave/name slave)
                   :presets (vec (:slave/presets slave))
                   :cwd (:slave/cwd slave)
                   :project-id (:slave/project-id slave)
                   :current-task (:slave/current-task slave)
                   :messages messages
                   :last-seen last-seen}
                  (cond-> {}
                    (:ling/spawn-mode slave) (assoc :backend (:ling/spawn-mode slave))
                    (:ling/provider slave)   (assoc :provider (:ling/provider slave))
                    (:ling/model slave)      (assoc :model (:ling/model slave))
                    (:ling/effort slave)     (assoc :effort (:ling/effort slave)))
                  (backend-runtime slave)))))
      {}
      ds-slaves))))

(defn- delivery-channel-snapshot
  "Aggregate availability of every registered IDeliveryChannel.
   Returns {:<channel-id> <available?>}. Resolved lazily so this ns
   stays loadable even if delivery-channel registry is absent."
  []
  (try
    (when-let [get-fn (requiring-resolve 'hive-mcp.protocols.delivery-channel/get-channels)]
      (let [ch-id  (requiring-resolve 'hive-mcp.protocols.delivery-channel/channel-id)
            avail? (requiring-resolve 'hive-mcp.protocols.delivery-channel/available?)]
        (reduce (fn [acc ch]
                  (assoc acc (@ch-id ch) (boolean (@avail? ch))))
                {}
                (@get-fn))))
    (catch Throwable _ {})))

;; Value schemas for the contracts below.

(def AgentId [:string {:gen/elements ["ling-a" "ling-b"]}])

(def AgentView
  "One agent as get-status reports it. The observability keys (:backend
   :provider :model :effort :turns :cost-usd) are optional: they are present
   when the registry stamped them at spawn and the backend reports telemetry,
   absent otherwise — never a fabricated zero."
  [:map [:status :any] [:name :any] [:presets [:vector :any]] [:cwd :any]
   [:project-id :any] [:current-task :any] [:messages [:sequential :any]] [:last-seen :any]
   [:backend {:optional true} [:maybe [:or :keyword :string]]]
   [:provider {:optional true} [:maybe :string]]
   [:model {:optional true} [:maybe :string]]
   [:effort {:optional true} [:maybe [:or :keyword :string]]]
   [:turns {:optional true} [:maybe number?]]
   [:cost-usd {:optional true} [:maybe number?]]])

(def Status
  "What get-status answers."
  [:map
   [:agents [:map-of :any AgentView]]
   [:project-id [:maybe :string]]
   [:pending-asks [:vector [:map [:ask-id :any] [:agent-id :any] [:question :any] [:options :any]]]]
   [:pending-swarm-prompts [:vector [:map [:slave-id :any] [:prompt :any]]]]
   [:channel-connected :boolean]
   [:ws-connected :boolean]
   [:ws-clients nat-int?]
   [:delivery-channels [:map-of :any :boolean]]
   [:delivery-up? :boolean]])

(defn get-status
  "Get current hivemind status, optionally filtered by project-id.

   Status includes:
   - :channel-connected / :ws-connected — legacy Emacs-bound booleans
   - :delivery-channels {channel-id -> available?} — frontend-agnostic
     view across every registered IDeliveryChannel (NATS, file-tail,
     piggyback, websocket, olympus, ...). Use this to decide whether
     delivery is up regardless of which transport is available."
  ([]
   (get-status nil))
  ([project-id]
   (let [channels (delivery-channel-snapshot)]
     {:agents (build-agents-map project-id)
      :project-id project-id
      :pending-asks (mapv (fn [[id {:keys [question options agent-id] :as entry}]]
                            (merge {:ask-id id
                                    :agent-id agent-id
                                    :question question
                                    :options options}
                                   (select-keys entry [:context :expects :cc])))
                          @(hivemind-state 'pending-asks))
      :pending-swarm-prompts (mapv (fn [[slave-id entry]]
                                     (let [{:keys [prompt timestamp session-id received-at]} (:data entry)]
                                       {:slave-id slave-id
                                        :prompt prompt
                                        :timestamp timestamp
                                        :session-id session-id
                                        :received-at received-at}))
                                   @(:atom (hivemind-state 'pending-swarm-prompts)))
      :channel-connected (channel/server-connected?)
      :ws-connected (ws/connected?)
      :ws-clients (ws/client-count)
      :delivery-channels channels
      :delivery-up? (boolean (some true? (vals channels)))})))

(m/=> get-status
      [:function [:=> [:cat] Status] [:=> [:cat [:maybe :string]] Status]])

(defn get-agent-messages
  "Get recent messages from a specific agent."
  [agent-id]
  (let [reg (swarm-registry)
        msg-history-entry (bget (hivemind-state 'agent-registry) agent-id)
        ds-slave (proto/get-slave reg agent-id)]
    (cond
      msg-history-entry (:messages msg-history-entry)
      ds-slave []
      :else nil)))

;; The agent's messages, [] for a known slave with no history, nil otherwise.
(m/=> get-agent-messages [:=> [:cat :any] [:maybe [:sequential :any]]])

(defn register-agent!
  "Register an agent in the hivemind registry."

  [agent-id metadata]
  (let [now (System/currentTimeMillis)
        reg (swarm-registry)]
    (bput! (hivemind-state 'agent-registry) agent-id
           {:messages []
            :last-seen now})
    (when-not (proto/get-slave reg agent-id)
      (let [cwd (:cwd metadata)
            project-id (when cwd (project-scope/get-current-project-id cwd))]
        (proto/add-slave! reg agent-id
                          {:name (or (:name metadata) agent-id)
                           :status :idle
                           ;; No parent is known here: a self-registering agent is a ling at depth 1.
                           :depth 1
                           :presets (:presets metadata)
                           :cwd cwd
                           :project-id project-id})))
    (log/info "Agent registered in hivemind:" agent-id)
    true))

(m/=> register-agent!
      [:=> [:cat AgentId [:maybe [:map [:name {:optional true} [:maybe :string]]
                                   [:cwd {:optional true} [:maybe :string]]
                                   [:presets {:optional true} :any]]]]
       [:= true]])

(defn clear-agent!
  "Remove an agent from the registry and release all claims."
  [agent-id]
  (let [reg (swarm-registry)]
    (bounded-swap! (hivemind-state 'agent-registry) dissoc agent-id)
    (logic/release-claims-for-slave! agent-id)
    (proto/remove-slave! reg agent-id)
    (log/info "Agent cleared from hivemind:" agent-id)))

(m/=> clear-agent! [:=> [:cat :any] :nil])
