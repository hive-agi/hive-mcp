(ns hive-mcp.tools.swarm.status
  "Swarm status handlers - status, lings-available, broadcast, and list-presets."
  (:require [hive-mcp.tools.swarm.core :as core]
            [hive-mcp.tools.swarm.registry :as registry]
            [hive-mcp.tools.swarm.state :as state]
            [hive-mcp.transport.delivery :as delivery]
            [hive-spi.editor.services :as svc]
            [clojure.data.json :as json]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-mcp.agent.grant :as grant]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(declare headless-registry-rows)

(defn query-elisp-lings
  "Query elisp for list of lings when Clojure registry is empty."
  []
  (when (core/swarm-addon-available?)
    (let [{:keys [success result timed-out]}
          (svc/invoke :vessel :dispatch {:op :swarm/list-lings} 3000)]
      (when (and success (not timed-out))
        (rescue nil
                (let [parsed (json/read-str result :key-fn keyword)]
                  (when (sequential? parsed)
                    parsed)))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def LingsData
  "Registry lings keyed by id, or the elisp list of ling maps."
  [:maybe [:or [:map-of :any :map] [:sequential :map]]])

(m/=> format-lings-for-response [:=> [:cat LingsData] [:map-of :any [:map [:age-minutes [:maybe :int]]]]])

(m/=> query-elisp-lings [:=> [:cat] [:maybe [:sequential :any]]])

(m/=> handle-lings-available [:=> [:cat :any] core/SwarmResponse])

(m/=> handle-swarm-broadcast [:=> [:cat [:maybe :map]] core/SwarmResponse])

(m/=> handle-swarm-list-presets [:=> [:cat :any] core/SwarmResponse])

(m/=> handle-swarm-status [:=> [:cat [:maybe :map]] core/SwarmResponse])

(defn format-lings-for-response
  "Format lings data for MCP response."
  [lings-data]
  (cond
    (map? lings-data)
    (into {}
          (map (fn [[id info]]
                 [id (assoc info
                            :age-minutes (quot (- (System/currentTimeMillis)
                                                  (or (:spawned-at info) 0))
                                               60000))])
               lings-data))

    (sequential? lings-data)
    (into {}
          (map (fn [ling]
                 [(or (:slave-id ling) (:slave_id ling))
                  {:name (:name ling)
                   :presets (:presets ling)
                   :cwd (:cwd ling)
                   :project-id (:project-id ling)
                   :status (:status ling)
                   :age-minutes nil}])
               lings-data))

    :else {}))

(defn headless-status-payload
  "The swarm status this JVM can answer with no editor: its registry rows as
   `:slaves-detail` (each {:slave-id :name :status :cwd :project-id :spawn-mode}),
   plus the counts a coordinator reads. Pure over `rows`."
  [rows]
  (let [detail (mapv (fn [row]
                       (cond-> {:slave-id   (:slave/id row)
                                :name       (:slave/name row)
                                :status     (or (:slave/status row) :idle)
                                :cwd        (:slave/cwd row)
                                :project-id (:slave/project-id row)}
                         (:ling/spawn-mode row) (assoc :spawn-mode (:ling/spawn-mode row))))
                     rows)]
    {:slaves-detail detail
     :count         (count detail)
     :by-status     (frequencies (map :status detail))
     :via           "headless-registry"}))

(m/=> headless-status-payload
      [:=> [:cat [:maybe [:sequential :map]]]
       [:map [:slaves-detail [:vector :map]] [:count nat-int?]
        [:by-status [:map-of :any nat-int?]] [:via :string]]])

(defn handle-swarm-status
  "Get swarm status including all slaves and their states.

   With a swarm vessel answering, the editor's slave table is the picture. With
   no vessel the registry's own rows answer instead, so status works headless
   and says so through :via."
  [{:keys [slave_id]}]
  (if (core/swarm-addon-available?)
    (let [{:keys [success result error timed-out]} (svc/invoke :vessel :dispatch {:op :swarm/status, :slave-id slave_id} 5000)]
      (cond
        timed-out
        (core/mcp-timeout-error "Status check")

        success
        (try
          (let [parsed (json/read-str result :key-fn keyword)
                slaves-detail (:slaves-detail parsed)
                merged-slaves (state/merge-hivemind-into-slaves slaves-detail)
                merged-parsed (if merged-slaves
                                (assoc parsed :slaves-detail merged-slaves)
                                parsed)]
            (core/mcp-success merged-parsed))
          (catch Exception e
            (log/warn "Failed to merge hivemind status:" (.getMessage e))
            (core/mcp-success result)))

        :else
        (core/mcp-error (str "Error: " error))))
    (let [rows (headless-registry-rows)
          rows (if slave_id (filterv #(= slave_id (:slave/id %)) rows) rows)]
      (core/mcp-success (headless-status-payload rows)))))

(defn handle-lings-available
  "List all available lings with their metadata.

   The registry answers first; with no editor vessel there is no elisp fallback
   to make, and the answer names the source it took."
  [_]
  (let [registry-lings (rescue {} (registry/get-available-lings))
        elisp (when (empty? registry-lings) (query-elisp-lings))
        lings-data (if (empty? registry-lings)
                     (or elisp {})
                     registry-lings)
        formatted (format-lings-for-response lings-data)
        source (if (empty? registry-lings)
                 (cond (seq lings-data) "elisp-fallback"
                       (core/vessel-registered?) "empty"
                       :else "empty-headless")
                 "registry")]
    (core/mcp-success {:count (count formatted)
                       :lings formatted
                       :source source})))

;; =============================================================================
;; Headless paths — the swarm answers from this JVM when no editor vessel does
;; =============================================================================

(defn headless-broadcast
  "Broadcast PROMPT to every ling of `recipients` in this JVM, each through the
   :delivery transport chain (config [:transports :delivery :chain] — :nats-inbox,
   :headless-ling, ...). The editor vessel is an optional path for terminal
   lings and is never reached here; a terminal ling whose editor is absent
   reports itself in :failed without blocking the rest.

   `recipients` is a seq of registry rows ({:slave/id ...}) and `deliver!` the
   delivery port (fn [{:to :message}] -> Result), both injected so a test
   drives the fan-out with no transport. Answers the broadcast payload:
   {:delivered-count :recipient-ids :delivered-ids :failed}."
  [prompt recipients deliver!]
  (let [rows (filter #(:slave/id %) recipients)
        ids  (->> rows (map :slave/id) distinct vec)
        results (mapv (fn [id]
                        [id (try (deliver! {:to id :message prompt})
                                 (catch Exception e
                                   (log/warn "Headless broadcast to" id "threw:" (ex-message e))
                                   {:error :delivery/threw :error/kind :unavailable
                                    :message (ex-message e)}))])
                      ids)
        ok?  (fn [[_ res]]
               (or (true? (:ok? res))
                   (and (map? res) (nil? (:error res)) (not (:error/kind res)))
                   (and (map? res) (some? (:ok res)))))
        delivered (vec (for [[id res] results :when (ok? [id res])] id))
        failed    (vec (for [[id res] results :when (not (ok? [id res]))]
                         {:slave-id id :error (or (:error res) :delivery/failed)}))]
    {:delivered-count (count delivered)
     :recipient-ids   ids
     :delivered-ids   delivered
     :failed          failed}))

(defn headless-registry-rows
  "Boundary: the swarm registry's ling rows, or [] when the registry cannot be
   read (no swarm addon on the classpath). Resolved late so this namespace adds
   no load edge to the registry it reads."
  []
  (rescue []
          (when-let [get-all (requiring-resolve 'hive-mcp.swarm.datascript.queries/get-all-slaves)]
            (vec (get-all)))))

(m/=> headless-registry-rows [:=> [:cat] [:vector :map]])

(defn- headless-recipients
  "The rows a headless broadcast may reach: the registry's LING rows only
   (`grant/ling-row?`, lineage depth 1 and deeper). A coordinator row sits at
   depth 0 and is never a broadcast target, so a headless broadcast cannot
   land in another coordinator's inbox through the :delivery chain."
  []
  (filterv grant/ling-row? (headless-registry-rows)))

(m/=> headless-broadcast
      [:=> [:cat [:maybe :string] [:maybe [:sequential :map]] ifn?]
       [:map [:delivered-count nat-int?] [:recipient-ids [:vector :string]]]])

(m/=> headless-recipients [:=> [:cat] [:vector :map]])

(defn handle-swarm-broadcast
  "Broadcast a prompt to all slaves.

   With a swarm vessel answering, the editor's slave table takes the broadcast
   (vterm/claude lings live there). With no vessel — the headless default —
   the prompt goes to this JVM's headless lings through the :delivery
   transport chain, so a broadcast works with no editor running."
  [{:keys [prompt]}]
  (if (core/swarm-addon-available?)
    (let [{:keys [success result error timed-out]} (svc/invoke :vessel :dispatch {:op :swarm/broadcast, :prompt prompt} 5000)]
      (cond
        timed-out
        (core/mcp-timeout-error "Broadcast operation")

        success
        (try
          (let [task-ids (json/read-str result :key-fn keyword)
                delivered-count (count task-ids)]
            (if (zero? delivered-count)
              (core/mcp-error-json
               {:error "no-targets"
                :message "No slaves available to broadcast to. Spawn slaves first with swarm_spawn."
                :delivered-count 0
                :task-ids []})
              (core/mcp-success
               {:delivered-count delivered-count
                :task-ids task-ids
                :via "emacs-vessel"
                :message (format "Broadcast delivered to %d slave(s)" delivered-count)})))
          (catch Exception e
            (log/warn "Failed to parse broadcast result:" (.getMessage e))
            (core/mcp-success result)))

        :else
        (core/mcp-error (str "Error: " error))))
    (let [{:keys [delivered-count recipient-ids delivered-ids failed]}
          (headless-broadcast prompt (headless-recipients) delivery/deliver!)]
      (if (zero? delivered-count)
        (core/mcp-error-json
         {:error "no-targets"
          :message (if (empty? recipient-ids)
                     "No headless lings to broadcast to. Spawn a ling with agent spawn first."
                     "No headless ling accepted the broadcast.")
          :delivered-count 0
          :recipient-ids recipient-ids
          :failed failed
          :via "delivery-chain"})
        (core/mcp-success
         {:delivered-count delivered-count
          :task-ids delivered-ids
          :recipient-ids recipient-ids
          :via "delivery-chain"
          :message (format "Broadcast delivered to %d ling(s)" delivered-count)})))))

(defn headless-presets
  "The presets this JVM ships and the operator configured, read from the
   preset directory with no editor and no vector store: [{:name :title
   :category :file}]. `dir` defaults to the configured preset directory."
  ([]
   (headless-presets (rescue nil ((requiring-resolve 'hive-mcp.presets.resolve/configured-dir)))))
  ([dir]
   (rescue []
           (->> (when dir ((requiring-resolve 'hive-mcp.presets.core/scan-presets-dir) dir))
                (mapv (fn [{:keys [name title category file-path]}]
                        {:name name :title title :category category :file file-path}))))))

(m/=> headless-presets
      [:function
       [:=> [:cat] [:vector :map]]
       [:=> [:cat [:maybe :string]] [:vector :map]]])

(defn handle-swarm-list-presets
  "List available swarm presets.

   A swarm vessel answers when one is running; with no editor the list comes
   from this JVM's preset directory, so the command works headless."
  [_]
  (if (core/swarm-addon-available?)
    (let [{:keys [success result error timed-out]}
          (svc/invoke :vessel :dispatch {:op :swarm/list-presets} 5000)]
      (cond
        timed-out
        (core/mcp-timeout-error "List presets")

        success
        (core/mcp-success result)

        :else
        (core/mcp-error (str "Error: " error))))
    (let [presets (headless-presets)]
      (core/mcp-success {:presets (mapv :name presets)
                         :detail presets
                         :count (count presets)
                         :via "headless-local"}))))
