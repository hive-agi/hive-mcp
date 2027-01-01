(ns hive-mcp.crystal.wrap-scope
  "Whom a wrap may speak for.

   `agent_id` on a wrap is what the caller typed, so it proves nothing. A caller
   may wrap itself and the agents spawned below it. Another agent's work it may
   take only when that agent and every session above it have ended: then no wrap
   of theirs will come for it.

   `verdict` and `descents` are pure; `caller-scope` is the boundary that reads
   the registry, the spawn journal and the running processes for them."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-mcp.agent.grant :as grant]
            [hive-mcp.channel.audience :as audience]
            [hive-mcp.channel.lineage :as lineage]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.crystal.ownership :as ownership]
            [hive-mcp.swarm.datascript :as ds]
            [hive-mcp.tools.kanban.claim :as claim]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def agent-id-help
  "What the tool help says of a wrap's agent_id."
  (str "The agent to wrap: the caller (default) or a ling below it. A ling passes its slave-id"
       " (CLAUDE_SWARM_SLAVE_ID). Another session's id is refused while that session, or one above it,"
       " runs; once they have ended, any caller may wrap it. A name no agent has wraps the caller."))

(def Request
  "ASKED is the agent_id of the wrap and CALLER whoever its writes are
   attributed to. AGENTS are the ids with a registry row, SPAWNS the spawns this
   server knows of. LIVE? says whether an agent id still runs, SAME-SESSION?
   whether two coordinator ids are one session."
  [:map
   [:asked [:maybe :string]]
   [:caller [:maybe :string]]
   [:agents [:set :string]]
   [:spawns [:vector lineage/Link]]
   [:live? ifn?]
   [:same-session? ifn?]])

(def Verdict
  "The agents whose work, with that of everybody below them, the wrap takes; or
   why it takes none."
  [:or
   [:map {:closed true} [:roots [:vector :string]]]
   [:map {:closed true} [:refused :string]]])

(defn- names-one?
  "Whether ID names one agent: it is not blank, nor the role every coordinator
   shares."
  [id]
  (not (or (str/blank? id) (= ctx/coordinator-role id))))

(defn- known-agent?
  "Whether an agent was ever registered as ID, or ID is the form of a
   coordinator session."
  [{:keys [agents spawns]} id]
  (boolean (or (contains? agents id)
               (audience/coordinator-session id)
               (some #(or (= id (:id %)) (= id (:parent %))) spawns))))

(defn- own-ids
  "The ids CALLER goes by: its own, and for one process of a ling
   (`<slave-id>:<instance>`) the ling's, unless that name has gone to another
   ling since."
  [{:keys [caller spawns] :as request}]
  (when (names-one? caller)
    (into [caller]
          (filter (fn [ling]
                    (and (known-agent? request ling)
                         (or (not-any? #(= caller (:id %)) spawns)
                             (contains? (:lineage (lineage/descent ling spawns)) caller)))))
          (rest (grant/slave-ids caller)))))

(defn- upward
  "ID and every agent above it, by the last spawn of each. The role every
   coordinator shares is not one of them: it names no session that could end."
  [spawns id]
  (let [parent (into {} (map (juxt :id :parent)) spawns)]
    (loop [chain [id]]
      (let [up (parent (peek chain))]
        (if (and (names-one? up) (not-any? #{up} chain)) (recur (conj chain up)) chain)))))

(defn- refusal
  [caller asked runs]
  (str caller " may not wrap " asked ": that is not " caller " itself nor a ling below it, and "
       runs (when (not= asked runs) (str ", which is above " asked ","))
       " still runs and wraps that work itself. Once it has ended, any session may."))

(defn verdict
  "Whom the wrap of REQUEST speaks for. Without a CALLER the wrap is taken at
   its word. A name no agent has is only a label: the work is the caller's.
   Pure."
  [{:keys [asked caller spawns live? same-session?] :as request}]
  (let [self  (own-ids request)
        below (fn [] (into #{} (mapcat #(:lineage (lineage/descent % spawns))) self))
        label (fn [] {:roots (into [] (distinct) (cons asked self))})]
    (cond
      (not (names-one? asked))        {:roots (vec self)}
      (empty? self)                   {:roots [asked]}
      (some #{asked} self)            (label)
      (same-session? asked caller)    (label)
      (contains? (below) asked)       {:roots [asked]}
      (not-any? #(known-agent? request %)
                (grant/slave-ids asked)) (label)
      :else (if-let [runs (first (filter live? (upward spawns asked)))]
              {:refused (refusal caller asked runs)}
              {:roots [asked]}))))

(m/=> verdict [:=> [:cat Request] Verdict])

(defn descents
  "What is the ROOTS' by SPAWNS (`lineage/descent`), taken together. Pure."
  [roots spawns]
  (let [each (map #(lineage/descent % spawns) roots)]
    {:lineage (into #{} (mapcat :lineage) each)
     :spans   (apply merge-with (comp vec distinct concat) {} (map :spans each))}))

(m/=> descents [:=> [:cat [:sequential :string] [:vector lineage/Link]]
                [:map [:lineage [:set :string]] [:spans ownership/Spans]]])

(defn- running?
  "Boundary: whether agent ID still runs: a coordinator session by its process,
   a ling by its row in the registry ROWS. What cannot be measured counts as
   running, and so does every ling while the registry cannot be read (nil ROWS)."
  [rows id]
  (let [row (some (fn [id] (some #(when (= id (:slave/id %)) %) rows)) (grant/slave-ids id))]
    (cond
      (audience/coordinator-session id)
      (claim/holder-live? id (assoc (claim/default-ports) :get-slave (constantly nil)))

      row   (claim/holder-live? id {:get-slave (constantly row)})
      :else (nil? rows))))

(defn caller-scope
  "Boundary: whose work the wrap asked for AGENT-ID takes, as the :roots,
   :lineage and :spans of `harvest.collect/harvest-all`: that of the agents
   `verdict` lets it speak for, and of every ling spawned below them, at any
   depth, whether the ling runs, went quiet or was killed. WRITER-ID is the
   caller, the agent its writes are attributed to. A caller with no resolvable
   id (blank, or the bare coordinator role) owns nothing. A wrap that may not
   take that work answers {:refused <why>} instead."
  [agent-id writer-id]
  (let [rows   (rescue nil (vec (ds/get-all-slaves :include-stale? true)))
        spawns (lineage/spawns rows)
        {:keys [roots] :as answer}
        (verdict {:asked         agent-id
                  :caller        writer-id
                  :agents        (into #{} (keep :slave/id) rows)
                  :spawns        spawns
                  :live?         (partial running? rows)
                  :same-session? #(claim/same-session? %1 %2 (claim/read-session-records claim/sessions-dir))})]
    (if roots
      (assoc (descents roots spawns) :roots roots)
      answer)))

(m/=> caller-scope [:=> [:cat [:maybe :string] [:maybe :string]]
                    [:or
                     [:map
                      [:roots [:vector :string]]
                      [:lineage [:set :string]]
                      [:spans ownership/Spans]]
                     [:map [:refused :string]]]])
