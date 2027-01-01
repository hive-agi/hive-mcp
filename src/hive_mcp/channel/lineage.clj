(ns hive-mcp.channel.lineage
  "Who spawned a shout's author, for rows that do not say.

   A ling's runtime telemetry (`bb-ling turn N`) is shouted without a
   :parent-id even when the ling has one, so the audience rules saw it as a
   root-level, project-scoped row and every coordinator sharing the project
   tree read it (HIVEMIND-PIGGYBACK-LEAK, kanban 20261008232949-5b0f7835).
   `attach-parents` fills the parent from the swarm registry before routing.

   `attach-parents` is pure; `registry-parent-of` is the boundary.

   The spawn journal below is the record of who spawned whom that a wrap reads:
   it holds registrations only, never what a shout says about itself, and keeps
   them after the registry has dropped the ling. `remember-spawn!` writes it,
   `spawns` reads it, `descent` (pure) answers what one session may claim."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-mcp.context.request :as ctx]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def Msg
  "A buffered shout row; only :agent-id and :parent-id are read here."
  [:map
   [:agent-id {:optional true} [:maybe :string]]
   [:parent-id {:optional true} [:maybe :string]]])

(def ParentOf
  "agent-id -> parent id lookup (a fn or a map)."
  [:or [:map-of :string :string] [:=> [:cat :string] [:maybe :string]]])

(defn attach-parents
  "MSGS with each row's missing :parent-id filled from (parent-of agent-id).
   A row that names a parent keeps it; a lookup that answers nil or blank adds
   nothing. Pure in `parent-of`."
  [parent-of msgs]
  (mapv (fn [{:keys [agent-id parent-id] :as msg}]
          (if (or (some? parent-id) (nil? agent-id))
            msg
            (let [p (parent-of agent-id)]
              (if (and (string? p) (not (str/blank? p)))
                (assoc msg :parent-id p)
                msg))))
        msgs))

(m/=> attach-parents [:=> [:cat ParentOf [:sequential Msg]] [:vector Msg]])

(defn learned-parents
  "KNOWN agent -> parent map grown by every row in MSGS that names its parent.
   Pure."
  [known msgs]
  (into known
        (keep (fn [{:keys [agent-id parent-id]}]
                (when (and (string? agent-id) (string? parent-id) (not (str/blank? parent-id)))
                  [agent-id parent-id])))
        msgs))

(m/=> learned-parents [:=> [:cat [:map-of :string :string] [:sequential Msg]] [:map-of :string :string]])

(defonce ^{:private true
           :doc "agent-id -> parent, remembered from rows and registry hits, so a
                 ling's rows still route to its coordinator after the registry
                 has forgotten the ling."}
  known-parents
  (atom {}))

(defn registry-parent-of
  "agent-id -> spawning agent id: the live swarm registry, else the parent last
   seen for that agent. Memoized for one read; nil when neither knows."
  []
  (let [get-slave (rescue nil (requiring-resolve 'hive-mcp.swarm.datascript.queries/get-slave))]
    (memoize
     (fn [agent-id]
       (let [p (when get-slave (rescue nil (:slave/parent (get-slave agent-id))))]
         (if (and (string? p) (not (str/blank? p)))
           (do (swap! known-parents assoc agent-id p) p)
           (get @known-parents agent-id)))))))

(m/=> registry-parent-of [:=> [:cat] [:=> [:cat :any] [:maybe :string]]])

(defn with-parents
  "MSGS with missing parents filled, after learning parents from every row in
   SEEN (the whole buffer, so a parent named once is remembered)."
  [seen msgs]
  (swap! known-parents learned-parents seen)
  (attach-parents (registry-parent-of) msgs))

(m/=> with-parents [:=> [:cat [:sequential Msg] [:sequential Msg]] [:vector Msg]])

;; =============================================================================
;; Spawn journal
;; =============================================================================

(def Link
  "One spawn: agent :id was registered below :parent at :at, in epoch ms. A nil
   :parent is an agent nobody spawned: it ends what an earlier registration of
   the id said. An :at of 0 means the time is not known."
  [:map [:id :string] [:parent [:maybe :string]] [:at [:int {:min 0}]]])

(def Span
  "[from until], in epoch ms, in which an agent id was one session's. A nil
   until is still open."
  [:tuple [:int {:min 0}] [:maybe [:int {:min 0}]]])

(def ^:private spawn-journal-cap
  "The most spawns the journal holds. Override with the system property
   hive.spawn-journal.capacity."
  (Long/parseLong (or (System/getProperty "hive.spawn-journal.capacity") "10000")))

(defonce ^{:private true
           :doc "The Links of this server's life, oldest first."}
  spawn-journal
  (atom []))

(defn- agent-id
  "X when it can name an agent, else nil."
  [x]
  (when (and (string? x) (not (str/blank? x))) x))

(defn- link
  "The Link of agent ID below PARENT, nil when ID names no agent. A PARENT that
   names none, or ID itself, is no parent."
  [id parent at]
  (when-let [id (agent-id id)]
    {:id id :parent (when (not= id parent) (agent-id parent)) :at at}))

(defn journal-spawn
  "JOURNAL with the Link SPAWN added, holding at most CAP links: the oldest go
   first. It adds nothing when it says nothing new: the agent is already below
   that parent, and the parent's name has not gone to another agent since; or
   it has no parent and none is known. Pure."
  [journal {:keys [id parent] :as spawn} cap]
  (let [latest (some #(when (or (= id (:id %)) (= parent (:id %))) %) (rseq journal))]
    (if (if latest
          (= [id parent] ((juxt :id :parent) latest))
          (nil? parent))
      journal
      (let [grown (conj journal spawn)
            over  (- (count grown) cap)]
        (if (pos? over) (into [] (subvec grown over)) grown)))))

(m/=> journal-spawn [:=> [:cat [:vector Link] Link [:int {:min 1}]] [:vector Link]])

(defn remember-spawn!
  "Boundary: journal that agent ID was registered below PARENT just now. Without
   a parent the registration ends what the journal knew of the id: the name is
   nobody's ling any more. An id that names no agent is ignored."
  [id parent]
  (when-let [spawn (link id parent (System/currentTimeMillis))]
    (swap! spawn-journal journal-spawn spawn spawn-journal-cap))
  nil)

(m/=> remember-spawn! [:=> [:cat :any :any] :nil])

(defn remember-running!
  "Boundary: journal an agent this server found running below PARENT, and did
   not see registered. One the journal does not hold is added without a time.
   One it holds is moved below another PARENT from now on; without a PARENT, or
   with the known one, nothing is new."
  [id parent]
  (when-let [{:keys [id parent] :as found} (link id parent (System/currentTimeMillis))]
    (when parent
      (swap! spawn-journal
             (fn [journal]
               (let [known (some #(when (= id (:id %)) %) (rseq journal))]
                 (cond
                   (nil? known)                (journal-spawn journal (assoc found :at 0) spawn-journal-cap)
                   (= parent (:parent known)) journal
                   :else                       (journal-spawn journal found spawn-journal-cap)))))))
  nil)

(m/=> remember-running! [:=> [:cat :any :any] :nil])

(defn row-parent
  "The parent a slave registry row names, nil when it names none. It is under
   :slave/parent, as an id or a pulled {:slave/id} map, else :slave/parent-id."
  [{:slave/keys [parent parent-id]}]
  (or (agent-id (if (map? parent) (:slave/id parent) parent)) (agent-id parent-id)))

(m/=> row-parent [:=> [:cat [:maybe :map]] [:maybe :string]])

(defn- row-link
  "The Link a slave registry row states, its time unknown; nil when the row
   names no parent."
  [row]
  (let [spawn (link (:slave/id row) (row-parent row) 0)]
    (when (:parent spawn) spawn)))

(defn with-rows
  "JOURNAL plus the Links of the registry ROWS whose agent it does not hold.
   Pure."
  [journal rows]
  (let [held (into #{} (map :id) journal)]
    (into (vec (vals (into {}
                           (comp (keep row-link) (remove (comp held :id)) (map (juxt :id identity)))
                           rows)))
          journal)))

(m/=> with-rows [:=> [:cat [:vector Link] [:maybe [:sequential [:maybe :map]]]] [:vector Link]])

(defn spawns
  "Boundary: every spawn this server knows of, from the journal and the
   registry ROWS."
  [rows]
  (with-rows @spawn-journal rows))

(m/=> spawns [:=> [:cat [:maybe [:sequential [:maybe :map]]]] [:vector Link]])

(defn- in-force
  "Of one agent's LINKS, oldest first, the one that held at AT: the first when
   AT is unknown, nil when none had been made yet."
  [links at]
  (if (zero? at)
    (first links)
    (last (filter #(<= (:at %) at) links))))

(defn- below?
  "Whether SPAWN's chain of spawners reaches ROOT as ROOT now is. BY-ID is
   agent id -> its Links; each spawner is the one in force when the agent below
   it was spawned."
  [by-id root spawn]
  (loop [{:keys [id parent at]} spawn, seen #{}]
    (let [up (in-force (by-id parent) at)]
      (cond
        (= root parent)                    (= up (peek (by-id root)))
        (or (nil? up) (contains? seen id)) false
        :else                              (recur up (conj seen id))))))

(defn descent
  "What is ROOT's by SPAWNS, Links in the order they were made. Pure.

   :spans    ROOT and every agent id spawned below it, at any depth, each with
             the Spans in which the id was ROOT's.
   :lineage  the ids among them that are ROOT's now, for rows that name their
             author but not their time. A name another session used before or
             after is one session's at a time, so such a row always has an
             owner and never two.

   Both are empty for a blank ROOT and for the bare `coordinator` role, which
   names every coordinator session at once."
  [root spawns]
  (if (or (str/blank? root) (= ctx/coordinator-role root))
    {:spans {} :lineage #{}}
    (let [by-id (group-by :id spawns)
          held  (fn [links]
                  (into []
                        (keep (fn [[spawn after]]
                                (when (below? by-id root spawn) [(:at spawn) (:at after)])))
                        (partition 2 1 [nil] links)))
          below (into {}
                      (comp (map (fn [[id links]] [id (held links)]))
                            (filter (fn [[id spans]] (and (seq spans) (not= id root)))))
                      by-id)]
      {:spans   (assoc below root [[(:at (peek (by-id root)) 0) nil]])
       :lineage (into #{root}
                      (keep (fn [[id spans]]
                              (let [[_from until] (peek spans)] (when (nil? until) id))))
                      below)})))

(m/=> descent [:=> [:cat [:maybe :string] [:vector Link]]
               [:map
                [:spans [:map-of :string [:vector Span]]]
                [:lineage [:set :string]]]])
