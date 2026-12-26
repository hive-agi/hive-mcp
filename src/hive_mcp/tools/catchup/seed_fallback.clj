(ns hive-mcp.tools.catchup.seed-fallback
  "Catchup's fallback to the shipped seed pack.

   A new user's first call is `workflow catchup`. When the memory store has no
   operating knowledge to give (it is not configured, it does not answer, or
   it holds no axioms, principles or conventions), catchup answers from the
   seed pack shipped with hive-mcp (resources/hive-mcp/skills/*/SKILL.md,
   hive-getting-started first) and says plainly that it fell back, why, and
   the one command that fixes it.

   The pack is read through `hive-mcp.memory.seed.pack/guidance` (memory
   first, the shipped files as fallback), resolved by symbol: the memory
   namespaces are an extraction target and this namespace is kernel. When the
   pack is not on the classpath the answer still names the reason and the fix.

   A store that answers with knowledge is untouched: `decide` answers nil and
   the catchup answer is byte-for-byte what it was."
  (:require [clojure.data.json :as json]
            [hive-mcp.extensions.soft :as soft]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.tools.catchup.outcome :as outcome]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def block-name
  "The `_block` name of the fallback section. Pinned inline by catchup.budget."
  "seed-pack")

(def first-skill
  "The skill a new user reads first; it leads the fallback section."
  "hive-getting-started")

(def knowledge-buckets
  "Catchup buckets that hold operating knowledge. All empty means the store
   has nothing to teach, whatever else (sessions, wraps) it holds."
  [:axioms :principles :priority-principles :priority-conventions :conventions])

(def Reason [:enum :store-not-configured :store-down :store-empty])

(def Decision
  [:map [:reason Reason] [:why :string] [:fix :string] [:compact? {:optional true} :boolean]])

(def fix-seed
  "The command that fills an empty store."
  "memory command=\"seed\"")

(def fix-start-store
  "What fixes a store that does not answer."
  (str "Start the configured memory store (Milvus or Qdrant), then run workflow catchup again; "
       "project command=\"config doctor\" names the backend and the address hive-mcp expects."))

(def fix-configure-store
  "What fixes a server with no memory store."
  (str "Configure a memory store (project command=\"config doctor\" names what is missing), "
       "restart hive-mcp, then run " fix-seed "."))

;;; ------------------------------------------------------------- deciding

(defn knowledge-empty?
  "Pure: true when every `knowledge-buckets` bucket of BUCKETS is empty."
  [buckets]
  (every? #(empty? (get buckets %)) knowledge-buckets))

(m/=> knowledge-empty? [:=> [:cat [:maybe :map]] :boolean])

(defn probe-store
  "Ask the registered store whether it answers. {:reachable? true} or
   {:reachable? false :why text}. Never throws."
  []
  (try
    (let [h (mem-proto/health-check (mem-proto/get-store))]
      (if (:healthy? h)
        {:reachable? true}
        {:reachable? false
         :why (str "the memory store's health check answered unhealthy"
                   (when-let [e (first (:errors h))] (str ": " e)))}))
    (catch Throwable t
      {:reachable? false
       :why (str "the memory store did not answer: " (or (ex-message t) (str (class t))))})))

(m/=> probe-store [:=> [:cat] [:map [:reachable? :boolean] [:why {:optional true} :string]]])

(defn decide
  "When catchup must fall back to the shipped seed pack, why: a Decision, or
   nil when the store answered with knowledge. BUNDLE is the bundle query
   outcome, BUCKETS the promoted buckets, PROBE a zero-arg store probe (see
   `probe-store`), called only when there is no knowledge to show."
  [bundle buckets probe]
  (cond
    (not (outcome/available? bundle))
    {:reason :store-down
     :why    (str "the memory query failed"
                  (when-let [w (first (:warnings bundle))]
                    (str ": " (:label w) " " (name (:status w))
                         (when (:message w) (str " (" (:message w) ")")))))
     :fix    fix-start-store}

    (not (knowledge-empty? buckets))
    nil

    :else
    (let [{:keys [reachable? why]} (probe)]
      (if reachable?
        (cond-> {:reason :store-empty
                 :why    "the memory store answers but holds no axioms, principles or conventions for this project"
                 :fix    fix-seed}
          ;; Sessions, wraps or decisions are still shown: say the fallback in
          ;; the header only, so the answer's blocks and budget stay as they were.
          (some seq (vals buckets)) (assoc :compact? true))
        {:reason :store-down :why why :fix fix-start-store}))))

(m/=> decide [:=> [:cat [:maybe :map] [:maybe :map] ifn?] [:maybe Decision]])

;;; ------------------------------------------------------------- the pack

(defn- read-entry-fn
  "id -> entry over the registered store, for pack/guidance; nil when the
   store is down or absent so guidance goes straight to the shipped files."
  [reason]
  (when (and (= :store-empty reason) (mem-proto/store-set?))
    (let [store (mem-proto/get-store)]
      (fn [id] (mem-proto/get-entry store id)))))

(defn load-guidance
  "hive-mcp.memory.seed.pack/guidance for REASON, or nil when the pack is not
   on the classpath or cannot be read."
  [reason]
  (when-let [guidance (soft/resolve-soft 'hive-mcp.memory.seed.pack/guidance)]
    (try (guidance (read-entry-fn reason))
         (catch Throwable _ nil))))

(defn- first-skill-first [skills]
  (let [{lead true more false} (group-by #(= first-skill (:skill/name %)) skills)]
    (vec (concat lead more))))

(defn- said-plainly
  "One sentence naming the fallback, its cause and its fix."
  [{:keys [reason why fix]} pack?]
  (str "Memory had no operating knowledge for this catchup ("
       (name reason) ": " why "), so "
       (if pack?
         "this catchup answers from the seed pack shipped with hive-mcp. "
         "this catchup has no memory content; the shipped seed pack was not on the classpath either. ")
       "Fix: " fix))

(defn fallback-section
  "Pure: the `seed-pack` block data for DECISION and GUIDANCE (what
   pack/guidance answered, or nil). The first skill is given in full; the
   others by name, primer line and path."
  [decision guidance]
  (let [skills (first-skill-first (:skills guidance))
        lead   (first skills)]
    (cond-> {:_block   block-name
             :fallback true
             :reason   (name (:reason decision))
             :why      (:why decision)
             :fix      (:fix decision)
             :note     (said-plainly decision (boolean (seq skills)))}
      (seq skills)
      (assoc :source       (some-> (:source guidance) name)
             :pack-version (:pack/version guidance)
             :read-first   (cond-> {:name (:skill/name lead)
                                    :path (:skill/path lead)}
                             (not (:compact? decision)) (assoc :body (:skill/body lead)))
             :skills       (mapv (fn [{:skill/keys [name primer description path]}]
                                   {:name name :primer (or primer description) :path path})
                                 skills)
             :hint         (str "Each skill is a file on the hive-mcp classpath (path above). "
                                "After " fix-seed " the same skills are memory entries: "
                                "memory command=\"search\" query=\"<topic>\" finds them.")))))

(m/=> fallback-section [:=> [:cat Decision [:maybe :map]] [:map [:_block :string] [:reason :string]]])

(defn header-fallback
  "Pure: the header's :fallback key for DECISION."
  [decision]
  {:block block-name :reason (name (:reason decision)) :why (:why decision) :fix (:fix decision)})

;;; ------------------------------------------------------------- the answer

(defn- block-of [{:keys [text]}]
  (try (json/read-str text :key-fn keyword) (catch Exception _ nil)))

(defn with-fallback
  "RESPONSE (catchup's vector of text blocks) with the fallback said: the
   header carries :fallback and the `seed-pack` block follows it. RESPONSE is
   returned unchanged when DECISION is nil."
  [response decision guidance]
  (if (or (nil? decision) (not (sequential? response)) (empty? response))
    response
    (let [[head & more] response
          header        (block-of head)
          section       {:type "text"
                         :text (json/write-str (fallback-section decision guidance))}]
      (cond
        (not= "header" (:_block header))
        (into [section] response)

        ;; Memory still answers sessions, wraps or decisions: the fallback is
        ;; said in the header alone, with the skill list, and every block
        ;; keeps its place.
        (:compact? decision)
        (into [{:type "text"
                :text (json/write-str
                       (assoc header :fallback
                              (assoc (header-fallback decision)
                                     :note    (:note (fallback-section decision guidance))
                                     :skills  (mapv :name (:skills (fallback-section decision guidance))))))}]
              more)

        :else
        (into [{:type "text"
                :text (json/write-str (assoc header :fallback (header-fallback decision)))}
               section]
              more)))))

(m/=> with-fallback [:=> [:cat :any [:maybe Decision] [:maybe :map]] :any])

(defn not-configured
  "ERROR-RESPONSE (catchup's store-not-configured error) with the shipped
   seed pack and the fix folded into its JSON, so a server with no store
   still teaches. The error, :success false and :isError stay as they were."
  [error-response]
  (let [decision {:reason :store-not-configured
                  :why    "no memory store is registered in this hive-mcp"
                  :fix    fix-configure-store}
        body     (try (json/read-str (:text error-response) :key-fn keyword)
                      (catch Exception _ nil))]
    (if-not (map? body)
      error-response
      (assoc error-response :text
             (json/write-str
              (assoc body :fallback (fallback-section decision (load-guidance (:reason decision)))))))))

(m/=> not-configured [:=> [:cat [:map [:text :string]]] [:map [:text :string]]])

(defn fallback-for
  "The [decision guidance] pair for catchup's BUNDLE and BUCKETS, decision nil
   when the store answered with knowledge (and then the pack is never read)."
  [bundle buckets]
  (let [decision (decide bundle buckets probe-store)]
    [decision (when decision (load-guidance (:reason decision)))]))

(m/=> header-fallback [:=> [:cat Decision] [:map [:block :string] [:reason :string] [:why :string] [:fix :string]]])

(m/=> load-guidance [:=> [:cat Reason] [:maybe :map]])

(m/=> fallback-for [:=> [:cat [:maybe :map] [:maybe :map]] [:tuple [:maybe Decision] [:maybe :map]]])
