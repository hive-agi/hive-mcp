(ns hive-mcp.memory.seed
  "`memory seed`: import the shipped seed pack (hive-mcp.memory.seed.pack)
   into memory + KG, idempotently.

   One entry per skill under its fixed id (front matter memory.id), one hub
   entry (the pack's :pack/hub) listing them, and KG edges: each skill
   entry refines the hub, and the hub and each skill `relates` (predicate
   maps-to) to the operator entries named in maps-to that exist in this
   store. Missing targets are reported, not created.

   Idempotence and operator edits. Every seeded entry carries the tag
   `seed-hash:<sha256>` of the text the seed wrote, and `seed-version:<v>`.
   On a later run, per entry:
     absent                                    -> :created
     stored text hashes to its seed-hash tag:
       and equals the shipped text             -> :unchanged
       and differs from the shipped text       -> :updated (a newer pack)
     stored text no longer hashes to seed-hash -> :diverged, never written:
                                                  the operator edited it
   So a second run on the same pack writes nothing, and an edited entry keeps
   the operator's text.

   Works against any IMemoryStore (Milvus, qdrant, the local datalevin store,
   the in-memory stub): it only uses get-entry, add-entry! and update-entry!.
   The KG is optional: when it is down the entries still land and the report
   says :kg :unavailable."
  (:require [clojure.string :as str]
            [hive-mcp.memory.seed.pack :as pack]
            [hive-spi.memory.ports :as ports]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def seed-tag "Tag every seeded entry carries." "seed-pack")
(def hash-tag-prefix "seed-hash:")
(def version-tag-prefix "seed-version:")

;;; ------------------------------------------------------------- planning

(defn hub-content
  "Pure: the markdown of PACK's hub entry, one line per skill with its id."
  [pack]
  (let [{:keys [title maps-to]} (:pack/hub pack)]
    (str "# " title "\n\n"
         "Shipped with hive-mcp (seed pack v" (:pack/version pack) "), imported by `memory seed`. "
         "Start here; each line names one entry. Expand with `kg traverse start_node=<id> max_depth=2`.\n\n"
         (str/join "\n" (for [{:skill/keys [name description memory]} (:pack/skills pack)]
                          (str "- " name ": " (:id memory) " - " description)))
         (when (seq maps-to)
           (str "\n\nOperator hubs this mirrors: " (str/join ", " maps-to) "."))
         "\n\nEdit any entry freely: a re-seed keeps your text and reports it as diverged.")))

(m/=> hub-content [:=> [:cat pack/Pack] :string])

(def Desired
  "One entry the seed wants in the store."
  [:map
   [:id :string] [:type :string] [:content :string] [:tags [:vector :string]]
   [:project-id :string] [:maps-to [:vector :string]] [:hub? :boolean]])

(defn desired-entries
  "Pure: the hub then one entry per skill, as the seed would write them."
  [pack]
  (let [v     (:pack/version pack)
        pid   (:pack/project-id pack)
        tags  (fn [extra content]
                (vec (distinct (concat [seed-tag "scope:global" (str version-tag-prefix v)
                                        (str hash-tag-prefix (pack/content-hash content))]
                                       extra))))
        hub   (:pack/hub pack)
        hubc  (hub-content pack)]
    (into [{:id (:id hub) :type "knowledge" :content hubc :project-id pid
            :tags (tags ["memory-map" "hub"] hubc) :maps-to (:maps-to hub) :hub? true}]
          (for [{:skill/keys [name body memory]} (:pack/skills pack)]
            {:id (:id memory) :type (:type memory) :content body :project-id pid
             :tags (tags (into [(str "skill:" name)] (:tags memory)) body)
             :maps-to (:maps-to memory) :hub? false}))))

(m/=> desired-entries [:=> [:cat pack/Pack] [:vector Desired]])

(defn- seed-hash-of [entry]
  (some #(when (str/starts-with? % hash-tag-prefix) (subs % (count hash-tag-prefix)))
        (map str (:tags entry))))

(defn classify
  "Pure: what the seed does with DESIRED given EXISTING (the stored entry or
   nil): :create, :unchanged, :update or :diverged. An existing entry with no
   seed-hash tag was not written by the seed (an operator entry under the same
   id) and counts as diverged."
  [desired existing]
  (cond
    (nil? existing) :create
    :else
    (let [stored-text (str (:content existing))
          seeded-hash (seed-hash-of existing)
          stored-hash (pack/content-hash stored-text)]
      (cond
        (or (nil? seeded-hash) (not= stored-hash seeded-hash)) :diverged
        (= stored-text (:content desired))                     :unchanged
        :else                                                  :update))))

(m/=> classify [:=> [:cat Desired [:maybe :map]] [:enum :create :unchanged :update :diverged]])

;;; ------------------------------------------------------------- KG port

(def KgPort
  "How the seed reads and writes KG edges. :find-edge (from to relation) ->
   edge or nil; :add-edge! (edge-spec) -> edge id."
  [:map [:find-edge ifn?] [:add-edge! ifn?]])

(defn default-kg
  "The KG port over hive-mcp.knowledge-graph.edges, or nil when the KG
   namespaces are not loadable."
  []
  (try
    (let [find-edge (requiring-resolve 'hive-mcp.knowledge-graph.edges/find-edge)
          add-edge! (requiring-resolve 'hive-mcp.knowledge-graph.edges/add-edge!)]
      {:find-edge (fn [from to rel] (find-edge from to rel))
       :add-edge! (fn [spec] (add-edge! spec))})
    (catch Exception _ nil)))

(m/=> default-kg [:=> [:cat] [:maybe KgPort]])

(defn desired-edges
  "Pure: the edges DESIRED entries want, given EXISTS? (id -> boolean) for the
   maps-to targets. Answers {:edges [spec ...] :missing-targets [id ...]}."
  [hub-id desired exists?]
  (let [targets (distinct (mapcat :maps-to desired))
        present (set (filter exists? targets))]
    {:edges (vec (concat
                  (for [d desired :when (not (:hub? d))]
                    {:from (:id d) :to hub-id :relation :refines})
                  (for [d desired, t (:maps-to d) :when (present t)]
                    {:from (:id d) :to t :relation :relates :predicate "maps-to"})))
     :missing-targets (vec (sort (remove present targets)))}))

(m/=> desired-edges [:=> [:cat :string [:vector Desired] ifn?]
                     [:map [:edges [:vector :map]] [:missing-targets [:vector :string]]]])

(defn- seed-edges! [kg edges dry-run?]
  (if-not kg
    {:kg :unavailable}
    (try
      (reduce (fn [acc {:keys [from to relation] :as spec}]
                (if ((:find-edge kg) from to relation)
                  (update acc :existing inc)
                  (do (when-not dry-run?
                        ((:add-edge! kg) (assoc spec :scope "global" :created-by "memory-seed"
                                                :source-type :automated)))
                      (update acc :created inc))))
              {:kg :ok :created 0 :existing 0}
              edges)
      (catch Exception e
        {:kg :unavailable :error (.getMessage e)}))))

;;; ------------------------------------------------------------------ seed

(def Report
  "What `seed!` answers."
  [:map
   [:pack/version :string]
   [:dry-run? :boolean]
   [:created [:vector :string]]
   [:updated [:vector :string]]
   [:unchanged [:vector :string]]
   [:diverged [:vector [:map [:id :string] [:reason :string]]]]
   [:edges :map]
   [:missing-targets [:vector :string]]])

(defn- ->entry [{:keys [id type content tags project-id]}]
  {:id id :type type :content content :tags tags :project-id project-id
   :duration "permanent" :content-hash (pack/content-hash content)})

(defn- seed-stamp? [tag]
  (or (str/starts-with? tag hash-tag-prefix) (str/starts-with? tag version-tag-prefix)))

(defn merged-tags
  "Pure: the tags a re-seed writes over EXISTING-TAGS: the shipped DESIRED-TAGS
   first, then every tag already on the entry (an operator's included) except
   the old seed-hash/seed-version stamps, which the new ones replace."
  [desired-tags existing-tags]
  (vec (distinct (concat desired-tags (remove seed-stamp? (map str existing-tags))))))

(m/=> merged-tags [:=> [:cat [:sequential :string] [:maybe [:sequential :any]]] [:vector :string]])

;;; ------------------------------------------------------- store failures

(defn store-failure
  "An ex-info naming the memory store failure behind CAUSE, raised while the
   seed ran OP on ID. Its data carries :seed/store-failure true, :op, :id and
   :cause (the store's own message), so the verb answers the store, not a
   generic failure."
  [op id ^Throwable cause]
  (ex-info (str "the memory store failed on " (name op) " " id ": "
                (or (ex-message cause) (.getName (class cause))))
           {:seed/store-failure true :op op :id id
            :cause (or (ex-message cause) (.getName (class cause)))}
           cause))

(m/=> store-failure [:=> [:cat :keyword :string :any] :any])

(defmacro ^:private on-store
  "BODY, a store call for OP on ID; a throw becomes `store-failure`."
  [op id & body]
  `(try ~@body
        (catch Exception e# (throw (store-failure ~op ~id e#)))))

(defn- diverged-reason [existing]
  (if (seed-hash-of existing)
    "edited since it was seeded; your text is kept"
    "an entry not written by the seed holds this id; it is kept"))

(defn seed!
  "Import PACK into STORE (an IMemoryStore) and the KG port KG (nil: no KG).
   OPTS :dry-run? plans and reports without writing. Idempotent; never
   overwrites an operator-edited entry (see the namespace doc). Answers a
   Report."
  ([store] (seed! store (pack/load-pack) (default-kg) {}))
  ([store pack kg {:keys [dry-run?]}]
   (let [desired (desired-entries pack)
         rows    (mapv (fn [{:keys [id] :as d}]
                         (let [existing (on-store :get-entry id (ports/get-entry store id))
                               action   (classify d existing)]
                           (when-not dry-run?
                             (case action
                               :create (on-store :add-entry! id (ports/add-entry! store (->entry d)))
                               :update (on-store :update-entry! id
                                                 (ports/update-entry! store id
                                                                      (-> (->entry d)
                                                                          (update :tags merged-tags (:tags existing))
                                                                          (select-keys [:content :tags :content-hash :type]))))
                               nil))
                           {:id id :action action :existing existing}))
                       desired)
         ids-of  (fn [a] (vec (keep #(when (= a (:action %)) (:id %)) rows)))
         exists? (fn [id] (try (some? (ports/get-entry store id)) (catch Exception _ false)))
         {:keys [edges missing-targets]} (desired-edges (get-in pack [:pack/hub :id]) desired exists?)]
     {:pack/version    (:pack/version pack)
      :dry-run?        (boolean dry-run?)
      :created         (ids-of :create)
      :updated         (ids-of :update)
      :unchanged       (ids-of :unchanged)
      :diverged        (vec (for [r rows :when (= :diverged (:action r))]
                              {:id (:id r) :reason (diverged-reason (:existing r))}))
      :edges           (seed-edges! kg edges dry-run?)
      :missing-targets missing-targets})))

(m/=> seed! [:function
             [:=> [:cat :any] Report]
             [:=> [:cat :any pack/Pack [:maybe KgPort] [:maybe [:map [:dry-run? {:optional true} [:maybe :boolean]]]]] Report]])

;;; ----------------------------------------------------------- seed state

(def fix-command
  "The one command that brings memory in line with the shipped pack."
  "memory seed")

(def SeedState
  "What `seed-state` answers: how the store stands against the shipped pack.
     :seeded      every seeded entry holds what the pack ships (entries the
                  operator edited count as seeded: a re-seed keeps them)
     :not-seeded  no seeded entry is in the store
     :diverged    some entries are missing or hold an older pack's text
     :store-down  the store threw while it was read"
  [:map
   [:state [:enum :seeded :not-seeded :diverged :store-down]]
   [:pack/version :string]
   [:stored-versions {:optional true} [:vector :string]]
   [:missing {:optional true} [:vector :string]]
   [:outdated {:optional true} [:vector :string]]
   [:edited {:optional true} [:vector :string]]
   [:error {:optional true} :string]
   [:fix {:optional true} :string]])

(defn- version-of [entry]
  (some #(when (str/starts-with? % version-tag-prefix) (subs % (count version-tag-prefix)))
        (map str (:tags entry))))

(defn seed-state
  "Read-only: how STORE (an IMemoryStore) stands against PACK. Reads one
   entry per seeded id and writes nothing. A store that throws answers
   :store-down with the store's message; it never throws. Every state but
   :seeded carries :fix, the command that repairs it."
  [store pack]
  (try
    (let [desired  (desired-entries pack)
          rows     (mapv (fn [d] (let [e (ports/get-entry store (:id d))]
                                   {:id (:id d) :entry e :action (classify d e)}))
                         desired)
          ids      (fn [a] (vec (keep #(when (= a (:action %)) (:id %)) rows)))
          missing  (ids :create)
          outdated (ids :update)
          edited   (ids :diverged)
          versions (vec (sort (distinct (keep (comp version-of :entry) rows))))
          state    (cond
                     (= (count missing) (count rows)) :not-seeded
                     (or (seq missing) (seq outdated)) :diverged
                     :else :seeded)]
      (cond-> {:state state :pack/version (:pack/version pack)
               :stored-versions versions :missing missing :outdated outdated :edited edited}
        (not= :seeded state) (assoc :fix fix-command)))
    (catch Exception e
      {:state :store-down :pack/version (:pack/version pack)
       :error (or (ex-message e) (.getName (class e)))
       :fix (str "start the memory store, then run `" fix-command "`")})))

(m/=> seed-state [:=> [:cat :any pack/Pack] SeedState])
