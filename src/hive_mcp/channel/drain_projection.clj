(ns hive-mcp.channel.drain-projection
  "Projection policy for the memory piggyback drain: what a buffered entry
   looks like ON THE WIRE.

   `:full` sends every entry's content, which is the historical behaviour.
   `:index` sends floor-lane entries untouched and replaces every pool entry
   with an id, title and tags row that the caller PULLS on demand.

   The asymmetry is structural, not a tuning choice. A floor entry is an axiom:
   inviolable, quoted word for word, so it is never projected. Everything else
   is a pointer until the caller decides it is relevant, which is the whole
   point: ranking reorders a push, it never reduces one, so a session pays for
   every buffered entry eventually no matter how well it is ranked. Projection
   is the only lever that changes the total.

   Pure, deterministic, no IO. The floor test goes through
   `hive-mcp.channel.drain-rank/lane`, so `floor-types` and `:pins` stay the
   single definition of what must never be summarised.

   In ARC's vocabulary (arXiv 2607.25066), the system KEEPS and DISPLAYS
   different things. The append-only memory store KEEPS every entry whole; this
   namespace decides only what the drain DISPLAYS, and a displayed pointer is a
   citation the caller recalls on demand. ARC reports that citation stubs carry
   a fixed overhead that dominates under very tight budgets. Here that failure
   mode is closed per entry: `project-entry` displays whichever of pointer and
   entry is smaller, so projection never grows the payload however short the
   entries are. The regression lives in
   `hive-mcp.channel.drain-projection-arc-test`."
  (:require [clojure.string :as str]
            [hive-mcp.channel.drain-rank :as rank]
            [malli.core :as m]
            [hive-spi.projection.ports :as floor]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:const default-policy
  "Policy applied when config names none."
  :index)

(def policies
  "The closed set of wire policies."
  #{:full :index})

(def ^:const title-chars
  "Chars of the title line kept in an index row. Enough to decide relevance,
   not enough to substitute for reading the entry."
  100)

(def ^:const index-tags
  "Tags kept in an index row."
  5)

(def BufferedEntry
  "A buffered memory entry as the drain sees it; open beyond these keys."
  [:map
   [:id {:optional true} :any]
   [:T {:optional true} :any]
   [:C {:optional true} :any]
   [:tags {:optional true} [:maybe [:sequential :any]]]
   [:ref {:optional true} :any]])

(def IndexRow
  "A pull row: the entry's id, type, title and first tags, marked :ref."
  [:map
   [:id :any]
   [:T :any]
   [:C :string]
   [:ref [:= true]]
   [:tags {:optional true} [:vector :any]]])

(def ProjectionOpts
  "The policy, floor pins and floor policy one projection uses."
  [:maybe [:map
           [:policy {:optional true} [:maybe :keyword]]
           [:pins {:optional true} [:maybe [:set :any]]]
           [:axiom-policy {:optional true} [:maybe :keyword]]]])

(defn title-of
  "The first non-blank line of CONTENT, stripped of markdown heading marks and
   truncated to `title-chars`.

   The first line of a hive entry is written as its claim, so it is the
   cheapest sufficient relevance signal."
  [content]
  (let [line (->> (str/split-lines (str content))
                  (map str/trim)
                  (remove str/blank?)
                  first)
        line (-> (str line)
                 (str/replace #"^#+\s*" "")
                 str/trim)]
    (if (> (count line) title-chars)
      (str (subs line 0 title-chars) "...")
      line)))

(m/=> title-of [:=> [:cat :any] :string])

(defn index-entry
  "ENTRY reduced to a pull row: id, type, title and a few tags.

   `:ref` marks the row as a pointer so a reader never mistakes a title for the
   entry. The title rides on `:C` deliberately: the ranker scores that key, so
   an indexed entry stays rankable without the ranker knowing about projection."
  [entry]
  (cond-> {:id (:id entry)
           :T (:T entry)
           :C (title-of (:C entry))
           :ref true}
    (seq (:tags entry)) (assoc :tags (vec (take index-tags (:tags entry))))))

(m/=> index-entry [:=> [:cat BufferedEntry] IndexRow])

(def axiom-policies
  "The closed set of floor-lane policies. `:compact` withholds rationale and
   guard source; `:full` sends the entry whole."
  #{:full :compact})

(def ^:const default-axiom-policy
  "Policy applied to the floor lane when config names none."
  :compact)

(defn resolve-axiom-policy
  "Floor-lane policy for this drain, read from
   `:services.catchup.axiom-policy` at request time.

   Deliberately SEPARATE from the pool policy. The two carry different risk:
   an over-eager pool policy costs a pull, an over-eager floor policy could
   withhold something binding. Separate knobs mean the floor can be restored to
   `:full` without giving up the pool saving, which is the rollback anyone
   would actually want under suspicion."
  ([] (resolve-axiom-policy nil))
  ([override]
   (let [cfg-val (try
                   (when-let [f (requiring-resolve 'hive-mcp.config.core/get-in-config)]
                     (f [:services :catchup :axiom-policy]))
                   (catch Throwable _ nil))
         raw (or override cfg-val default-axiom-policy)
         kw (if (keyword? raw)
              raw
              (keyword (str/replace (str/trim (str raw)) #"^:" "")))]
     (if (contains? axiom-policies kw) kw default-axiom-policy))))

;; Never throws: an unknown or unreadable policy falls back to the default.
(m/=> resolve-axiom-policy
      [:function
       [:=> [:cat] (into [:enum] (sort axiom-policies))]
       [:=> [:cat :any] (into [:enum] (sort axiom-policies))]])

(defn project-entry
  "ENTRY as POLICY sends it, given the lane it falls in.

   The two lanes are treated differently on purpose, and the difference is the
   whole design:

   - a POOL entry may become a POINTER, losing its body entirely, because the
     caller can pull it back on demand;
   - a FLOOR entry may NEVER become a pointer. Under `:compact` it goes through
     the floor projection installed in `hive-spi.projection.ports` (hive-prompt
     provides one), which may withhold rationale and guard source while leaving
     every normative line byte-identical. Core names the port, never the
     implementation: with no projection installed the floor entry is sent
     WHOLE, so an absent addon costs savings, never binding text.

   A pool entry is projected only when the pointer is actually SMALLER than the
   entry. A very short entry costs more as a pointer than as itself, because
   `:ref true` outweighs the body it replaces, and sending a pointer that costs
   more than the content defeats the purpose and forces a pull for nothing.
   Checking is cheaper than reasoning about where the crossover sits."
  [entry {:keys [policy pins axiom-policy]
          :or {policy default-policy}}]
  (let [floor? (= :floor (rank/lane entry (or pins #{})))
        axiom-policy (or axiom-policy (resolve-axiom-policy))]
    (cond
      floor?
      (if (= :compact axiom-policy) (floor/project-or-identity entry) entry)

      (or (not= :index policy) (:ref entry))
      entry

      :else
      (let [row (index-entry entry)]
        (if (< (count (pr-str row)) (count (pr-str entry)))
          row
          entry)))))

(m/=> project-entry [:=> [:cat BufferedEntry ProjectionOpts] :map])

(defn project
  "ENTRIES as POLICY sends them.

   Idempotent: a row already carrying `:ref` is passed through, so projecting a
   buffer that was written back projected changes nothing."
  [entries opts]
  (mapv #(project-entry % opts) entries))

(m/=> project [:=> [:cat [:maybe [:sequential BufferedEntry]] ProjectionOpts] [:vector :map]])

(defn resolve-policy
  "Wire policy for this drain, by the house precedence
   caller-override > config file > default.

   Read at request time on purpose: the coordinator JVM is long lived, so a
   knob that is only read at startup cannot be changed without a restart. See
   memory 20260915185914-3f97bc23.

   Never throws: an unreadable config or an unknown name falls back to
   `default-policy`, because a drain must not fail over a preference."
  ([] (resolve-policy nil))
  ([override]
   (let [cfg-val (try
                   (when-let [f (requiring-resolve 'hive-mcp.config.core/get-in-config)]
                     (f [:services :catchup :drain-policy]))
                   (catch Throwable _ nil))
         raw (or override cfg-val default-policy)
         kw (if (keyword? raw)
              raw
              (keyword (str/replace (str/trim (str raw)) #"^:" "")))]
     (if (contains? policies kw) kw default-policy))))

;; Never throws: an unknown or unreadable policy falls back to the default.
(m/=> resolve-policy
      [:function
       [:=> [:cat] (into [:enum] (sort policies))]
       [:=> [:cat :any] (into [:enum] (sort policies))]])

(defn pull-hint
  "One line telling the caller how to turn index rows back into entries.

   Returned only when the batch actually contains index rows, so a :full drain
   carries no instruction it cannot act on."
  [batch]
  (when (some :ref batch)
    (str "Rows with :ref are POINTERS, not content. Pull one with "
         "`memory get :id <id>`, several with `memory batch-get :ids [...]`, "
         "or follow its edges with `memory kg traverse :start_node <id>`. "
         "Pull what the current task needs; ignore the rest.")))

(m/=> pull-hint [:=> [:cat [:maybe [:sequential [:maybe :map]]]] [:maybe :string]])
