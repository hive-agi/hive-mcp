(ns hive-mcp.memory.seed.pack
  "The hive seed pack: hive's operating knowledge shipped as skill files.

   The pack is classpath resources: `resources/hive-mcp/seed-pack.edn` (the
   index) and one `hive-mcp/skills/<name>/SKILL.md` per skill, in the Agent
   Skills format (agentskills.io/specification; YAML front matter + markdown
   body), the same format as the generated `hive` skill
   (hive-mcp.config.skill). The front matter holds only the spec's fields
   (hive-mcp.memory.seed.spec checks them); the primer line rides in the
   spec's string metadata map as `metadata.hive-primer`, and the structured
   memory block (:skill/memory) lives in the index, the pack's sidecar. The
   resources are the whole contract: the ling primer's skill-pack source
   reads them without depending on this namespace, and requiring-resolves
   `load-pack` when it is on the classpath, so the :skill/* keys below are a
   published shape.

   Pure apart from reading resources. `hive-mcp.memory.seed` imports the pack
   into memory + KG; `guidance` here answers memory first and falls back to
   the shipped files when memory is not live."
  (:require [clj-yaml.core :as yaml]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-spi.crypto.hash :as hash]
            [malli.core :as m]
            [hive-mcp.memory.seed.spec :as spec]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def index-resource
  "Classpath path of the pack index."
  "hive-mcp/seed-pack.edn")

(def max-primer-chars
  "Longest `metadata.hive-primer` line a skill may carry (the ling primer budget)."
  160)

(def Skill
  "One skill of the pack, as `load-pack` answers it."
  [:map
   [:skill/name :string]
   [:skill/path :string]
   [:skill/description :string]
   [:skill/primer [:maybe :string]]
   [:skill/body :string]
   [:skill/content-hash :string]
   [:skill/memory
    [:map
     [:id :string]
     [:type :string]
     [:tags [:vector :string]]
     [:maps-to [:vector :string]]]]])

(def Pack
  "The loaded pack."
  [:map
   [:pack/version :string]
   [:pack/project-id :string]
   [:pack/hub [:map [:id :string] [:title :string] [:maps-to [:vector :string]]]]
   [:pack/skills [:vector Skill]]])

;;; ------------------------------------------------------------------ parse

(def ^:private front-matter-re #"(?s)\A---\s*\n(.*?)\n---\s*\n?(.*)\z")

(defn split-front-matter
  "Pure: {:front-matter map :body string} of a SKILL.md TEXT. Text with no
   front matter answers an empty map and the whole text as body. Malformed
   YAML throws: a shipped skill that does not parse is a build error."
  [text]
  (if-let [[_ yml body] (re-matches front-matter-re text)]
    {:front-matter (into {} (yaml/parse-string yml))
     :body (str/trim body)}
    {:front-matter {} :body (str/trim text)}))

(m/=> split-front-matter [:=> [:cat :string] [:map [:front-matter :map] [:body :string]]])

(defn content-hash
  "Pure: sha256 hex of S, the hash the seed compares entries by."
  [s]
  (hash/sha256 (str s)))

(m/=> content-hash [:=> [:cat [:maybe :string]] :string])

(defn- strings [xs] (mapv str (or xs [])))

(defn parse-skill
  "Pure: the Skill map of index entry ENTRY ({:skill/name :skill/path
   :skill/memory {:id :type :tags :maps-to}}) whose file text is TEXT.

   The SKILL.md front matter is Agent Skills spec only (see
   hive-mcp.memory.seed.spec): name, description, and the primer line under
   the string metadata key `hive-primer`. The structured memory block lives
   in the index entry, the pack's sidecar. Throws when the file breaks the
   spec, names another skill, carries a primer over `max-primer-chars`, or
   when the index entry has no :skill/memory :id."
  [{:skill/keys [name path memory]} text]
  (let [{fm :front-matter body :body} (split-front-matter text)
        primer   (some-> (get-in fm [:metadata :hive-primer]) str str/trim not-empty)
        dir-name (some-> path (str/split #"/") butlast last)
        skill    {:skill/name         name
                  :skill/path         path
                  :skill/description  (str (:description fm))
                  :skill/primer       primer
                  :skill/body         body
                  :skill/content-hash (content-hash body)
                  :skill/memory       {:id      (str (:id memory))
                                       :type    (str (or (:type memory) "convention"))
                                       :tags    (strings (:tags memory))
                                       :maps-to (strings (:maps-to memory))}}
        problems (cond-> (spec/text-problems text dir-name)
                   (not= name (some-> (:name fm) str)) (conj (str "front matter name " (pr-str (:name fm)) " is not " name))
                   (str/blank? (:id memory))           (conj "no :skill/memory :id in the pack index")
                   (and primer (> (count primer) max-primer-chars))
                   (conj (str "primer is " (count primer) " chars, over " max-primer-chars)))]
    (when (seq problems)
      (throw (ex-info (str "seed pack skill " name " is malformed: " (str/join "; " problems))
                      {:skill name :path path :problems problems})))
    skill))

(m/=> parse-skill [:=> [:cat [:map [:skill/name :string] [:skill/path :string]] :string] Skill])

;;; ------------------------------------------------------------------- load

(defn- read-resource [path]
  (some-> (io/resource path) slurp))

(defn load-pack
  "The seed pack read from the classpath (INDEX defaults to `index-resource`).
   Throws when the index or a listed skill file is missing."
  ([] (load-pack index-resource))
  ([index]
   (let [text (or (read-resource index)
                  (throw (ex-info (str "seed pack index not on the classpath: " index) {:index index})))
         idx  (edn/read-string text)]
     {:pack/version    (str (:pack/version idx))
      :pack/project-id (str (:pack/project-id idx))
      :pack/hub        (-> (:pack/hub idx)
                           (update :id str)
                           (update :title str)
                           (update :maps-to strings))
      :pack/skills     (mapv (fn [{:skill/keys [path] :as e}]
                               (parse-skill e (or (read-resource path)
                                                  (throw (ex-info (str "seed pack skill not on the classpath: " path)
                                                                  {:index index :path path})))))
                             (:pack/skills idx))})))

(m/=> load-pack [:function [:=> [:cat] Pack] [:=> [:cat :string] Pack]])

(defn skill-by-name
  "Pure: the skill of PACK named NAME, or nil."
  [pack name]
  (some #(when (= name (:skill/name %)) %) (:pack/skills pack)))

(m/=> skill-by-name [:=> [:cat Pack :string] [:maybe Skill]])

;;; ----------------------------------------------------------------- render

(defn primer-text
  "Pure: one markdown block naming each skill of SKILLS with its primer line
   (else its description), for a fixed-size primer section. OPTS :max-chars
   cuts the block at a line boundary."
  ([skills] (primer-text skills {}))
  ([skills {:keys [max-chars]}]
   (let [lines (map (fn [{:skill/keys [name primer description]}]
                      (str "- " name ": " (or primer description)))
                    skills)
         fits  (if max-chars
                 (reduce (fn [acc l]
                           (let [n (+ (count (str/join "\n" acc)) (count l) 1)]
                             (if (<= n max-chars) (conj acc l) (reduced acc))))
                         [] lines)
                 lines)]
     (str/join "\n" fits))))

(m/=> primer-text [:function
                   [:=> [:cat [:sequential :map]] :string]
                   [:=> [:cat [:sequential :map] [:map [:max-chars {:optional true} [:maybe pos-int?]]]] :string]])

;;; --------------------------------------------------------------- guidance

(defn- memory-skills
  "The pack's skills with each body replaced by the live memory entry's
   content, or nil when READ-ENTRY throws or answers no entry for any skill."
  [pack read-entry]
  (try
    (let [skills (mapv (fn [s]
                         (when-let [e (read-entry (get-in s [:skill/memory :id]))]
                           (when (string? (:content e))
                             (assoc s :skill/body (:content e)))))
                       (:pack/skills pack))]
      (when (every? some? skills) skills))
    (catch Exception _ nil)))

(defn guidance
  "Hive's operating guidance, memory first: when READ-ENTRY (id -> entry or
   nil; it may throw when the store is down) answers every seeded skill
   entry, the skills carry the memory text (an operator's edits included)
   and :source is :memory. Otherwise, a store that is empty, partial,
   unreachable or absent, the shipped skill files answer with :source
   :skill-pack. Never empty."
  ([read-entry] (guidance (load-pack) read-entry))
  ([pack read-entry]
   (if-let [skills (when read-entry (memory-skills pack read-entry))]
     {:source :memory :pack/version (:pack/version pack) :skills skills}
     {:source :skill-pack :pack/version (:pack/version pack) :skills (:pack/skills pack)})))

(m/=> guidance [:function
                [:=> [:cat [:maybe ifn?]] [:map [:source [:enum :memory :skill-pack]] [:skills [:vector Skill]]]]
                [:=> [:cat Pack [:maybe ifn?]] [:map [:source [:enum :memory :skill-pack]] [:skills [:vector Skill]]]]])
