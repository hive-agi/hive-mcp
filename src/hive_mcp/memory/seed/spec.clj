(ns hive-mcp.memory.seed.spec
  "The Agent Skills specification (agentskills.io/specification), as a
   validator the tests run over every skill hive ships.

   Ported from the reference checks in github.com/agentskills/agentskills
   (skills-ref/src/skills_ref/validator.py and parser.py): a skill is a
   directory holding a SKILL.md, YAML front matter then markdown. The front
   matter may carry ONLY these fields:

     name           required, 1-64 chars, lowercase letters, digits and
                    hyphens, no leading, trailing or consecutive hyphen, and
                    equal to the directory name
     description    required, 1-1024 chars: what the skill does AND when to
                    use it
     license        optional, a license name or a bundled license file
     compatibility  optional, 1-500 chars, environment requirements
     metadata       optional, a map from string keys to string values
     allowed-tools  optional, space-separated string (experimental)

   Plus the spec's progressive-disclosure advice the pack keeps to: the body
   stays under 500 lines (long material goes to references/).

   Anything else a pack wants to say goes in its own sidecar index
   (hive-mcp/seed-pack.edn), NOT in the front matter: Claude Code, Codex,
   Cursor, Gemini CLI and `npx skills` read this file, and drop or reject
   keys the spec does not name.

   Pure apart from `skill-dirs` and `validate-dir`, which read the disk."
  (:require [clj-yaml.core :as yaml]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def allowed-fields
  "The only front-matter fields the Agent Skills spec defines."
  #{"name" "description" "license" "compatibility" "metadata" "allowed-tools"})

(def sorted-allowed
  "`allowed-fields` as one sorted, comma-separated string, for the error text."
  (str/join ", " (sort allowed-fields)))

(def max-name-length 64)
(def max-description-length 1024)
(def max-compatibility-length 500)
(def max-body-lines
  "Spec advice, enforced here as a rule: keep the SKILL.md body under 500
   lines and move reference material to references/."
  500)

(def Problems
  "A vector of human-readable problems; empty means valid."
  [:vector :string])

;;; ------------------------------------------------------------------ parse

(def ^:private front-matter-re #"(?s)\A---[ \t]*\r?\n(.*?)\r?\n---[ \t]*(?:\r?\n(.*))?\z")

(defn split-front-matter
  "Pure: {:front-matter map :body string :problems [..]} of a SKILL.md TEXT.
   A file that does not open with a closed YAML block answers the problems
   instead of a map; unparseable YAML or a non-mapping front matter is
   reported, never thrown (the reference parser raises ParseError; here it
   is one more problem a test lists)."
  [text]
  (let [text (str text)]
    (cond
      (not (str/starts-with? text "---"))
      {:front-matter {} :body (str/trim text)
       :problems ["SKILL.md must start with YAML frontmatter (---)"]}

      :else
      (if-let [[_ yml body] (re-matches front-matter-re text)]
        (let [parsed (try (yaml/parse-string yml :keywords false)
                          (catch Exception e {::error (ex-message e)}))]
          (cond
            (and (map? parsed) (contains? parsed ::error))
            {:front-matter {} :body (str/trim (or body ""))
             :problems [(str "Invalid YAML in frontmatter: " (::error parsed))]}

            (not (map? parsed))
            {:front-matter {} :body (str/trim (or body ""))
             :problems ["SKILL.md frontmatter must be a YAML mapping"]}

            :else
            {:front-matter (into {} (map (fn [[k v]] [(if (keyword? k) (name k) (str k)) v])) parsed)
             :body (str/trim (or body ""))
             :problems []}))
        {:front-matter {} :body (str/trim text)
         :problems ["SKILL.md frontmatter not properly closed with ---"]}))))

(m/=> split-front-matter
      [:=> [:cat :any] [:map [:front-matter :map] [:body :string] [:problems Problems]]])

;;; ------------------------------------------------------------- field rules

(defn- nfkc
  "S in Unicode NFKC form, as the reference validator compares names."
  [^String s]
  (java.text.Normalizer/normalize s java.text.Normalizer$Form/NFKC))

(defn- name-chars-valid?
  "True when every character of NAME is a lowercase letter, a digit or a hyphen."
  [name]
  (every? #(or (Character/isLetterOrDigit ^char %) (= \- %)) name))

(defn name-problems
  "Pure: what NAME (and, when given, the directory it sits in) breaks of the
   spec's name rules (validator.py `_validate_name`)."
  [name dir-name]
  (let [nm       (some-> name str str/trim nfkc)
        dir-name (some-> dir-name str nfkc)]
    (if (or (nil? nm) (str/blank? nm))
      ["Field 'name' must be a non-empty string"]
      (cond-> []
        (> (count nm) max-name-length)
        (conj (str "Skill name '" nm "' exceeds " max-name-length " character limit (" (count nm) " chars)"))

        (not= nm (str/lower-case nm))
        (conj (str "Skill name '" nm "' must be lowercase"))

        (or (str/starts-with? nm "-") (str/ends-with? nm "-"))
        (conj "Skill name cannot start or end with a hyphen")

        (str/includes? nm "--")
        (conj "Skill name cannot contain consecutive hyphens")

        (not (name-chars-valid? nm))
        (conj (str "Skill name '" nm "' contains invalid characters. Only letters, digits, and hyphens are allowed."))

        (and dir-name (not= (str dir-name) nm))
        (conj (str "Directory name '" dir-name "' must match skill name '" nm "'"))))))

(m/=> name-problems [:=> [:cat :any [:maybe :any]] Problems])

(defn description-problems
  "Pure: what DESCRIPTION breaks of the spec's description rules."
  [description]
  (let [d (some-> description str)]
    (cond
      (or (nil? d) (str/blank? d))
      ["Field 'description' must be a non-empty string"]

      (> (count d) max-description-length)
      [(str "Description exceeds " max-description-length " character limit (" (count d) " chars)")]

      :else [])))

(m/=> description-problems [:=> [:cat :any] Problems])

(defn compatibility-problems
  "Pure: what COMPATIBILITY breaks of the spec's compatibility rules."
  [compatibility]
  (cond
    (not (string? compatibility))
    ["Field 'compatibility' must be a string"]

    (> (count compatibility) max-compatibility-length)
    [(str "Compatibility exceeds " max-compatibility-length " character limit (" (count compatibility) " chars)")]

    :else []))

(m/=> compatibility-problems [:=> [:cat :any] Problems])

(defn metadata-problems
  "Pure: what METADATA breaks: the spec calls it a map from string keys to
   string values. Numbers, booleans and nested maps are refused so a reader
   never has to guess (quote them, or move structured data to the pack's
   sidecar index)."
  [metadata]
  (cond
    (not (map? metadata))
    ["Field 'metadata' must be a mapping of string keys to string values"]

    :else
    (vec (concat
          (for [k (keys metadata)
                :when (not (string? k))]
            (str "metadata key " (pr-str k) " must be a string"))
          (for [[k v] metadata
                :when (not (string? v))]
            (str "metadata value for " (pr-str k) " must be a string, got " (pr-str v)))))))

(m/=> metadata-problems [:=> [:cat :any] Problems])

(defn field-problems
  "Pure: what FRONT-MATTER breaks of the spec: fields the spec does not name,
   and the shape of metadata."
  [front-matter]
  (let [unknown (sort (remove allowed-fields (map str (keys front-matter))))]
    (vec (concat
          (when (seq unknown)
            [(str "Unexpected fields in frontmatter: " (str/join ", " unknown)
                  ". Only " sorted-allowed " are allowed.")])
          (when (contains? front-matter "metadata")
            (metadata-problems (get front-matter "metadata")))))))

(m/=> field-problems [:=> [:cat :map] Problems])

;;; ------------------------------------------------------------------ skill

(defn text-problems
  "Pure: every problem TEXT (the contents of a SKILL.md) has against the
   spec, given DIR-NAME (the directory it sits in, or nil to skip the
   name/directory match). An empty vector means the skill is valid."
  ([text] (text-problems text nil))
  ([text dir-name]
   (let [{:keys [front-matter body problems]} (split-front-matter text)]
     (if (seq problems)
       problems
       (vec (concat
             problems
             (field-problems front-matter)
             (if (contains? front-matter "name")
               (name-problems (get front-matter "name") dir-name)
               ["Missing required field in frontmatter: name"])
             (if (contains? front-matter "description")
               (description-problems (get front-matter "description"))
               ["Missing required field in frontmatter: description"])
             (when (contains? front-matter "compatibility")
               (compatibility-problems (get front-matter "compatibility")))
             (when (> (count (str/split-lines body)) max-body-lines)
               [(str "SKILL.md body is " (count (str/split-lines body))
                     " lines; keep it under " max-body-lines " and move reference material to references/")])))))))

(m/=> text-problems [:function [:=> [:cat :any] Problems] [:=> [:cat :any [:maybe :any]] Problems]])

(defn skill-file
  "The SKILL.md of DIR: uppercase preferred, lowercase accepted (the
   reference parser's `find_skill_md`), or nil."
  [dir]
  (some (fn [n] (let [f (io/file dir n)] (when (.isFile ^java.io.File f) f)))
        ["SKILL.md" "skill.md"]))

(m/=> skill-file [:=> [:cat :any] [:maybe [:fn {:error/message "a file"} #(instance? java.io.File %)]]])

(defn validate-dir
  "Every problem DIR (a skill directory) has against the spec; empty when
   valid. Mirrors skills-ref `validate`."
  [dir]
  (let [d (io/file dir)]
    (cond
      (not (.exists d))   [(str "Path does not exist: " dir)]
      (not (.isDirectory d)) [(str "Not a directory: " dir)]
      :else
      (if-let [f (skill-file d)]
        (text-problems (slurp f) (.getName d))
        ["Missing required file: SKILL.md"]))))

(m/=> validate-dir [:=> [:cat :any] Problems])

(defn skill-dirs
  "Every skill directory under ROOT (a path or File): a child that holds a
   SKILL.md, sorted by name. Empty when ROOT does not exist."
  [root]
  (let [d (io/file root)]
    (if (.isDirectory d)
      (->> (.listFiles d)
           (filter #(.isDirectory ^java.io.File %))
           (filter #(some? (skill-file %)))
           (sort-by #(.getName ^java.io.File %))
           vec)
      [])))

(m/=> skill-dirs [:=> [:cat :any] [:sequential [:fn {:error/message "a directory"} #(instance? java.io.File %)]]])
