(ns hive-mcp.memory.seed.spec-test
  "SKILLS-SPEC-CONFORM (card 20261216102932-73d4c475). Every SKILL.md hive
   ships passes the Agent Skills specification
   (https://agentskills.io/specification).

   The validator (hive-mcp.memory.seed.spec) ports the reference checks of
   github.com/agentskills/agentskills, skills-ref/src/skills_ref/validator.py
   and parser.py; the first group of tests below ports that repo's
   skills-ref/tests/test_validator.py case by case, so the port is held to
   the reference's own examples.

   Then the gate: every skill directory under resources/hive-mcp/skills
   (found from the classpath, never the working directory), and the
   hive-mcp-cli skills (internal/skill/guides and internal/skill/pack) when
   that checkout is found at $HIVE_MCP_CLI_DIR or beside this repo, must
   validate clean. The pack index
   must list every seed skill directory, and each description must say when
   to use the skill."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.memory.seed.pack :as pack]
            [hive-mcp.memory.seed.spec :as spec]
            [propolis.skills.frontmatter :as frontmatter]
            [propolis.skills.spec :as skills]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private resources-root
  "The resources directory this test reads, found from the classpath (the
   pack index resource), never from the working directory. nil when the
   resources come from a jar."
  (some-> (io/resource pack/index-resource)
          (#(when (= "file" (.getProtocol ^java.net.URL %)) (io/file (.toURI ^java.net.URL %))))
          .getParentFile   ; resources/hive-mcp
          .getParentFile)) ; resources

(def ^:private skills-root
  (some-> resources-root (io/file "hive-mcp" "skills") .getPath))

(defn- cli-root
  "The hive-mcp-cli checkout: $HIVE_MCP_CLI_DIR, else the repo beside this
   checkout in the hive workspace layout, resolved from `resources-root`
   (<repo>/../hive-mcp-cli for the main checkout,
   <workspace>/.worktrees/<wt>/../../hive-mcp-cli for a worktree). Never the
   working directory. nil when none is found."
  []
  (let [env  (System/getenv "HIVE_MCP_CLI_DIR")
        repo (some-> resources-root .getParentFile)
        cands (cond-> []
                env  (conj (io/file env))
                repo (conj (io/file repo ".." "hive-mcp-cli")
                           (io/file repo ".." ".." "hive-mcp-cli")))]
    (some #(when (.isDirectory (io/file % "internal" "skill")) (.getCanonicalFile ^java.io.File %)) cands)))

(def ^:private cli-skill-dirs
  "The hive-mcp-cli skill roots validated when present: the setup guides
   (internal/skill/guides) and the seed pack copy it installs
   (internal/skill/pack)."
  ["guides" "pack"])

(defn- tmp-skill
  "A throwaway skill directory DIR-NAME holding TEXT as SKILL.md (or no
   SKILL.md when TEXT is nil); answers the directory."
  [dir-name text]
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "skills-spec" (make-array java.nio.file.attribute.FileAttribute 0)))
        d    (io/file root dir-name)]
    (.mkdirs d)
    (when text (spit (io/file d "SKILL.md") text))
    d))

(defn- problems [dir-name front-matter]
  (spec/validate-dir (tmp-skill dir-name (str "---\n" front-matter "\n---\nBody\n"))))

(defn- mentions? [ps s] (some #(str/includes? % s) ps))

;;; ------------------------------- ported: skills-ref tests/test_validator.py

(deftest propolis-conformance-cases
  (let [{:keys [cases]} (edn/read-string (slurp (io/resource "propolis/skills/conformance.edn")))]
    (is (<= 30 (count cases)) "the shared fixture set is on the classpath")
    (doseq [{:keys [id dir skill-md codes messages] :as c} cases]
      (testing id
        (is (= codes (mapv :code (skills/text-findings skill-md dir))) "finding codes, in order")
        (when (= :exact messages)
          (is (= (:problems c) (spec/text-problems skill-md dir)) "problems by text")
          (is (= (:problems c) (spec/validate-dir (tmp-skill dir skill-md))) "problems of the directory on disk"))
        (when (= :codes-only messages)
          (is (= (count (:problems c)) (count (spec/text-problems skill-md dir)))))))))

(deftest reference-valid-skills
  (is (= [] (problems "my-skill" "name: my-skill\ndescription: A test skill")))
  (is (= [] (problems "my-skill" "name: my-skill\ndescription: A test skill\nlicense: MIT\nmetadata:\n  author: Test")))
  (is (= [] (problems "my-skill" "name: my-skill\ndescription: A test skill\nallowed-tools: Bash(jq:*) Bash(git:*)")))
  (is (= [] (problems "my-skill" "name: my-skill\ndescription: A test skill\ncompatibility: Requires Python 3.11+"))))

(deftest reference-paths
  (let [missing (io/file (System/getProperty "java.io.tmpdir") (str "no-such-skill-" (random-uuid)))]
    (is (mentions? (spec/validate-dir missing) "does not exist")))
  (let [f (java.io.File/createTempFile "skills-spec" ".txt")]
    (is (mentions? (spec/validate-dir f) "Not a directory")))
  (is (= ["Missing required file: SKILL.md"] (spec/validate-dir (tmp-skill "my-skill" nil)))))

(deftest reference-name-rules
  (is (mentions? (problems "MySkill" "name: MySkill\ndescription: A test skill") "lowercase"))
  (let [long-name (apply str (repeat 70 "a"))]
    (is (mentions? (problems long-name (str "name: " long-name "\ndescription: A test skill")) "character limit")))
  (is (mentions? (problems "-my-skill" "name: -my-skill\ndescription: A test skill") "cannot start or end with a hyphen"))
  (is (mentions? (problems "my--skill" "name: my--skill\ndescription: A test skill") "consecutive hyphens"))
  (is (mentions? (problems "my_skill" "name: my_skill\ndescription: A test skill") "invalid characters"))
  (is (mentions? (problems "wrong-name" "name: correct-name\ndescription: A test skill") "must match skill name")))

(deftest reference-i18n-and-nfkc
  (is (= [] (problems "技能" "name: 技能\ndescription: A skill with Chinese name")))
  (is (= [] (problems "мой-навык" "name: мой-навык\ndescription: A skill with Russian name")))
  (is (mentions? (problems "НАВЫК" "name: НАВЫК\ndescription: A skill with Russian uppercase name") "lowercase"))
  (testing "a decomposed name matches its precomposed directory after NFKC"
    (is (= [] (problems "café" "name: cafe\u0301\ndescription: A test skill")))))

(deftest reference-field-rules
  (is (mentions? (problems "my-skill" "name: my-skill\ndescription: A test skill\nunknown_field: should not be here")
                 "Unexpected fields"))
  (is (mentions? (problems "my-skill" (str "name: my-skill\ndescription: " (apply str (repeat 1100 "x"))))
                 "1024"))
  (is (mentions? (problems "my-skill" (str "name: my-skill\ndescription: A test skill\ncompatibility: "
                                           (apply str (repeat 550 "x"))))
                 "500")))

;;; ------------------------------------------------- beyond the reference

(deftest stricter-than-the-reference
  (testing "frontmatter must open the file and be closed"
    (is (mentions? (spec/text-problems "# no front matter" "x") "must start with YAML frontmatter"))
    (is (mentions? (spec/text-problems "---\nname: x\ndescription: d\n" "x") "not properly closed")))
  (testing "metadata is a string->string map (the reference only stringifies it)"
    (is (mentions? (problems "my-skill" "name: my-skill\ndescription: d\nmetadata:\n  count: 3") "must be a string"))
    (is (mentions? (problems "my-skill" "name: my-skill\ndescription: d\nmetadata:\n  nested:\n    a: b") "must be a string"))
    (is (= [] (problems "my-skill" "name: my-skill\ndescription: d\nmetadata:\n  count: \"3\""))))
  (testing "the body stays under 500 lines"
    (let [long-body (str/join "\n" (repeat 520 "line"))]
      (is (mentions? (spec/text-problems (str "---\nname: x\ndescription: d\n---\n" long-body) "x")
                     "references/")))))

;;; ------------------------------------------------------------ the gate

(defn- assert-clean [root]
  (let [dirs (spec/skill-dirs root)]
    (is (seq dirs) (str "no skills found under " root))
    (doseq [d dirs]
      (is (= [] (spec/validate-dir d)) (str (.getPath ^java.io.File d) " breaks the Agent Skills spec")))
    dirs))

(deftest every-shipped-skill-passes-the-spec
  (let [dirs (assert-clean skills-root)]
    (is (<= 9 (count dirs)) "the hive skill, getting started and the seven pack skills")))

(deftest the-resource-root-comes-from-the-classpath
  (is (some? skills-root) "resources/hive-mcp/skills resolved from the pack index resource")
  (is (.isAbsolute (io/file skills-root)) "absolute, so the working directory plays no part"))

(deftest the-cli-skills-pass-the-spec-when-reachable
  (if-let [root (cli-root)]
    (doseq [sub cli-skill-dirs
            :let [d (io/file root "internal" "skill" sub)]]
      (if (.isDirectory d)
        (testing (str "hive-mcp-cli internal/skill/" sub)
          (assert-clean (.getPath d)))
        (println "skills spec: hive-mcp-cli has no internal/skill/" sub "on this checkout; skipped")))
    (println "skills spec: hive-mcp-cli not found ($HIVE_MCP_CLI_DIR, or beside this checkout); its skills were not checked")))

(deftest every-description-says-when-to-use-it
  (doseq [d (spec/skill-dirs skills-root)
          :let [{fm :frontmatter} (frontmatter/read-skill-md (slurp (spec/skill-file d)))
                desc (str (get fm "description"))]]
    (is (re-find #"(?i)\buse (it )?(when|before|for)\b" desc)
        (str (.getName ^java.io.File d) ": the description says what, but not when to use it"))))

(deftest the-pack-index-lists-every-seed-skill
  (let [p       (pack/load-pack)
        listed  (set (map :skill/name (:pack/skills p)))
        on-disk (set (map #(.getName ^java.io.File %) (spec/skill-dirs skills-root)))]
    (testing "every skill directory except the generated `hive` skill is in the pack"
      (is (= (disj on-disk "hive") listed)))
    (testing "each pack skill's primer rides in metadata.hive-primer"
      (doseq [{:skill/keys [name primer]} (:pack/skills p)]
        (is (and primer (<= (count primer) pack/max-primer-chars)) name)))))

(deftest getting-started-is-short-and-covers-the-first-commands
  (let [text (slurp (io/file skills-root "hive-getting-started" "SKILL.md"))]
    (is (< (count (str/split-lines text)) 150))
    (doseq [s ["workflow catchup" "memory" "search" "add" "kanban" "Where to go next"]]
      (is (str/includes? text s) s))))
