(ns hive-mcp.memory.seed.spec
  "The Agent Skills specification (agentskills.io/specification), as a
   validator the tests run over every skill hive ships.

   The rules, the SKILL.md frontmatter reader and the cross-runtime
   conformance cases live in propolis (propolis.skills.spec,
   propolis.skills.frontmatter, resources propolis/skills/conformance.edn),
   shared with bb-mcp and the Go CLI. This namespace adds only what is
   hive's own:

   - the disk: `skill-file`, `validate-dir` and `skill-dirs` read skill
     directories (propolis is pure and does no I/O);
   - the pack's policy: the spec ADVISES a SKILL.md body under 500 lines
     (propolis reports :body/too-long as a warning); every skill hive ships
     must keep to it, so here it is an error (`pack-error-codes`).

   Anything else a pack wants to say goes in its own sidecar index
   (hive-mcp/seed-pack.edn), NOT in the front matter: Claude Code, Codex,
   Cursor, Gemini CLI and `npx skills` read this file, and drop or reject
   keys the spec does not name.

   Pure apart from `skill-file`, `skill-dirs` and `validate-dir`, which read
   the disk."
  (:require [clojure.java.io :as io]
            [malli.core :as m]
            [propolis.skills.spec :as skills]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def Problems
  "A vector of human-readable problems; empty means valid."
  skills/Problems)

(def pack-error-codes
  "Warning codes of propolis.skills.spec that the hive pack treats as
   errors: a shipped SKILL.md body stays under
   propolis.skills.spec/max-body-lines lines (long material goes to
   references/)."
  #{:body/too-long})

;;; ------------------------------------------------------------------ skill

(defn text-problems
  "Pure: every problem TEXT (the contents of a SKILL.md) has against the
   spec, given DIR-NAME (the directory it sits in, or nil to skip the
   name/directory match): the errors of propolis.skills.spec/text-findings
   plus the warnings named in `pack-error-codes`. An empty vector means the
   skill is valid."
  ([text] (text-problems text nil))
  ([text dir-name]
   (into []
         (comp (filter #(or (= :error (:level %)) (pack-error-codes (:code %))))
               (map :message))
         (skills/text-findings (str text) (some-> dir-name str)))))

(m/=> text-problems [:function [:=> [:cat :any] Problems] [:=> [:cat :any [:maybe :any]] Problems]])

(defn skill-file
  "The SKILL.md of DIR: uppercase preferred, lowercase accepted (the
   reference parser's `find_skill_md`), or nil."
  [dir]
  (some (fn [n] (let [f (io/file dir n)] (when (.isFile ^java.io.File f) f)))
        [skills/skill-file "skill.md"]))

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
