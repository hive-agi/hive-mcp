(ns hive-mcp.tools.project-local
  "Editor-free twin of the projectile verbs of the `project` tool.

   The projectile verbs (info, files, find, search, recent, list) were served
   only by the editor vessel (Emacs + projectile). A user without Emacs got
   `Error: :editor/capability-unavailable` for every one of them. This
   namespace answers the same ops from the filesystem, git and ripgrep, in the
   same JSON shapes the projectile elisp answers, so `hive-mcp.tools.projectile`
   can fall back to it whenever no vessel ran the op.

   Project root: the nearest ancestor holding .git (else the directory
   itself) of the op's :directory, else the request's directory, else the JVM
   cwd. Every answer carries no editor state: `recent` means recently MODIFIED
   files (by mtime), since there is no visit history without an editor."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.project.tree :as tree]
            [malli.core :as m])
  (:import [java.io File]
           [java.util.concurrent TimeUnit]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def max-files
  "Cap on listed files, as hive-mcp-projectile-max-files."
  1000)

(def max-search-results
  "Cap on search hits, as hive-mcp-projectile-max-search-results."
  100)

(def recent-count
  "How many recently modified files `recent` answers."
  20)

(def ^:private process-timeout-ms 20000)

;; ── Boundary: processes ─────────────────────────────────────────────────────

(defn- sh!
  "Run ARGV in DIR; {:exit n :out s}. stderr is discarded. exit -1 when the
   program cannot start or overruns its budget (the process is then destroyed)."
  [^File dir argv]
  (try
    (let [pb (doto (ProcessBuilder. ^java.util.List (vec argv))
               (.directory dir)
               (.redirectError java.lang.ProcessBuilder$Redirect/DISCARD))
          p  (.start pb)
          out (future (slurp (.getInputStream p)))]
      (.close (.getOutputStream p))
      (if (.waitFor p process-timeout-ms TimeUnit/MILLISECONDS)
        {:exit (.exitValue p) :out @out}
        (do (.destroyForcibly p) {:exit -1 :out ""})))
    (catch Exception _ {:exit -1 :out ""})))

;; ── Root resolution ─────────────────────────────────────────────────────────

(defn- blank->nil [s] (when-not (str/blank? (str s)) (str s)))

(defn start-dir
  "The directory an op is about: its :directory, else the request's, else the
   JVM cwd."
  [{:keys [directory]}]
  (or (blank->nil directory)
      (blank->nil (ctx/current-directory))
      (System/getProperty "user.dir")))

(m/=> start-dir [:=> [:cat [:maybe :map]] :string])

(defn project-root
  "Pure over the filesystem: the nearest ancestor of DIR (inclusive) holding a
   .git entry, else DIR itself, as a canonical path."
  [dir]
  (let [d (.getCanonicalFile (io/file dir))]
    (.getPath ^File (or (->> (iterate #(.getParentFile ^File %) d)
                             (take-while some?)
                             (some #(when (.exists (io/file % ".git")) %)))
                        d))))

(m/=> project-root [:=> [:cat :string] :string])

(def ^:private vessel-never-ran
  "Vessel failures proving the op never ran in an editor: no vessel
   registered, the bridge did not load, or no daemon answered. Every op that
   falls back on this is a read, so answering it locally is safe."
  #"(?i)capability-unavailable|bridge entrypoints failed to load|circuit breaker open|can't find socket|connection refused|server did not respond|socket.*not available|cannot run program")

(defn editor-absent?
  "Pure: true when the vessel ENVELOPE shows no editor ran the op (see
   `vessel-never-ran`), so the editor-free backend should answer it instead.
   An editor that answered, even with an error, is not absent."
  [{:keys [success error]}]
  (boolean (and (not success) (re-find vessel-never-ran (str error)))))

(m/=> editor-absent? [:=> [:cat [:maybe :map]] :boolean])

(def ^:private type-markers
  [["package.json" "npm"] ["Cargo.toml" "cargo"] ["go.mod" "go-mod"]
   ["deps.edn" "clojure-deps"] ["project.clj" "leiningen"]
   ["shadow-cljs.edn" "shadow-cljs"] ["pyproject.toml" "python-pyproject"]
   ["pom.xml" "maven"] ["build.gradle" "gradle"] ["Makefile" "make"]
   ["Dockerfile" "docker"] [".git" "git"]])

(def ExtendedTypes
  "Marker types a project can show, as projectile names them."
  [:vector [:enum "npm" "cargo" "go-mod" "clojure-deps" "leiningen" "shadow-cljs"
            "python-pyproject" "maven" "gradle" "make" "docker" "git"]])

(defn extended-types
  "The marker types present in ROOT, as hive-mcp-projectile--detect-extended-type."
  [root]
  (into [] (keep (fn [[f t]] (when (.exists (io/file root f)) t))) type-markers))

(m/=> extended-types [:=> [:cat :string] ExtendedTypes])

(defn- project-type [types]
  (or (some #{"clojure-deps" "leiningen" "npm" "cargo" "go-mod" "maven" "gradle"} types)
      "generic"))

;; ── File listing ────────────────────────────────────────────────────────────

(defn- walk-files
  "Relative paths of the regular files under ROOT, skipping dot-directories."
  [root]
  (let [r (io/file root)
        base (.toPath r)]
    (->> (tree-seq (fn [^File f] (and (.isDirectory f)
                                      (or (= f r) (not (str/starts-with? (.getName f) ".")))))
                   (fn [^File f] (sort (seq (.listFiles f))))
                   r)
         (filter #(.isFile ^File %))
         (map #(str (.relativize base (.toPath ^File %)))))))

(defn list-files
  "Every project file of ROOT, relative: git's tracked + untracked-not-ignored
   files when ROOT is a git work tree, else a directory walk."
  [root]
  (let [{:keys [exit out]} (sh! (io/file root) ["git" "ls-files" "--cached" "--others"
                                                 "--exclude-standard"])]
    (if (zero? exit)
      (vec (distinct (remove str/blank? (str/split-lines out))))
      (vec (walk-files root)))))

(m/=> list-files [:=> [:cat :string] [:vector :string]])

(defn- glob->regex [pattern]
  (re-pattern (str "^" (-> (java.util.regex.Pattern/quote pattern)
                           (str/replace "*" "\\E.*\\Q")
                           (str/replace "?" "\\E.\\Q")) "$")))

(defn matches-pattern?
  "Pure: PATTERN matches PATH as a substring or as a glob over the whole path,
   the projectile-files rule."
  [pattern path]
  (or (str/includes? path pattern)
      (boolean (re-matches (glob->regex pattern) path))))

(m/=> matches-pattern? [:=> [:cat :string :string] :boolean])

;; ── Ops ─────────────────────────────────────────────────────────────────────

(defn info-map
  "Project info of the op's directory, the shape of
   hive-mcp-projectile-api-project-info plus :backend \"local\"."
  [op]
  (let [root (project-root (start-dir op))
        types (extended-types root)]
    {:name (.getName (io/file root))
     :root root
     :type (project-type types)
     :extended-types types
     :file-count (count (list-files root))
     :in-project true
     :backend "local"}))

<<<<<<< HEAD
(m/=> info-map
      [:=> [:cat [:maybe [:map [:directory {:optional true} [:maybe :string]]
                         [:pattern {:optional true} [:maybe :string]]
                         [:filename {:optional true} [:maybe :string]]]]]
       [:map {:closed true}
        [:name :string] [:root :string] [:type :string]
        [:extended-types ExtendedTypes] [:file-count nat-int?]
        [:in-project :boolean] [:backend [:= "local"]]]])
=======
(m/=> info-map [:=> [:cat [:maybe :map]] :map])
>>>>>>> b2a62593 (feat(editor-free): wrap context and .hive-project.edn generation with no editor)

(defn- files* [{:keys [pattern] :as op}]
  (let [fs (list-files (project-root (start-dir op)))]
    (vec (take max-files (if (blank->nil pattern)
                           (filter #(matches-pattern? pattern %) fs)
                           fs)))))

(defn- find-file* [{:keys [filename] :as op}]
  (let [root (project-root (start-dir op))]
    (vec (for [f (list-files root)
               :let [n (.getName (io/file f))]
               :when (or (= n filename) (str/includes? n (str filename)))]
           {:relative f :absolute (str (io/file root f))}))))

(defn parse-search-line
  "Pure: one `file:line:content` grep/rg line as a hit map, or nil."
  [line]
  (when-let [[_ f n c] (re-matches #"^([^:]+):([0-9]+):(.*)$" (str line))]
    {:file f :line (parse-long n) :content (str/trim c)}))

(m/=> parse-search-line [:=> [:cat :any]
                         [:maybe [:map [:file :string] [:line :int] [:content :string]]]])

(defn- search* [{:keys [pattern] :as op}]
  (let [root (io/file (project-root (start-dir op)))
        rg (sh! root ["rg" "--line-number" "--no-heading" "--color=never" "-e" pattern "."])
        {:keys [out]} (if (#{0 1} (:exit rg))
                        rg
                        (sh! root ["grep" "-r" "-n" "-H" "-I" "--exclude-dir=.git" "-e" pattern "."]))]
    (->> (str/split-lines out)
         (keep parse-search-line)
         (take max-search-results)
         vec)))

(defn recent-files
  "The RECENT-COUNT most recently modified project files of DIR (a directory
   path), relative to its project root, newest first. Pure over the
   filesystem: there is no visit history without an editor."
  ([dir] (recent-files dir recent-count))
  ([dir n]
   (let [root (project-root (str dir))]
     (->> (list-files root)
          (map (fn [f] [f (.lastModified (io/file root f))]))
          (sort-by second >)
          (take n)
          (mapv first)))))

(m/=> recent-files [:function
                    [:=> [:cat :string] [:vector :string]]
                    [:=> [:cat :string :int] [:vector :string]]])

(defn- recent* [op]
  (recent-files (start-dir op)))

(defn- list-projects* [_]
  (->> (tree/query-all-projects)
       (keep (fn [{:project/keys [path]}]
               (when path
                 {:root path
                  :name (.getName (io/file path))
                  :exists (.isDirectory (io/file path))
                  :types (extended-types path)})))
       (sort-by :root)
       vec))

(def ^:private op-table
  {:project/info          info-map
   :project/files         files*
   :project/find-file     find-file*
   :project/search        search*
   :project/recent        recent*
   :project/list-projects list-projects*})

(def supported-ops
  "The projectile ops this namespace answers."
  (set (keys op-table)))

(defn dispatch
  "Answer a closed projectile OP without an editor, in the :vessel :dispatch
   envelope shape: {:success true :result <json>} or {:success false :error s}."
  [{:keys [op] :as m}]
  (if-let [f (get op-table op)]
    (try
      {:success true :result (json/write-str (f m))}
      (catch Exception e
        {:success false :error (str "local project backend failed on " op ": " (ex-message e))}))
    {:success false :error (str "local project backend has no " op)}))

(m/=> dispatch [:=> [:cat [:map [:op :keyword]]]
                [:map [:success :boolean]]])
