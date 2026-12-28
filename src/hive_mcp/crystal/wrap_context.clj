(ns hive-mcp.crystal.wrap-context
  "Editor-free wrap context: the git and recent-files half of a session wrap.

   `crystal wrap-gather` used to take its git status/log and recent-files
   context only from the editor vessel (`:crystal/wrap-gather`), so without an
   Emacs daemon a wrap silently lost that context (no error, less data). This
   namespace gathers it on the JVM from plain git and the filesystem, so the
   wrap works with no editor at all; the vessel, when one answers, only ADDS
   editor-only data (open buffers, notes, channel events).

   Git runs through the :hive-git capability (the plain-git adapter hub
   hive-mcp.tools.magit publishes) when it is registered and through the git
   CLI otherwise. A git that fails yields an empty field, never an error that
   would fail the wrap."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-mcp.tools.project-local :as local]
            [hive-spi.editor.services :as svc]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private git-timeout-ms 10000)

(def recent-file-count
  "How many recently modified files the local context carries."
  20)

(defn- git-cli
  "Run git ARGS in DIR through the CLI. {:exit :out}; exit -1 when git cannot
   start. Never throws."
  [dir args]
  (try
    (let [{:keys [exit out]}
          (apply shell/sh (concat ["git" "-C" (str dir)] args))]
      (if (integer? exit)
        {:exit exit :out (str/trim (or out ""))}
        {:exit -1 :out ""}))
    (catch Exception e
      (log/debug "wrap-context: git CLI failed:" (ex-message e))
      {:exit -1 :out ""})))

(defn- git-out
  "Trimmed output of a successful git run, else nil."
  [dir args]
  (let [{:keys [exit out]} (git-cli dir args)]
    (when (zero? exit) out)))

(defn- hours-since-midnight
  "Whole hours between local midnight today and now: the --since the editor's
   `git log --since=midnight` asks for, spelled so a git that cannot resolve
   the word still answers."
  []
  (let [today (str (java.time.LocalDate/now))
        start (str today "T00:00:00")]
    start))

(defn- recent-commit-lines
  "One-line commits since SINCE in DIR, [] when git fails."
  [dir since]
  (let [{:keys [exit out]} (git-cli dir ["log" (str "--since=" since) "--oneline"])]
    (if (zero? exit)
      (vec (remove str/blank? (str/split-lines out)))
      [])))

(defn- unmerged-feature-branches
  "Local feature|fix|feat branches not merged into main, as the editor's wrap
   gathered them. [] when git fails."
  [dir]
  (let [{:keys [exit out]}
        (git-cli dir ["branch" "--no-merged" "main" "--format=%(refname:short)"])]
    (if (zero? exit)
      (->> (str/split-lines out)
           (remove str/blank?)
           (filter #(re-find #"^(feature|fix|feat)/" %))
           (take 10)
           vec)
      [])))

(defn git-status
  "Git context of DIR in the editor's wrap shape:
   {:branch s-or-nil :has-uncommitted bool :unmerged-feature-branches [s]
    :commits-since-midnight [s]}. Every field is empty when git cannot answer:
   a missing repository costs the wrap its git context, never its data."
  [dir]
  (let [d (str (or dir "."))]
    {:branch (let [b (git-out d ["rev-parse" "--abbrev-ref" "HEAD"])]
               (when-not (str/blank? b) b))
     :has-uncommitted (boolean
                       (let [{:keys [exit out]} (git-cli d ["status" "--porcelain"])]
                         (and (zero? exit) (not (str/blank? out)))))
     :unmerged-feature-branches (unmerged-feature-branches d)
     :commits-since-midnight (recent-commit-lines d (hours-since-midnight))}))

(m/=> git-status [:=> [:cat :any] [:map
                                   [:branch [:maybe :string]]
                                   [:has-uncommitted :boolean]
                                   [:unmerged-feature-branches [:vector :string]]
                                   [:commits-since-midnight [:vector :string]]]])

(defn recent-files
  "Recently modified project files of DIR, nearest-root relative, newest first.
   Empty when DIR does not exist."
  ([dir] (recent-files dir recent-file-count))
  ([dir n]
   (try
     (if (.isDirectory (io/file (str dir)))
       (local/recent-files (str dir) n)
       [])
     (catch Exception _ []))))

(m/=> recent-files [:function
                    [:=> [:cat :any] [:vector :string]]
                    [:=> [:cat :any :int] [:vector :string]]])

(defn local-context
  "The editor-free half of a wrap's gathered context for DIR:
   {:git {..} :recent-files [rel-path ..] :backend \"local\"}."
  [dir]
  (let [d (or dir (System/getProperty "user.dir"))]
    {:git (git-status d)
     :recent-files (recent-files d)
     :backend "local"}))

(m/=> local-context [:=> [:cat :any] [:map
                                      [:git :map]
                                      [:recent-files [:vector :string]]
                                      [:backend [:= "local"]]]])

(defn merge-context
  "Pure: the gathered context of a wrap. LOCAL is always present; the editor's
   ELISP answer (editor-only data) is kept beside it under :editor when one
   answered, and nil otherwise. PROVIDED (explicit caller args) wins last."
  ([local elisp] (merge-context local elisp nil))
  ([local elisp provided]
   (let [base (assoc local :editor elisp)]
     (if (seq provided)
       (merge base {:provided provided})
       base))))

(m/=> merge-context [:function
                     [:=> [:cat [:maybe :map] [:maybe :map]] :map]
                     [:=> [:cat [:maybe :map] [:maybe :map] [:maybe :map]] :map]])
