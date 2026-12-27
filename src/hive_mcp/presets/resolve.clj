(ns hive-mcp.presets.resolve
  "Which file a named preset is read from when a headless ling is spawned,
   and what a spawn reports when a name resolves to nothing.

   Lookup, per name, first hit wins:
   - headless backend: `<configured>/<name>.headless.md`, the bundled
     `presets/<name>.headless.md` (classpath), then `<configured>/<name>.md`
     and the bundled `presets/<name>.md`.
   - any other backend: `<configured>/<name>.md`, then the bundled
     `presets/<name>.md`.
   The configured directory is `presets.dir` in config or
   HIVE_MCP_PRESETS_DIR, else <user.dir>/resources/presets. A name found in
   neither place is MISSING: `load-content` logs it once per spawn at warn
   with the places searched, and `spawn-report` names it in the spawn answer.
   A file that exists but is blank resolves (it is not missing) and
   contributes no text: an empty headless variant switches a preset off for
   headless lings.

   Everything but `configured-dir`, `fs-reader` and `load-content` is pure;
   the filesystem is reached through a READ-FN port
   (fn [place file-name] -> content string or nil), place :configured or
   :bundled."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def separator
  "Text between two preset bodies in the joined preset content."
  "\n\n---\n\n")

(def bundled-root
  "Classpath directory the bundled presets ship under."
  "presets")

(def bundled-label
  "How the bundled place is named in a warning or a spawn answer."
  (str "classpath:" bundled-root "/"))

(def headless-suffix
  "File suffix of the headless variant of a preset."
  ".headless.md")

(def Place [:enum :configured :bundled])

(def Resolution
  "One resolved preset: its name, the file and place it was read from, and
   its text (blank for an empty variant)."
  [:map
   [:name :string]
   [:file :string]
   [:place Place]
   [:content :string]])

(defn preset-name
  "X as a preset name string: a keyword's name, anything else as str. nil
   when that is blank or not a plain file stem (no path separator, no `..`),
   so a name never reads outside its directory."
  [x]
  (let [s (if (keyword? x) (name x) (str x))]
    (when (and (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]*" s)
               (not (str/includes? s "..")))
      s)))

(m/=> preset-name [:=> [:cat :any] [:maybe :string]])

(defn candidates
  "The [place file-name] pairs looked up for preset PRESET, in order."
  [preset headless?]
  (let [plain [[:configured (str preset ".md")] [:bundled (str preset ".md")]]]
    (if headless?
      (into [[:configured (str preset headless-suffix)]
             [:bundled (str preset headless-suffix)]]
            plain)
      plain)))

(m/=> candidates [:=> [:cat :string :boolean] [:vector [:tuple Place :string]]])

(defn resolve-preset
  "The first candidate of X that READ-FN answers, as a Resolution; nil when
   no candidate exists or X is not a valid preset name."
  [read-fn x headless?]
  (when-let [preset (preset-name x)]
    (some (fn [[place file]]
            (when-let [content (read-fn place file)]
              {:name preset :file file :place place :content content}))
          (candidates preset headless?))))

(m/=> resolve-preset [:=> [:cat ifn? :any :boolean] [:maybe Resolution]])

(defn resolve-presets
  "Resolve every name of NAMES, in order.
   -> {:resolved [Resolution ...] :missing [name ...]
       :content the non-blank texts joined by `separator`, or nil}
   A text is joined as read, so a name found in the configured directory
   gives the same bytes it always did."
  [read-fn names headless?]
  (let [rows     (mapv (fn [x] [x (resolve-preset read-fn x headless?)]) names)
        resolved (into [] (keep second) rows)
        missing  (into [] (comp (remove second)
                                (map (fn [[x _]] (if (keyword? x) (name x) (str x)))))
                       rows)
        texts    (into [] (comp (map :content) (remove str/blank?)) resolved)]
    {:resolved resolved
     :missing  missing
     :content  (when (seq texts) (str/join separator texts))}))

(m/=> resolve-presets
      [:=> [:cat ifn? [:maybe [:sequential :any]] :boolean]
       [:map [:resolved [:vector Resolution]] [:missing [:vector :string]]
        [:content [:maybe :string]]]])

(defn searched
  "The places a lookup searched, as a warning and a spawn answer name them:
   the configured directory, then the bundled classpath root."
  [configured]
  [(str configured) bundled-label])

(m/=> searched [:=> [:cat :any] [:vector :string]])

(defn missing-warning
  "The data of the one warn line a spawn logs for its MISSING names, or nil
   when nothing is missing."
  [missing configured ling-id]
  (when (seq missing)
    (cond-> {:presets-missing (vec missing)
             :searched (searched configured)}
      ling-id (assoc :ling-id ling-id))))

(m/=> missing-warning [:=> [:cat [:maybe [:sequential :string]] :any :any] [:maybe :map]])

(defn spawn-report
  "What a spawn answer gains for the preset names it could not resolve:
   nil when every name resolved, else
   {:presets-missing [...] :preset-dirs-searched [...]}."
  [missing configured]
  (when (seq missing)
    {:presets-missing (vec missing)
     :preset-dirs-searched (searched configured)}))

(m/=> spawn-report
      [:=> [:cat [:maybe [:sequential :string]] :any]
       [:maybe [:map [:presets-missing [:vector :string]]
                [:preset-dirs-searched [:vector :string]]]]])

;;; ----------------------------------------------------------------------------
;;; Effects
;;; ----------------------------------------------------------------------------

(defn configured-dir
  "The configured preset directory: `presets.dir` in config or
   HIVE_MCP_PRESETS_DIR, else <user.dir>/resources/presets."
  []
  (or (try
        (when-let [cfg-fn (requiring-resolve 'hive-mcp.config.core/get-service-value)]
          (cfg-fn :presets :dir :env "HIVE_MCP_PRESETS_DIR"))
        (catch Exception _ nil))
      (str (System/getProperty "user.dir") "/resources/presets")))

(m/=> configured-dir [:=> [:cat] :string])

(defn fs-reader
  "A READ-FN over the directory CONFIGURED and the bundled classpath root."
  [configured]
  (fn [place file]
    (case place
      :configured (when configured
                    (let [f (io/file configured file)]
                      (when (.isFile f) (slurp f))))
      :bundled (some-> (io/resource (str bundled-root "/" file)) slurp))))

(m/=> fs-reader [:=> [:cat [:maybe :string]] ifn?])

(defn load-content
  "The preset text a headless ling LING-ID receives for NAMES, read through
   READ-FN (default `fs-reader` over CONFIGURED). Logs the missing names
   once, at warn, with the places searched, and what resolved at info.
   -> the `resolve-presets` answer."
  ([names configured ling-id]
   (load-content names configured ling-id (fs-reader configured)))
  ([names configured ling-id read-fn]
   (let [{:keys [resolved missing content] :as out} (resolve-presets read-fn names true)]
     (when-let [w (missing-warning missing configured ling-id)]
       (log/warn "[presets] named presets resolve to nothing; the ling runs without them" w))
     (when (seq resolved)
       (log/info "Loaded preset content for headless ling"
                 {:ling-id ling-id
                  :presets (mapv :name resolved)
                  :files (mapv #(str (name (:place %)) ":" (:file %)) resolved)
                  :total-chars (count (or content ""))}))
     out)))

(m/=> load-content
      [:function
       [:=> [:cat [:maybe [:sequential :any]] [:maybe :string] :any] :map]
       [:=> [:cat [:maybe [:sequential :any]] [:maybe :string] :any ifn?] :map]])
