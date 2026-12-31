(ns hive-mcp.presets.resolve-test
  "Per-name preset resolution for a headless ling: the configured directory,
   then the bundled resources/presets; a `<name>.headless.md` variant before
   `<name>.md` on the headless lane only; a name found nowhere is warned
   once per spawn and reported in the spawn answer. Plus the size of the
   preset text the default preset sets send to a headless ling, measured on
   the bundled presets."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.agent.ling.spawn :as ling-spawn]
            [hive-mcp.presets.resolve :as pr]
            [hive-mcp.test.stub.log-capture :as cap]
            [hive-mcp.tools.consolidated.agent :as agent]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory
            "presets-resolve" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- rm-rf [^java.io.File f]
  (when (.isDirectory f) (run! rm-rf (.listFiles f)))
  (.delete f))

(defn- with-dir
  "(f path) on a fresh temp directory holding FILES ({file-name text}),
   removed afterwards."
  [files f]
  (let [dir (temp-dir)]
    (try
      (doseq [[n t] files] (spit (io/file dir n) t))
      (f (.getPath dir))
      (finally (rm-rf dir)))))

(defn- map-reader
  "A READ-FN over two in-memory places."
  [configured bundled]
  (fn [place file] (get (case place :configured configured :bundled bundled) file)))

(defn- warns [sink]
  (filterv #(= :warn (:level %)) (cap/events sink)))

;;; ---------------------------------------------------------------------------
;;; Step 2: per-name fallback, warning and report
;;; ---------------------------------------------------------------------------

(deftest a-name-in-the-configured-directory-reads-as-before
  (let [read (map-reader {"ling.md" "LIVE LING"} {"ling.md" "BUNDLED LING"})
        out  (pr/resolve-presets read ["ling"] true)]
    (is (= "LIVE LING" (:content out)))
    (is (= [{:name "ling" :file "ling.md" :place :configured :content "LIVE LING"}]
           (:resolved out)))
    (is (= [] (:missing out))))
  (testing "two configured presets join with the separator the old loader used"
    (let [read (map-reader {"ling.md" "A" "saa.md" "B"} {})]
      (is (= "A\n\n---\n\nB" (:content (pr/resolve-presets read ["ling" "saa"] true)))))))

(deftest a-name-missing-from-the-configured-directory-falls-back-to-the-bundled-copy
  (let [read (map-reader {"ling.md" "LIVE LING"} {"reviewer.md" "BUNDLED REVIEWER"})
        out  (pr/resolve-presets read ["ling" "reviewer"] true)]
    (is (= "LIVE LING\n\n---\n\nBUNDLED REVIEWER" (:content out)))
    (is (= [:configured :bundled] (mapv :place (:resolved out))))
    (is (= [] (:missing out)))))

(deftest a-name-found-nowhere-is-warned-once-and-reported
  (let [read (map-reader {"ling.md" "L"} {})]
    (cap/with-captured-logs sink
      (let [out (pr/load-content ["ling" "worker" :nope] "/cfg/presets" "ling-7" read)]
        (is (= "L" (:content out)))
        (is (= ["worker" "nope"] (:missing out)))
        (let [ws (warns sink)]
          (is (= 1 (count ws)) "one warn line per spawn, whatever the number of missing names")
          (is (= {:presets-missing ["worker" "nope"]
                  :searched ["/cfg/presets" "classpath:presets/"]
                  :ling-id "ling-7"}
                 (second (:vargs (first ws))))))))
    (is (= {:presets-missing ["worker"] :preset-dirs-searched ["/cfg/presets" "classpath:presets/"]}
           (pr/spawn-report ["worker"] "/cfg/presets")))
    (is (nil? (pr/spawn-report [] "/cfg/presets")))
    (testing "nothing missing: no warn line"
      (cap/with-captured-logs sink
        (pr/load-content ["ling"] "/cfg" nil read)
        (is (empty? (warns sink)))))))

(deftest a-name-that-is-not-a-file-stem-is-missing-never-read
  (let [reads (atom [])
        read  (fn [place file] (swap! reads conj [place file]) "X")]
    (is (= ["../etc/passwd" "a/b" ""]
           (:missing (pr/resolve-presets read ["../etc/passwd" "a/b" ""] true))))
    (is (empty? @reads))))

(deftest the-filesystem-reader-falls-back-per-name-to-the-classpath
  (with-dir {"ling.md" "OPERATOR LING"}
    (fn [cfg]
      (let [out (pr/resolve-presets (pr/fs-reader cfg) ["ling" "reviewer" "no-such-preset"] false)]
        (is (= ["OPERATOR LING" :bundled]
               [(:content (first (:resolved out))) (:place (second (:resolved out)))]))
        (is (str/starts-with? (:content (second (:resolved out))) "# Code Reviewer"))
        (is (= ["no-such-preset"] (:missing out)))))))

(deftest the-spawn-path-reports-missing-names-through-the-preset-report
  (with-dir {"ling.md" "OPERATOR LING"}
    (fn [cfg]
      (with-redefs [pr/configured-dir (constantly cfg)]
        (let [report (atom ::unset)
              text   (binding [ling-spawn/*preset-report* report]
                       (#'ling-spawn/load-presets-content ["ling" "no-such-preset"] "l-1"))]
          (testing "the headless lane prefers the bundled lean variant over the operator's ling.md"
            (is (str/starts-with? text "# Ling\n")))
          (is (= {:presets-missing ["no-such-preset"] :preset-dirs-searched [cfg "classpath:presets/"]}
                 @report)))
        (testing "every name resolved: the report is nil"
          (let [report (atom ::unset)]
            (binding [ling-spawn/*preset-report* report]
              (#'ling-spawn/load-presets-content ["reviewer"] "l-2"))
            (is (nil? @report))))))))

(deftest the-spawn-answer-carries-the-report
  (let [ok {:type "text" :text (json/write-str {:success true :agent-id "a"})}
        r  {:presets-missing ["worker"] :preset-dirs-searched ["/d" "classpath:presets/"]}]
    (is (= {"success" true "agent-id" "a" "presets-missing" ["worker"]
            "preset-dirs-searched" ["/d" "classpath:presets/"]}
           (json/read-str (:text (agent/with-preset-report ok r)))))
    (is (identical? ok (agent/with-preset-report ok nil)))
    (let [err {:type "text" :text "Failed" :isError true}]
      (is (identical? err (agent/with-preset-report err r))))
    (let [odd {:type "text" :text "not json"}]
      (is (identical? odd (agent/with-preset-report odd r))))))

;;; ---------------------------------------------------------------------------
;;; Step 3: the headless variant
;;; ---------------------------------------------------------------------------

(deftest the-headless-lane-reads-the-variant-first
  (let [read (map-reader {"ling.md" "CFG PLAIN" "saa.headless.md" "CFG SAA VARIANT" "saa.md" "CFG SAA"}
                         {"ling.headless.md" "BUNDLED LING VARIANT" "ling.md" "BUNDLED PLAIN"
                          "saa.headless.md" "BUNDLED SAA VARIANT"})]
    (testing "order: configured variant, bundled variant, configured plain, bundled plain"
      (is (= [[:configured "x.headless.md"] [:bundled "x.headless.md"]
              [:configured "x.md"] [:bundled "x.md"]]
             (pr/candidates "x" true))))
    (testing "a configured variant wins over the bundled one"
      (is (= "CFG SAA VARIANT" (:content (pr/resolve-preset read "saa" true)))))
    (testing "a bundled variant wins over the configured plain preset"
      (is (= "BUNDLED LING VARIANT" (:content (pr/resolve-preset read "ling" true)))))
    (testing "no variant anywhere: the plain preset, configured first"
      (is (= "CFG PLAIN" (:content (pr/resolve-preset (map-reader {"ling.md" "CFG PLAIN"} {}) "ling" true)))))))

(deftest the-terminal-lane-never-reads-a-variant
  (let [read (map-reader {"ling.md" "CFG PLAIN" "ling.headless.md" "V"} {"ling.headless.md" "BV"})]
    (is (= [[:configured "x.md"] [:bundled "x.md"]] (pr/candidates "x" false)))
    (is (= "CFG PLAIN" (:content (pr/resolve-preset read "ling" false)))))
  (testing "a non-headless spawn mode loads no preset text at all"
    (is (nil? (:preset-content (#'ling-spawn/resolve-headless-inputs
                                {:mode :claude :ctx {} :presets ["ling"] :ling-id "x"}))))))

(deftest an-empty-variant-contributes-nothing-and-is-not-missing
  (let [read (map-reader {} {"mcp-first.headless.md" "\n" "mcp-first.md" "TERMINAL TOOLS"
                             "ling.headless.md" "L"})
        out  (pr/resolve-presets read ["ling" "mcp-first"] true)]
    (is (= "L" (:content out)))
    (is (= [] (:missing out)))
    (is (= ["ling" "mcp-first"] (mapv :name (:resolved out))))
    (is (nil? (:content (pr/resolve-presets read ["mcp-first"] true))))))

;;; ---------------------------------------------------------------------------
;;; Steps 4 and 5: the bundled headless texts and what a headless ling receives
;;; ---------------------------------------------------------------------------

(defn- bundled [file] (some-> (io/resource (str "presets/" file)) slurp))

(defn- headless-preset-chars
  "Characters of preset text a headless ling receives for NAMES from the
   bundled presets alone (an empty configured directory)."
  [names]
  (with-dir {} (fn [cfg]
    (count (or (:content (pr/resolve-presets (pr/fs-reader cfg) names true)) "")))))

(def ^:private measured
  "The preset part of the system text a headless ling receives, in
   characters, per spawn path's default set, on the bundled presets. Stated
   here and asserted below; the bound is 5000."
  {:forge-strike-default ["ling" "mcp-first" "saa"]
   :dag-default          ["ling"]
   :direct-ling          ["ling"]
   :direct-ling-reviewer ["ling" "reviewer"]})

(deftest the-default-sets-stay-under-the-bound
  (let [sizes (into {} (map (fn [[k names]] [k (headless-preset-chars names)])) measured)]
    (doseq [[k n] sizes]
      (is (< 0 n 5000) (str k " sends " n " characters of preset")))
    (testing "the exact sizes, so a text change shows up here"
      (is (= {:forge-strike-default 3726
              :dag-default 2994
              :direct-ling 2994
              :direct-ling-reviewer 4191}
             sizes)))))

(def ^:private five-proofs
  "What a ling has to prove and its reviewer has to check, each named in the
   preset text the two are handed."
  ["production caller" "full repo gate" "real entry" "live entries"
   "one named mutation per new test" "requiring-resolve"])

(deftest a-headless-ling-and-its-reviewer-are-told-to-prove-five-things
  (testing "read the way a spawn reads them: resolve-presets over the bundled presets"
    (doseq [preset ["ling" "reviewer"]]
      (with-dir {}
        (fn [cfg]
          (let [text (:content (pr/resolve-presets (pr/fs-reader cfg) [preset] true))]
            (is (string? text) (str preset " resolved to nothing"))
            (doseq [proof five-proofs]
              (is (str/includes? (str/lower-case (or text "")) proof)
                  (str preset " does not demand: " proof))))))))
  (testing "ling-worker names the same five"
    (let [text (str/lower-case (bundled "ling-worker.md"))]
      (doseq [proof five-proofs]
        (is (str/includes? text proof) (str "ling-worker does not demand: " proof))))))

(deftest the-bundled-headless-texts-keep-their-caps-and-speak-to-a-headless-ling
  (let [texts {"ling.headless.md" 3000 "reviewer.headless.md" 1200
               "saa.headless.md" 800 "mcp-first.headless.md" 800}]
    (doseq [[file cap] texts
            :let [t (bundled file)]]
      (is (string? t) file)
      (is (<= (count t) cap) (str file " is " (count t) " characters"))
      (is (not (str/includes? t "mcp__")) file)
      (is (not (re-find #"(?m)^\s*/[a-z]" t)) (str file " names a slash command"))
      (is (not (re-find #"(?i)claude code|CLAUDE_SWARM|\bTUI\b" t)) file)))
  (testing "ling states the lifecycle"
    (let [t (bundled "ling.headless.md")]
      (doseq [s ["workflow catchup" "kanban get" "workspace put" "no-store" "ONE memory"
                 "REPORT: <memory id>" "7910" "cider spawn" "10G" "ship land" "merge=false"
                 "No AI attribution" "help"]]
        (is (str/includes? t s) s))))
  (testing "reviewer states the verdict"
    (let [t (bundled "reviewer.headless.md")]
      (doseq [s ["SHIP or NO-SHIP" "path:line" "failure scenario" "verdict:"]]
        (is (str/includes? t s) s))))
  (testing "mcp-first contributes nothing to a headless ling"
    (is (str/blank? (bundled "mcp-first.headless.md")))))

(deftest a-ling-may-become-a-lead-and-no-bundled-text-says-otherwise
  (testing "hive-lead loads on both lanes, from the plain file"
    (with-dir {}
      (fn [cfg]
        (doseq [headless? [true false]
                :let [out (pr/resolve-presets (pr/fs-reader cfg) ["ling" "hive-lead"] headless?)]]
          (is (= [] (:missing out)))
          (is (= "hive-lead.md" (:file (second (:resolved out)))))
          (is (str/includes? (:content out) "# Hive Lead"))))))
  (testing "it teaches the plan, the guard's bound, the plea, the borrow, the answers and the collect"
    (let [t (bundled "hive-lead.md")]
      (doseq [s ["kanban plan-to-kanban" ":guard/ling-no-plan-to-kanban" "lead-<something>"
                 "`turns`, `minutes`, `reason` and `progress`" "borrow_from" "PLEAS" "ss reply"
                 "grant 40 30m" "split 40" "`kill`" "respawn" "Collect Before You End or Park"
                 "6 live children" "Depth 3"]]
        (is (str/includes? t s) s))))
  (testing "each ling text names the lead way, the plea and the borrow"
    (doseq [file ["ling.md" "ling.headless.md"]
            s    ["hive-lead" "plan-to-kanban" "request_turns" "borrow_from" "plea"]]
      (is (str/includes? (bundled file) s) (str file " " s)))
    (doseq [file ["saa.md" "saa.headless.md"]]
      (is (str/includes? (bundled file) "hive-lead") file)))
  (testing "no ling text forbids spawning or cards outright"
    (doseq [file ["ling.md" "ling.headless.md" "saa.md" "saa.headless.md" "hive-lead.md"]
            re   [#"(?i)do not spawn other lings" #"(?i)never creates? (a )?(kanban )?cards?\b"
                  #"(?i)no `kanban plan-to-kanban`" #"(?i)a ling does none of them"]]
      (is (not (re-find re (bundled file))) (str file " " re)))))

(deftest a-variant-file-is-not-listed-as-a-preset
  (with-dir {"ling.md" "# Ling" "ling.headless.md" "# Ling headless"} (fn [cfg]
    (is (= ["ling"] (mapv :id ((requiring-resolve 'hive-mcp.presets.core/scan-presets-dir) cfg)))))))
