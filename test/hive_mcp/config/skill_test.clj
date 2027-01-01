(ns hive-mcp.config.skill-test
  "The committed hive skill must equal a fresh render: it fails when a tool
   schema, a spawn mode, a config path or a doctor problem changed and
   `bb skill:gen` was not rerun."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.config.doctor :as doctor]
            [hive-mcp.config.skill :as skill]
            [hive-mcp.server.config-reload :as config-reload]))

(deftest committed-skill-is-fresh
  (let [f (io/file skill/skill-path)]
    (is (.isFile f) (str skill/skill-path " is committed; run `bb skill:gen`"))
    (when (.isFile f)
      (is (= (skill/generate) (slurp f))
          (str skill/skill-path " is stale: run `bb skill:gen` and commit the result")))))

(deftest every-named-verb-exists-in-the-schemas
  (is (= [] (skill/missing-verbs (skill/tool-facts) skill/named-verbs))))

(deftest missing-verbs-catches-a-renamed-verb
  (is (= [["config" "doctor"]]
         (skill/missing-verbs {"config" {:commands ["get"]}} [["config" "get"] ["config" "doctor"]]))))

(deftest content-covers-the-brief
  (let [text (skill/generate)]
    (testing "every doctor problem is a symptom row"
      (doseq [id (keys doctor/problem-catalog)]
        (is (str/includes? text (str "`" (name id) "`")) (str id))))
    (testing "rules, roles, bootstrap, editor-free"
      (doseq [s ["7910" "Collect by run" "Review before land" "dry_run" "HIVE-FB-2"
                 "workflow catchup" "Operator (configure)" "Coordinator (spawn, collect, review)"
                 "Ling (work)" "Hive needs no editor" "`headless`"]]
        (is (str/includes? text s) s)))
    (testing "live config: the reload rule, and a row per part a reload rebuilds"
      (is (str/includes? text "Nothing watches the file"))
      (doseq [{:keys [step paths]} config-reload/steps
              p paths]
        (is (some #(and (str/starts-with? % (str "| " (name step) " |"))
                        (str/includes? % (pr-str p)))
                  (str/split-lines text))
            (str step " " p))))
    (testing "short"
      (is (< (count (str/split-lines text)) 120)))))
