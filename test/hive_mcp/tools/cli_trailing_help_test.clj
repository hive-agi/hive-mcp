(ns hive-mcp.tools.cli-trailing-help-test
  "A trailing `help` answers the command's help and never calls its handler."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.cli :as cli]))

(def ^:private calls (atom []))

(defn- spy [id]
  (fn [params]
    (swap! calls conj [id (:command params)])
    {:type "text" :text (str "ran " (name id))}))

(defn- tool [tool-name props tree]
  (cli/make-cli-handler
   (with-meta tree {::cli/tool-name  tool-name
                    ::cli/tool-props (constantly props)})))

(def ^:private project
  (tool "project"
        {"max_slots" {:type "integer" :description "[workflow forge strike] Cap on lings"}
         "task_id"   {:type "string" :description "[kanban get] Task ID"}
         "directory" {:type "string" :description "Working directory"}}
        {:workflow {:forge {:strike   (spy :forge-strike)
                            :status   (spy :forge-status)
                            :_handler (spy :forge-default)}
                    :catchup (spy :catchup)}
         :info (spy :info)}))

(def ^:private swarm
  (tool "swarm"
        {"type" {:type "string" :enum ["ling"] :description "[spawn] Agent type"}}
        {:agent {:spawn  (spy :agent-spawn)
                 :status (spy :agent-status)
                 :dag    {:start (spy :dag-start) :_handler (spy :dag-status)}}}))

(def ^:private memory
  (tool "memory"
        {"content" {:type "string" :description "[add] Content of the entry"}}
        {:add (spy :memory-add)
         :kg  {:traverse (spy :kg-traverse)}}))

(def ^:private git
  (tool "git"
        {"message" {:type "string" :description "[commit] Commit message"}
         "verb"    {:type "string" :description "[ship help] Verb to describe"}}
        {:commit (spy :git-commit)
         :ship   {:help (spy :ship-help)
                  :land (spy :ship-land)}}))

(defn- answer [h command]
  (reset! calls [])
  (let [r (h {:command command})]
    {:r r :text (str (:text r)) :calls @calls}))

(deftest trailing-help-never-calls-the-handler
  (doseq [[label h command cmd] [["project" project "workflow forge strike help" "workflow forge strike"]
                                 ["swarm"   swarm   "agent spawn help"           "agent spawn"]
                                 ["memory"  memory  "add help"                   "add"]
                                 ["memory"  memory  "kg traverse help"           "kg traverse"]
                                 ["git"     git     "commit help"                "commit"]
                                 ["git"     git     "ship land help"             "ship land"]]]
    (testing (str label " " command)
      (let [{:keys [r text calls]} (answer h command)]
        (is (empty? calls) "the handler ran")
        (is (not (:isError r)) text)
        (is (str/includes? text (str "  - " cmd)) text)))))

(deftest command-help-lists-the-params-tagged-with-the-verb
  (let [{:keys [text]} (answer project "workflow forge strike help")]
    (is (str/includes? text "max_slots (integer)"))
    (is (not (str/includes? text "task_id")))
    (is (str/includes? text "Shared params: directory")))
  (is (str/includes? (:text (answer swarm "agent spawn help")) "type (string; one of ling)")))

(deftest a-path-that-names-no-command-is-an-error-and-runs-nothing
  (doseq [[h command near] [[swarm   "agent list help"         "agent"]
                            [project "workflow forge zzz help" "workflow forge strike"]
                            [memory  "nope help"               "add"]]]
    (testing command
      (let [{:keys [r text calls]} (answer h command)]
        (is (empty? calls) "a default handler ran")
        (is (:isError r))
        (is (str/includes? text "Unknown command"))
        (is (str/includes? text near) text)))))

(deftest the-same-command-without-help-still-runs
  (is (= [[:forge-strike "workflow forge strike"]] (:calls (answer project "workflow forge strike"))))
  (is (= [[:agent-spawn "agent spawn"]] (:calls (answer swarm "agent spawn"))))
  (is (= [[:memory-add "add"]] (:calls (answer memory "add"))))
  (is (= [[:git-commit "commit"]] (:calls (answer git "commit")))))

(deftest a-command-whose-last-word-is-help-keeps-running
  (testing "`ship help` is the ship subtree's own help verb"
    (is (= [[:ship-help "ship help"]] (:calls (answer git "ship help")))))
  (testing "bare help and subdomain help answer as before"
    (is (empty? (:calls (answer project "help"))))
    (is (str/includes? (:text (answer project "workflow forge help")) "  - workflow forge strike"))
    (is (empty? (:calls (answer project "workflow forge help"))))))

(deftest a-subdomain-that-routes-its-own-rest-keeps-its-own-help
  (let [h (cli/make-cli-handler {:clojure {:_handler (spy :clojure-router)}})]
    (is (= [[:clojure-router "clojure check help"]] (:calls (answer h "clojure check help"))))))
