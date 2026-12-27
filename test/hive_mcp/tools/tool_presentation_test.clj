(ns hive-mcp.tools.tool-presentation-test
  "The title and ToolAnnotations hints of hive-mcp's own roots. Each root
   registers them on the hive-spi.tool.contract `tool-presentation`
   multimethod beside its own tool-def; the merge rules (own keys win, hint
   by hint, malformed keys dropped) are hive-spi's and tested there. Here:
   every own root registers a presentation that validates and claims no
   readOnlyHint, and the two surfaces a client can read (the server's own
   tools/list and `registry/get-advertised-tools`) carry the same one."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.server.routes :as routes]
            [hive-mcp.tools.consolidated.code]
            [hive-mcp.tools.consolidated.fs]
            [hive-mcp.tools.consolidated.git]
            [hive-mcp.tools.consolidated.hot]
            [hive-mcp.tools.consolidated.memory]
            [hive-mcp.tools.consolidated.multi]
            [hive-mcp.tools.consolidated.project]
            [hive-mcp.tools.consolidated.swarm]
            [hive-mcp.tools.consolidated.web]
            [hive-mcp.tools.events.core]
            [hive-mcp.tools.registry :as registry]
            [hive-spi.tool.contract :as contract]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private own-roots
  "The roots hive-mcp itself defines; each registers its own presentation."
  #{"code" "swarm" "project" "fs" "web" "events" "multi" "hot" "memory" "git"})

(deftest every-own-root-registers-a-presentation
  (let [names (set (map :name (registry/get-all-tools)))]
    (doseq [tool-name own-roots
            :let [entry (contract/tool-presentation tool-name)]]
      (testing tool-name
        (is (contains? names tool-name) "the registry defines the root")
        (is (some? entry) "the root registers a presentation")
        (is (m/validate contract/Presentation entry))
        (is (string? (:title entry)))
        (is (boolean? (get-in entry [:annotations :destructiveHint])))
        (is (boolean? (get-in entry [:annotations :openWorldHint])))
        (is (not (contains? (:annotations entry) :readOnlyHint))
            "a root that dispatches commands does not claim to be read-only")))))

(deftest the-hints-are-the-honest-ones
  (testing "web only reads the network"
    (is (= {:destructiveHint false :openWorldHint true}
           (:annotations (contract/tool-presentation "web")))))
  (testing "fs writes files on this host"
    (is (= {:destructiveHint true :openWorldHint false}
           (:annotations (contract/tool-presentation "fs"))))))

(deftest presented-sets-or-removes-only-the-two-keys
  (testing "a registered root gains its title and hints; every other key is untouched"
    (let [tool {:name "fs" :description "d" :inputSchema {:type "object"} :handler identity
                :outputSchema {:type "object"}}]
      (is (= (merge tool (contract/tool-presentation "fs")) (contract/presented tool)))))
  (testing "malformed keys are removed, not passed on"
    (is (= {:name "unknown_tool"}
           (contract/presented {:name "unknown_tool" :title 42
                                :annotations {:readOnlyHint "yes"}})))))

(def ^:private a-tool
  {:name "presentation_probe"
   :description "A tool that presents itself."
   :inputSchema {:type "object" :properties {"x" {:type "string"}} :required []}
   :title "Probe"
   :annotations {:readOnlyHint true :madeUpHint true}
   :outputSchema {:type "object"}
   :handler (fn [_] {:type "text" :text "ok"})})

(deftest the-server-table-carries-the-presentation
  (testing "a tool's own title and well-formed hints reach the SDK-format def"
    (let [made (routes/make-tool a-tool)]
      (is (= "Probe" (:title made)))
      (is (= {:readOnlyHint true} (:annotations made)))
      (is (not (contains? made :outputSchema))
          "the SDK would answer such a tool with an array as structuredContent")))
  (testing "a tool that says nothing gets no presentation keys"
    (let [made (routes/make-tool (dissoc a-tool :title :annotations))]
      (is (not (contains? made :title)))
      (is (not (contains? made :annotations))))))

(deftest both-surfaces-present-a-root-alike
  (let [advertised (into {} (map (juxt :name identity)) (registry/get-advertised-tools))
        served (into {} (map (juxt :name identity))
                     (map routes/make-tool (registry/advertised-tool-defs)))]
    (is (seq advertised))
    (doseq [[tool-name tool] advertised]
      (testing tool-name
        (is (= (select-keys tool [:title :annotations])
               (select-keys (get served tool-name) [:title :annotations])))))
    (testing "a core root is presented on both"
      (is (= (contract/tool-presentation "fs")
             (select-keys (get advertised "fs") [:title :annotations]))))))
