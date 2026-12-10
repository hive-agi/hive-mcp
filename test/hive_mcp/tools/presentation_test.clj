(ns hive-mcp.tools.presentation-test
  "A tool's title and ToolAnnotations hints: what a tool map and the core
   table give together, that nothing malformed reaches a client, and that the
   two surfaces a client can read (the server's own tools/list and
   `registry/get-advertised-tools`) carry the same presentation."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-mcp.server.routes :as routes]
            [hive-mcp.tools.presentation :as presentation]
            [hive-mcp.tools.registry :as registry]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private table
  "A fixed table, so the golden snapshot does not move with the real one."
  {"fs"  {:title "Filesystem"
          :annotations {:destructiveHint true :openWorldHint false}}
   "web" {:title "Web fetch and search"
          :annotations {:destructiveHint false :openWorldHint true}}})

(defn presented-view
  "Subject: the presentation of `tool` under the fixed table, beside the tool."
  [tool]
  {:tool tool :presentation (presentation/presentation table tool)})

(defn- well-formed-hints
  "The oracle's reading of an annotations value: boolean hints and a
   non-blank text title, by name."
  [annotations]
  (when (map? annotations)
    (into {}
          (keep (fn [[k v]]
                  (let [k (keyword (name k))]
                    (cond
                      (and (#{:readOnlyHint :destructiveHint :idempotentHint :openWorldHint} k)
                           (boolean? v)) [k v]
                      (and (= :title k) (string? v) (seq (.trim ^String v))) [k v]))))
          annotations)))

(defn- presentation-oracle
  "The rule written out: the tool's own well-formed title, else the table's;
   the table's hints with the tool's own well-formed hints over them."
  [tool]
  (let [known (get table (:name tool))
        own-title (:title tool)
        title (if (and (string? own-title) (seq (.trim ^String own-title)))
                own-title
                (:title known))
        hints (merge (:annotations known) (well-formed-hints (:annotations tool)))]
    (cond-> {}
      title (assoc :title title)
      (seq hints) (assoc :annotations hints))))

(def ^:private gen-hint-value
  (gen/one-of [gen/boolean (gen/elements [nil "true" 1 :yes])]))

(def ^:private gen-annotations
  (gen/one-of
   [(gen/return nil)
    (gen/elements ["not a map" 7 []])
    (gen/map (gen/elements [:readOnlyHint :destructiveHint :idempotentHint :openWorldHint
                            "readOnlyHint" "openWorldHint" :title :madeUpHint])
             gen-hint-value
             {:max-elements 4})]))

(def ^:private gen-tool
  (gen/let [name (gen/elements ["fs" "web" "unknown_tool"])
            title (gen/elements [nil "" "  " "Own title" 42])
            annotations gen-annotations]
    (cond-> {:name name :description "d" :inputSchema {:type "object"}}
      (some? title) (assoc :title title)
      (some? annotations) (assoc :annotations annotations))))

(deftrifecta tool-presentation
  #'presented-view
  {:golden-path "test/golden/hive-mcp/tools/presentation.edn"
   :cases {:known-root {:name "fs"}
           :another-known-root {:name "web"}
           :unknown-tool {:name "unknown_tool"}
           :own-title-wins {:name "fs" :title "Files"}
           :blank-own-title-yields {:name "fs" :title "  "}
           :own-hint-over-the-table {:name "fs" :annotations {:destructiveHint false}}
           :own-hint-added {:name "web" :annotations {:readOnlyHint true}}
           :string-keyed-hints {:name "unknown_tool" :annotations {"readOnlyHint" true}}
           :a-hint-that-is-not-boolean {:name "unknown_tool" :annotations {:readOnlyHint "true"}}
           :an-unknown-hint {:name "unknown_tool" :annotations {:madeUpHint true}}
           :annotations-not-a-map {:name "fs" :annotations "read only"}
           :an-addon-root-of-its-own {:name "observe" :title "Observability"
                                      :annotations {:readOnlyHint true :openWorldHint true}}}
   :gen gen-tool
   :pred (fn [{:keys [tool presentation]}]
           (and (m/validate presentation/Presentation presentation)
                (= presentation (presentation-oracle tool))))
   :mutations [["the-table-wins-over-the-tool"
                (fn [tool]
                  {:tool tool
                   :presentation (presentation/presentation
                                  table (merge tool (select-keys (get table (:name tool))
                                                                 [:title :annotations])))})]
               ["the-table-is-ignored"
                (fn [tool]
                  {:tool tool :presentation (presentation/presentation {} tool)})]
               ["malformed-hints-pass-through"
                (fn [tool]
                  {:tool tool
                   :presentation (merge (presentation/presentation table tool)
                                        (when (map? (:annotations tool))
                                          {:annotations (merge (get-in table [(:name tool) :annotations])
                                                               (:annotations tool))}))})]
               ["nothing-is-presented"
                (fn [tool] {:tool tool :presentation {}})]]})

(deftest presented-sets-or-removes-only-the-two-keys
  (testing "a known root gains its title and hints; every other key is untouched"
    (let [tool {:name "fs" :description "d" :inputSchema {:type "object"} :handler identity
                :outputSchema {:type "object"}}]
      (is (= (merge tool (get table "fs")) (presentation/presented table tool)))))
  (testing "malformed keys are removed, not passed on"
    (is (= {:name "unknown_tool"}
           (presentation/presented table {:name "unknown_tool" :title 42
                                          :annotations {:readOnlyHint "yes"}})))))

(deftest the-core-table-is-well-formed-and-names-real-roots
  (let [names (set (map :name (registry/get-all-tools)))]
    (doseq [[tool-name entry] presentation/core-presentation]
      (testing tool-name
        (is (m/validate presentation/Presentation entry))
        (is (string? (:title entry)))
        (is (contains? names tool-name) "the table names a tool the registry defines")
        (is (not (contains? (:annotations entry) :readOnlyHint))
            "a root that dispatches commands does not claim to be read-only")))))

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
      (is (= (get presentation/core-presentation "fs")
             (select-keys (get advertised "fs") [:title :annotations]))))))
