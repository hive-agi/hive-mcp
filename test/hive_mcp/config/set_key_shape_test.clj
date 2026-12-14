(ns hive-mcp.config.set-key-shape-test
  "config set: a dotted path updates an existing string key in place, and
   :kw strings inside a map value become keywords."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.config.merge :as merge]
            [hive-mcp.tools.consolidated.config :as config-tool]))

(deftest resolve-key-path-prefers-an-existing-string-key
  (let [cfg {:llm-providers {:anthropic {:model-aliases {"fable" "claude-fable-5-1"}}}}]
    (is (= [:llm-providers :anthropic :model-aliases "fable"]
           (merge/resolve-key-path cfg [:llm-providers :anthropic :model-aliases :fable])))
    (testing "an absent key stays a keyword"
      (is (= [:llm-providers :anthropic :model-aliases :new]
             (merge/resolve-key-path cfg [:llm-providers :anthropic :model-aliases :new]))))
    (testing "an existing keyword key wins over a string of the same name"
      (is (= [:a :b] (merge/resolve-key-path {:a {:b 1 "b" 2}} [:a :b]))))
    (testing "a path through a missing branch stays keywords"
      (is (= [:x :y] (merge/resolve-key-path {} [:x :y]))))))

(deftest assoc-through-resolved-path-leaves-one-key
  (let [cfg {:m {"fable" "5-1"}}
        kp (merge/resolve-key-path cfg [:m :fable])]
    (is (= {:m {"fable" "5-2"}} (assoc-in cfg kp "5-2")))))

(deftest coerce-map-leaves-types-keyword-values
  (is (= {:backend :datalevin :path "/tmp/x"}
         (into {} (map (fn [[k v]] [(keyword k) v]))
               (config-tool/coerce-map-leaves {"backend" ":datalevin" "path" "/tmp/x"}))))
  (is (= [:a "b" 3] (config-tool/coerce-map-leaves [":a" "b" 3])))
  (testing "text with spaces or a bare colon is left alone"
    (is (= {"k" ": not a kw"} (config-tool/coerce-map-leaves {"k" ": not a kw"})))
    (is (= "http://h:1" (config-tool/coerce-map-leaves "http://h:1")))))
