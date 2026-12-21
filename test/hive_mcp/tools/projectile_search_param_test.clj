(ns hive-mcp.tools.projectile-search-param-test
  "project search takes `pattern`; callers reach for `query`, the name every
   other hive search verb takes. Both are read, and a call with neither is
   refused naming the parameter instead of failing the op schema."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.tools.projectile :as p]))

(deftest search-pattern-reads-pattern-then-query
  (is (= "foo" (p/search-pattern {:pattern "foo" :query "bar"})))
  (is (= "bar" (p/search-pattern {:query "bar"})))
  (is (= "bar" (p/search-pattern {:pattern "  " :query "bar"})))
  (is (nil? (p/search-pattern {})))
  (is (nil? (p/search-pattern {:pattern "" :query " "}))))

(deftest a-search-with-no-text-is-refused-by-name
  (with-redefs [ctx/current-directory (constantly nil)]
    (let [res (p/handle-projectile-search {})]
      (testing "an MCP error, not a dispatch"
        (is (:isError res)))
      (testing "it names the parameter to pass"
        (is (.contains ^String (str (:text res)) "`pattern` (or `query`)"))))))
