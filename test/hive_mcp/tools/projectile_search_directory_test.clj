(ns hive-mcp.tools.projectile-search-directory-test
  "project search refuses a directory it will not honour instead of searching
   the session's project and answering as if it had searched that directory."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.tools.projectile :as projectile]))

(deftest refusal-names-the-directory-and-the-alternative
  (let [msg (projectile/search-directory-refusal "/p/hive-knowledge" "/p/hive-mcp")]
    (is (string? msg))
    (is (re-find #"/p/hive-knowledge" msg))
    (is (re-find #"/p/hive-mcp" msg))
    (is (re-find #"Nothing was searched" msg))))

(deftest no-refusal-when-the-directory-is-the-sessions-or_absent
  (is (nil? (projectile/search-directory-refusal nil "/p/hive-mcp")))
  (is (nil? (projectile/search-directory-refusal "" "/p/hive-mcp")))
  (is (nil? (projectile/search-directory-refusal "/p/hive-mcp" "/p/hive-mcp")))
  (testing "a trailing slash is the same directory"
    (is (nil? (projectile/search-directory-refusal "/p/hive-mcp/" "/p/hive-mcp"))))
  (testing "no known session directory: nothing to compare against"
    (is (nil? (projectile/search-directory-refusal "/p/x" nil)))))

(deftest handler-refuses-without-dispatching
  (with-redefs [ctx/current-directory (constantly "/p/hive-mcp")]
    (let [resp (projectile/handle-projectile-search {:pattern "x" :directory "/p/other"})]
      (is (:isError resp))
      (is (re-find #"/p/other" (:text resp))))))
