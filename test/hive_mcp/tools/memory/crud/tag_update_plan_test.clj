(ns hive-mcp.tools.memory.crud.tag-update-plan-test
  "memory tags: replace, add_tags/remove_tags edit, and a call with no tag
   param is refused instead of writing []."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.memory.crud.retrieve :as retrieve]))

(deftest tags-param-replaces-the-set
  (is (= {:tags ["x"]} (retrieve/tag-update-plan ["a" "b"] {:tags ["x"]})))
  (testing "an explicit empty vector is still a deliberate clear"
    (is (= {:tags []} (retrieve/tag-update-plan ["a"] {:tags []})))))

(deftest add-and-remove-edit-the-existing-set
  (is (= {:tags ["a" "b" "c"]}
         (retrieve/tag-update-plan ["a" "b"] {:add_tags ["b" "c"]})))
  (is (= {:tags ["a"]}
         (retrieve/tag-update-plan ["a" "b"] {:remove_tags ["b" "zz"]})))
  (is (= {:tags ["a" "c"]}
         (retrieve/tag-update-plan ["a" "b"] {:add_tags ["c"] :remove_tags ["b"]})))
  (testing "an entry with no tags can still be added to"
    (is (= {:tags ["n"]} (retrieve/tag-update-plan nil {:add_tags ["n"]})))))

(deftest no-tag-param-is-refused-not-a-wipe
  (is (string? (:error (retrieve/tag-update-plan ["a"] {}))))
  (is (nil? (:tags (retrieve/tag-update-plan ["a"] {})))))

(deftest replace-and-edit-together-are-refused
  (is (string? (:error (retrieve/tag-update-plan ["a"] {:tags ["x"] :add_tags ["y"]})))))
