(ns hive-mcp.await.lineage-test
  "Root-plus-generation naming of a woken ling, and the matcher that reads
   it (friction 20261121224558-26024550): the id stops growing per wake, and
   an awaiter created under one name is still the caller's under a later one."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.await.lineage :as l]
            [hive-mcp.await.resumers.hive-agent-run :as har]))

(deftest the-successor-id-does-not-grow
  (let [chain (take 8 (iterate #(l/successor-id %) "lander"))]
    (is (= "lander-wg7" (last chain)))
    (is (<= (count (last chain)) (+ (count "lander") 5)) "length is root + a short generation"))
  (testing "a re-driven attempt gets a distinct name in the same generation"
    (is (= "lander-wg1" (l/successor-id "lander" 1)))
    (is (= "lander-wg1a2" (l/successor-id "lander" 2)))
    (is (not= (l/successor-id "lander" 1) (l/successor-id "lander" 3))))
  (testing "an older-shape id is rooted and counted, not extended"
    (is (= "lander-wg3" (l/successor-id "lander-w-9aef8de4-1-w-a248fd46-1")))
    (is (= "lander" (l/root-of "lander-w-9aef8de4-1-w-a248fd46-1")))))

(deftest parse-reads-root-and-generation
  (is (= {:root "lander" :generation 0} (l/parse "lander")))
  (is (= {:root "lander" :generation 4} (l/parse "lander-wg4")))
  (is (= {:root "lander" :generation 4} (l/parse "lander-wg4a2")))
  (is (= {:root "lander" :generation 2} (l/parse "lander-w-1234abcd-1-r2")))
  (testing "a bare respawn suffix is not a lineage marker"
    (is (= {:root "lander-r3" :generation 0} (l/parse "lander-r3"))))
  (is (nil? (l/parse nil)))
  (is (nil? (l/parse "  "))))

(deftest same-ling-compares-roots
  (testing "the pitfall: X-w-a-1 and X-w-b-1 are the same ling"
    (is (l/same-ling? "lander-w-aaaaaaaa-1" "lander-w-bbbbbbbb-1")))
  (testing "new-shape names of one root"
    (is (l/same-ling? "lander" "lander-wg1"))
    (is (l/same-ling? "lander-wg1" "lander-wg2"))
    (is (l/same-ling? "lander-wg2" "lander-wg2a2"))
    (is (l/same-ling? "lander-w-aaaaaaaa-1" "lander-wg3")))
  (testing "the prefix rule still reads chained older names"
    (is (l/same-ling? "lander" "lander-w-1234abcd-1-r2-w-9f9f9f9f-3")))
  (testing "not the same ling"
    (is (not (l/same-ling? "land" "lander")))
    (is (not (l/same-ling? "lander" "landers-wg1")))
    (is (not (l/same-ling? "lander-r3" "lander-r4")))
    (is (not (l/same-ling? "other-wg1" "lander-wg1")))
    (is (not (l/same-ling? "lander-wg3" "lander-wg1")) "an earlier generation is not the owner's successor")
    (is (not (l/same-ling? "lander-w-1234abcd-1" "lander")))
    (is (not (l/same-ling? nil "lander")))
    (is (not (l/same-ling? "lander" "")))))

(deftest a-successor-is-of-a-later-generation
  (is (l/succeeds? "lander-wg1" "lander"))
  (is (l/succeeds? "lander-wg3a2" "lander-wg1"))
  (doseq [[later earlier] [["lander-wg1" "lander-wg1"] ["lander-wg1a2" "lander-wg1"]
                           ["lander-wg1" "lander-wg1a2"] ["lander-wg1" "lander-wg2"]
                           ["lander-r3-wg1" "lander"] ["lander-wg1" "other"]
                           ["lander" "lander"] ["lander-wg1" nil]]]
    (is (not (l/succeeds? later earlier)) (str later " after " earlier))))

(deftest a-later-attempt-retries-an-earlier-one-of-its-wake
  (is (l/retries? "lander-wg1a2" "lander-wg1"))
  (is (l/retries? "lander-wg1a3" "lander-wg1a2"))
  (doseq [[later earlier] [["lander-wg1" "lander-wg1"] ["lander-wg1a2" "lander-wg1a2"]
                           ["lander-wg1" "lander-wg1a2"] ["lander-wg2a2" "lander-wg1"]
                           ["lander-wg1a2" "lander"] ["lander-wg1a2" "other-wg1"]
                           ["lander" "lander"] [nil nil]]]
    (is (not (l/retries? later earlier)) (str later " after " earlier))))

(deftest the-resumer-names-by-root-and-generation
  (is (= "ling-7-wg1" (har/successor-name {:ling-id "ling-7"} "01234567-89ab")))
  (is (= "ling-7-wg2" (har/successor-name {:ling-id "ling-7-wg1"} "fedcba98-0000")))
  (is (= "ling-7-wg1a2" (har/successor-name {:ling-id "ling-7"} "01234567-89ab" 2)))
  (is (= "await-wg1" (har/successor-name {} "01234567-89ab"))))
