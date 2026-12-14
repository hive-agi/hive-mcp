(ns hive-mcp.tools.memory-kanban-short-id-test
  "kanban update accepts an unambiguous 8-hex id suffix
   (friction 20261125100124-66a09938)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.memory-kanban :as mk]))

(def ^:private ids
  ["20261214102140-35db2848"
   "20261214102139-18899398"
   "20261120090000-18899398x"
   "20261101000000-aaaaaaaa"
   "20261102000000-aaaaaaaa"])

(deftest short-task-id-shape
  (is (true? (mk/short-task-id? "35db2848")))
  (is (false? (mk/short-task-id? "35db284")))
  (is (false? (mk/short-task-id? "20261214102140-35db2848")))
  (is (false? (mk/short-task-id? nil))))

(deftest unique-suffix-expands-to-the-full-id
  (testing "under :task_id"
    (is (= {:params {:task_id "20261214102140-35db2848" :new_status "done"}}
           (mk/expand-short-task-id {:task_id "35db2848" :new_status "done"} (constantly ids)))))
  (testing "under :id"
    (is (= {:params {:id "20261214102139-18899398"}}
           (mk/expand-short-task-id {:id "18899398"} (constantly ids))))))

(deftest ambiguous-suffix-is-refused-listing-the-matches
  (let [{:keys [params error]} (mk/expand-short-task-id {:task_id "aaaaaaaa"} (constantly ids))
        text (pr-str error)]
    (is (nil? params))
    (is (some? error))
    (is (str/includes? text "20261101000000-aaaaaaaa"))
    (is (str/includes? text "20261102000000-aaaaaaaa"))
    (is (str/includes? text "Ambiguous"))))

(deftest non-matching-and-full-ids-pass-through
  (testing "an unknown suffix is left for the normal not-found path"
    (is (= {:params {:task_id "deadbeef"}}
           (mk/expand-short-task-id {:task_id "deadbeef"} (constantly ids)))))
  (testing "a full id never consults the id list"
    (is (= {:params {:task_id "20261214102140-35db2848"}}
           (mk/expand-short-task-id {:task_id "20261214102140-35db2848"}
                                    #(throw (ex-info "must not list" {}))))))
  (testing "no id at all"
    (is (= {:params {:new_status "done"}}
           (mk/expand-short-task-id {:new_status "done"} (constantly ids))))))
