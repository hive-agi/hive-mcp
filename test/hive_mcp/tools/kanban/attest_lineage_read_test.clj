(ns hive-mcp.tools.kanban.attest-lineage-read-test
  "What a holder's record keeps when the registry can only be read in part:
   the ancestors read, and the mark that the chain is not complete; and the
   chain that two branches share without a loop."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.test.stub.evidence-world :as w]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.holders :as holders]
            [hive-mcp.tools.kanban.triple-attest :as attest]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(deftest a-partial-lineage-read-keeps-the-ancestors-and-the-mark
  (let [rows {"ling-h" {:slave/id "ling-h" :slave/spawned-by "ling-s" :slave/parent "ling-s"}
              "ling-a" (w/ling "ling-a")
              "ling-r" (w/ling "ling-r")}]
    (testing "lineage names the ancestor it read and says the chain is not complete"
      (w/with-rows rows
        (fn []
          (let [l (attest/lineage "ling-h")]
            (is (= ["ling-s"] (:ancestors l)))
            (is (false? (:complete? l)))))))
    (testing "a holder read through a partial chain keeps its ancestors AND is marked unreadable"
      (w/with-rows rows
        (fn []
          (let [[h :as hs] (attest/holders-of {:claim {:owner "ling-h" :since "t"}})]
            (is (= 1 (count hs)))
            (is (= "ling-h" (:id h)))
            (is (= ["ling-s"] (:ancestors h)) "the ancestor it read is kept")
            (is (string? (:unreadable h)) "and the chain is marked unreadable")))))
    (testing "no evidence can close the card while a holder's chain is not complete"
      (w/with-world rows
        (fn [store]
          (w/seed-card! store "card-p1" :status "review" :claim {:owner "ling-h" :since "t"})
          (doseq [writer ["ling-r" "ling-a"]]
            (let [resp (w/as writer #(w/close-with-tag! "card-p1"))]
              (is (= "review" (w/status store "card-p1")) writer)
              (is (str/includes? (str (:text resp)) "ling-h"))
              (is (str/includes? (str (:text resp)) "lineage")))))))))

(deftest a-partial-read-keeps-a-stored-mark-and-a-complete-read-clears-it
  (let [partial {"ling-h" {:slave/id "ling-h" :slave/spawned-by "ling-s" :slave/parent "ling-s"}}
        complete (merge (w/ling "ling-a") partial)]
    (testing "a partial read does not erase a stored :unreadable mark"
      (w/with-rows partial
        (fn []
          (let [content {:holders [{:id "ling-h" :ancestors ["ling-s"]
                                    :unreadable "its lineage cannot be read: earlier"}]}
                [h]     (attest/holders-of content)]
            (is (= ["ling-s"] (:ancestors h)))
            (is (= "its lineage cannot be read: earlier" (:unreadable h)))))))
    (testing "only a complete read clears the mark"
      (w/with-rows complete
        (fn []
          (let [content {:holders [{:id "ling-a" :unreadable "its lineage cannot be read: earlier"}]}
                [h]     (attest/holders-of content)]
            (is (= ["coordinator:c"] (:ancestors h)))
            (is (nil? (:unreadable h)))))))
    (testing "a holder with a complete record that left the registry stays readable"
      (w/with-rows {"ling-r" (w/ling "ling-r")}
        (fn []
          (let [content {:holders [{:id "ling-a" :ancestors ["coordinator:c"]}]}
                [h]     (attest/holders-of content)]
            (is (= ["coordinator:c"] (:ancestors h)))
            (is (nil? (:unreadable h)) "a complete chain on record needs no registry row")))))
    (testing "a bare {:id owner} changes nothing on a record that exists"
      (let [marked {:id "ling-h" :ancestors ["ling-s"]
                    :unreadable "its lineage cannot be read: earlier"}
            plain  {:id "ling-a" :ancestors ["coordinator:c"]}]
        (is (= [marked] (:holders (holders/with-holders {:holders [marked]} [{:id "ling-h"}]))))
        (is (= [plain] (:holders (holders/with-holders {:holders [plain]} [{:id "ling-a"}]))))))))

(deftest recorded-and-claim-holders-of-keep-both-keys
  (let [rec [{:id "ling-h" :ancestors ["ling-s"] :unreadable "boom"}]]
    (testing "holders/recorded keeps ancestors and the mark"
      (is (= rec (holders/recorded {:holders rec}))))
    (testing "claim/holders-of keeps them beside the present claim owner"
      (let [hs (claim/holders-of {:holders rec :claim {:owner "ling-x" :since "t"}})]
        (is (= rec (filterv #(= "ling-h" (:id %)) hs)))
        (is (= {:id "ling-x"} (first (filter #(= "ling-x" (:id %)) hs))))))))

(deftest a-shared-ancestor-on-two-branches-is-a-complete-chain
  (let [m-reads (atom 0)
        rows    {"ling-x" {:slave/id "ling-x" :slave/spawned-by "ling-s" :slave/parent "ling-p"}
                 "ling-s" {:slave/id "ling-s" :slave/spawned-by "ling-m"}
                 "ling-p" {:slave/id "ling-p" :slave/spawned-by "ling-m"}
                 "ling-m" {:slave/id "ling-m" :slave/spawned-by w/coordinator}
                 "ling-r" (w/ling "ling-r")}]
    (with-redefs [attest/slave-row (fn [id]
                                     (when (= id "ling-m") (swap! m-reads inc))
                                     (get rows id))]
      (let [l (attest/lineage "ling-x")]
        (testing "two branches that meet at one agent are not a loop and end at the coordinator"
          (is (true? (:complete? l)))
          (is (= #{"ling-s" "ling-p" "ling-m" w/coordinator} (set (:ancestors l)))))
        (testing "the shared agent is read once"
          (is (= 1 @m-reads)))))
    (testing "valid evidence from that agent closes a card held by the coordinator"
      (w/with-world rows
        (fn [store]
          (w/seed-card! store "card-p2" :status "review" :claim {:owner w/coordinator :since "t"})
          (w/as "ling-x" #(w/close-with-tag! "card-p2"))
          (is (= "done" (w/status store "card-p2"))))))))
