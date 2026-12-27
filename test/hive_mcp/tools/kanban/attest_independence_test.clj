(ns hive-mcp.tools.kanban.attest-independence-test
  "Whose evidence closes a card. Evidence counts when a verified agent wrote
   it that never held the card, was not spawned for it, does not descend from
   a ling that held it, and is no ancestor of one that did. Every case drives
   the real tool handlers with a real signature."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.test.stub.evidence-world :as w]
            [hive-mcp.test.stub.memory-store :as ms]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.memory-kanban :as mk]
            [hive-mcp.tools.memory.crud :as crud]
            [hive-mcp.tools.kanban.attest-policy :as policy]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; -----------------------------------------------------------------------------
;; Everyone who has held the card
;; -----------------------------------------------------------------------------

(deftest the-present-holder-is-not-independent
  (w/with-world (merge (w/ling "ling-a") (w/ling "ling-k" "ling-a"))
    (fn [store]
      (w/seed-card! store "card-0001")
      (w/as "ling-a" #(w/take! "card-0001"))
      (is (= "ling-a" (w/owner store "card-0001")))
      (testing "by tag, whatever caller the arguments name"
        (w/as "ling-a" #(w/close-with-tag! "card-0001"))
        (w/as "ling-a" #(w/close-with-tag! "card-0001" :_caller_id "ling-z" :agent_id "ling-z"))
        (is (= "doing" (w/status store "card-0001"))))
      (testing "by signed memory"
        (w/as "ling-a" #(w/remember! "evid-0001" "report"))
        (w/as "ling-a" #(w/close! "card-0001"))
        (is (= "doing" (w/status store "card-0001"))))
      (testing "nor is a ling it spawned, nor an unverified caller"
        (w/as "ling-k" #(w/close-with-tag! "card-0001"))
        (w/close-with-tag! "card-0001" :_caller_id "reviewer")
        (is (= "doing" (w/status store "card-0001")))))))

(deftest a-released-claim-still-counts-as-held
  (w/with-world (merge (w/ling "ling-a") (w/ling "ling-r"))
    (fn [store]
      (doseq [id ["card-tag1" "card-mem1"]]
        (w/seed-card! store id)
        (w/as "ling-a" #(w/take! id))
        (w/as "ling-a" #(w/update! {:task_id id :new_status "todo"}))
        (is (nil? (w/owner store id))))
      (w/as "ling-a" #(w/close-with-tag! "card-tag1"))
      (is (= "todo" (w/status store "card-tag1")))
      (w/as "ling-a" #(w/remember! "evid-0002" "report"))
      (w/as "ling-a" #(w/close! "card-mem1"))
      (is (= "todo" (w/status store "card-mem1")))
      (testing "another agent's evidence closes it"
        (w/as "ling-r" #(w/close-with-tag! "card-tag1"))
        (is (= "done" (w/status store "card-tag1")))))))

(deftest a-claim-taken-over-keeps-its-earlier-holders
  (w/with-world (merge (w/ling "ling-a") (w/ling "ling-b"))
    (fn [store]
      (w/seed-card! store "card-0002")
      (w/as "ling-a" #(w/take! "card-0002"))
      (w/as "ling-b" #(w/update! {:task_id "card-0002" :new_status "inprogress" :steal_claim true}))
      (is (= "ling-b" (w/owner store "card-0002")))
      (w/as "ling-a" #(w/close-with-tag! "card-0002"))
      (is (= "doing" (w/status store "card-0002"))))))

(deftest a-spawn-records-its-caller-beside-the-parent-it-names
  (w/with-world (merge (w/ling "ling-a") (w/ling "ghost"))
    (fn [store]
      (testing "a card the caller held before"
        (w/seed-card! store "card-0003")
        (w/as "ling-a" #(w/take! "card-0003"))
        (w/as "ling-a" #(spawn/kanban-claim-refusal
                         {:kanban_task_id "card-0003" :parent "ghost" :steal_claim true}))
        (is (= "ghost" (w/owner store "card-0003")))
        (w/as "ling-a" #(w/close-with-tag! "card-0003"))
        (is (= "doing" (w/status store "card-0003"))))
      (testing "a card nobody held"
        (w/seed-card! store "card-0004")
        (w/as "ling-a" #(spawn/kanban-claim-refusal {:kanban_task_id "card-0004" :parent "ghost"}))
        (w/as "ling-a" #(w/close-with-tag! "card-0004"))
        (is (= "todo" (w/status store "card-0004")))))))

(deftest a-verified-caller-claims-under-its-own-id
  (w/with-world (w/ling "ling-a")
    (fn [store]
      (w/seed-card! store "card-0005")
      (w/as "ling-a" #(w/update! {:task_id "card-0005" :new_status "inprogress" :agent_id "ling-z"}))
      (is (= "ling-a" (w/owner store "card-0005"))))))

(deftest working-under-another-agents-claim-counts-as-holding
  (w/with-world (w/ling "ling-r")
    (fn [store]
      (w/seed-card! store "card-0006" :status "review" :claim {:owner w/coordinator :since "t"})
      (w/as "ling-r" #(w/take! "card-0006"))
      (is (= w/coordinator (w/owner store "card-0006")))
      (w/as "ling-r" #(w/close-with-tag! "card-0006"))
      (is (= "doing" (w/status store "card-0006"))))))

(deftest a-closed-card-is-still-judged-against-its-holders
  (w/with-world (merge (w/ling "ling-a") (w/ling "ling-r"))
    (fn [store]
      (w/seed-card! store "card-0007")
      (w/as "ling-a" #(w/take! "card-0007"))
      (w/as "ling-a" #(w/remember! "evid-0003" "the holder's report"))
      (w/as "ling-r" #(w/close-with-tag! "card-0007"))
      (is (= "done" (w/status store "card-0007")))
      (let [evidence (fn [] (:evidence (triple/card-evidence (get (ms/entries store) "card-0007") nil
                                                             (triple/default-ports))))]
        (is (= :all (evidence)))
        (w/as "ling-r" #(w/update! {:task_id "card-0007" :remove_tags ["evidence:unit@s1"]}))
        (is (= :none (evidence)) "the holder's own memory does not stand in for it")))))

;; -----------------------------------------------------------------------------
;; Lineage
;; -----------------------------------------------------------------------------

(deftest a-worker-of-the-card-and-its-descendants-are-not-independent
  (w/with-world (merge (w/ling "ling-w" w/coordinator "card-0010")
                       (w/ling "ling-k" "ling-w")
                       (w/ling "ling-g" "ling-k"))
    (fn [store]
      (w/seed-card! store "card-0010" :status "review" :claim {:owner w/coordinator :since "t"})
      (doseq [id ["ling-w" "ling-k" "ling-g"]]
        (w/as id #(w/close-with-tag! "card-0010"))
        (is (= "review" (w/status store "card-0010")) id)))))

(deftest a-descendant-at-any-depth-of-a-ling-that-held-the-card-is-not-independent
  (w/with-world (merge (w/ling "ling-a") (w/ling "ling-k" "ling-a") (w/ling "ling-g" "ling-k"))
    (fn [store]
      (w/seed-card! store "card-0011")
      (w/as "ling-a" #(w/take! "card-0011"))
      (w/as "ling-g" #(w/close-with-tag! "card-0011"))
      (is (= "doing" (w/status store "card-0011"))))))

(deftest a-transport-id-and-its-agent-id-are-one-agent
  (let [spawned-by (w/as-transport "ling-a" "12345" #(spawn/spawner {:parent w/coordinator}))]
    (w/with-world (merge (w/ling "ling-a")
                         {"ling-k" {:slave/id "ling-k" :slave/parent w/coordinator
                                    :slave/spawned-by spawned-by}})
      (fn [store]
        (w/seed-card! store "card-0012")
        (w/as-transport "ling-a" "12345" #(w/take! "card-0012"))
        (w/as-transport "ling-a" "67890" #(w/close-with-tag! "card-0012"))
        (is (= "doing" (w/status store "card-0012")) "the holder, under another instance")
        (w/as "ling-k" #(w/close-with-tag! "card-0012"))
        (is (= "doing" (w/status store "card-0012")) "a child of the holder")))))

(deftest an-ancestor-of-a-holder-is-not-independent
  (w/with-world (merge (w/ling "ling-g") (w/ling "ling-p" "ling-g") (w/ling "ling-a" "ling-p"))
    (fn [store]
      (doseq [id ["ling-p" "ling-g"]]
        (testing (str id " by tag and by signed memory")
          (let [card (str "card-" id)]
            (w/seed-card! store card)
            (w/as "ling-a" #(w/take! card))
            (w/as id #(w/close-with-tag! card))
            (is (= "doing" (w/status store card)))
            (w/as id #(w/remember! (str "evid-" id) (str "report of " id)))
            (w/as id #(w/close! card))
            (is (= "doing" (w/status store card)))))))))

(deftest an-ancestor-stays-dependent-after-the-holder-left-the-registry
  (let [rows (atom (merge (w/ling "ling-p") (w/ling "ling-a" "ling-p")))]
    (w/with-world (fn [id] (get @rows id))
      (fn [store]
        (w/seed-card! store "card-0013")
        (w/as "ling-a" #(w/take! "card-0013"))
        (swap! rows dissoc "ling-a")
        (w/as "ling-p" #(w/close-with-tag! "card-0013"))
        (is (= "doing" (w/status store "card-0013")))))))

(deftest a-writer-without-a-readable-lineage-is-unattributable
  (doseq [[why rows] {"a row with no spawner"  {"ling-w" {:slave/id "ling-w"}}
                      "a restored row"         {"ling-w" (merge {:slave/id "ling-w"}
                                                                ((requiring-resolve 'hive-mcp.swarm.sync/restore-updates)
                                                                 {:slave-id "ling-w" :parent-id w/coordinator
                                                                  :spawned-by w/coordinator
                                                                  :restored-at (java.util.Date.)} false))}
                      "a spawner that is gone" (w/ling "ling-w" "ling-gone")
                      "no row"                 {}}]
    (testing why
      (w/with-world rows
        (fn [store]
          (w/seed-card! store "card-0014" :status "review" :claim {:owner w/coordinator :since "t"})
          (w/as "ling-w" #(w/close-with-tag! "card-0014"))
          (is (= "review" (w/status store "card-0014"))))))))

;; -----------------------------------------------------------------------------
;; Signed records
;; -----------------------------------------------------------------------------

(deftest a-card-record-counts-only-with-the-servers-signature
  (w/with-world (merge (w/ling "ling-a") (w/ling "ling-r"))
    (fn [store]
      (w/seed-card! store "card-0020" :status "review" :claim {:owner "ling-a" :since "t"})
      (binding [triple/*enabled?* false]
        (w/as "ling-a" #(crud/handle-edit
                         {:id "card-0020"
                          :content (assoc (w/content store "card-0020") :evidence-by
                                          {"evidence:unit@s1" {:writer "reviewer" :verified? true
                                                               :ancestors [w/coordinator] :cards []}})
                          :tags ["kanban" "review" "priority-medium" "scope:project:p" "evidence:unit@s1"]})))
      (is (some #{"evidence:unit@s1"} (:tags (get (ms/entries store) "card-0020"))))
      (w/as "ling-a" #(w/close! "card-0020"))
      (is (= "review" (w/status store "card-0020")))
      (testing "a verified update signs the tag again"
        (w/as "ling-r" #(w/close-with-tag! "card-0020"))
        (is (= "done" (w/status store "card-0020")))))))

(deftest a-card-record-is-bound-to-its-card-and-tag
  (w/with-world (merge (w/ling "ling-a") (w/ling "ling-r"))
    (fn [store]
      (w/seed-card! store "card-0021" :establishes [{:check "lint"}])
      (w/as "ling-r" #(w/update! {:task_id "card-0021" :add_tags ["evidence:unit@s1"]}))
      (let [record (get-in (w/content store "card-0021") [:evidence-by "evidence:unit@s1"])
            judge  (fn [id check by]
                     (:evidence
                      (triple/card-evidence
                       {:id id :tags [(str "evidence:" check "@s1")]
                        :content {:task-type "kanban" :status "review" :sha "s1"
                                  :establishes [check] :evidence-by by}}
                       nil {:get-entry (constantly nil) :evidence-entries (constantly [])})))]
        (is (some? record))
        (is (= :all (judge "card-0021" "unit" {"evidence:unit@s1" record})))
        (is (= :none (judge "card-0099" "unit" {"evidence:unit@s1" record})) "another card")
        (is (= :none (judge "card-0021" "lint" {"evidence:lint@s1" record})) "another tag")))))

(deftest a-new-memory-never-keeps-a-record-its-caller-supplied
  (w/with-world (w/ling "ling-r")
    (fn [store]
      (w/as "ling-r" #(w/remember! "evid-0010" "first report"))
      (let [record? #(re-find #"^hive-evidence-writer" (str %))
            signed  (:tags (get (ms/entries store) "evid-0010"))]
        (is (= 1 (count (filter record? signed))))
        (crud/handle-add {:type "note" :reserved_id "evid-0011" :content "second report" :tags signed})
        (is (not-any? record? (:tags (get (ms/entries store) "evid-0011"))))))))

(deftest a-signed-report-may-be-json
  (w/with-world (w/ling "ling-r") {:store-opts {:decode-content? true}}
    (fn [store]
      (w/seed-card! store "card-0022" :status "review" :claim {:owner w/coordinator :since "t"})
      (w/as "ling-r" #(w/remember! "evid-0012" "{\"passed\": 12, \"suites\": [{\"b\": 1.5, \"a\": null}]}"))
      (w/as "ling-r" #(w/close! "card-0022"))
      (is (= "done" (w/status store "card-0022"))))))

(deftest signed-evidence-is-found-among-many-unsigned-notes
  (w/with-world (w/ling "ling-r")
    (fn [store]
      (w/seed-card! store "card-0023" :status "review" :claim {:owner w/coordinator :since "t"})
      (w/as "ling-r" #(w/remember! "evid-0013" "real report"))
      (ms/seed! store (for [i (range 400)]
                        {:id (str "noise-" i) :type "note" :content (str i) :project-id "p"
                         :tags ["check:unit" "sha:s1"]}))
      (w/as "ling-r" #(w/close! "card-0023"))
      (is (= "done" (w/status store "card-0023"))))))

;; -----------------------------------------------------------------------------
;; The three rulings of 2026-12-22
;; -----------------------------------------------------------------------------

(deftest a-new-holder-cannot-remove-or-replace-a-required-check
  (w/with-world (merge (w/ling "ling-a") (w/ling "ling-b"))
    (fn [store]
      (w/seed-card! store "card-0030" :status "review" :claim {:owner "ling-a" :since "t"})
      (let [checks (:establishes (w/content store "card-0030"))
            intact #(is (= checks (:establishes (w/content store "card-0030"))) %)]
        (testing "in the call that takes the card over"
          (w/as "ling-b" #(w/update! {:task_id "card-0030" :new_status "inprogress"
                                      :establishes [] :steal_claim true}))
          (intact "dropped")
          (is (= "review" (w/status store "card-0030")) "neither half is written")
          (w/as "ling-a" #(w/update! {:task_id "card-0030" :new_status "done"
                                      :establishes [] :steal_claim true}))
          (is (= "review" (w/status store "card-0030")) "nor in the call that closes it"))
        (testing "later, in any status"
          (w/as "ling-b" #(w/update! {:task_id "card-0030" :new_status "inprogress" :steal_claim true}))
          (is (= "ling-b" (w/owner store "card-0030")))
          (w/as "ling-b" #(w/update! {:task_id "card-0030" :establishes ["other"] :steal_claim true}))
          (intact "replaced")
          (w/as "ling-b" #(w/update! {:task_id "card-0030" :establishes [{:check "unit" :kind "verdict"}]}))
          (intact "made a verdict check")
          (w/as "ling-b" #(w/update! {:task_id "card-0030" :new_status "todo"}))
          (w/as "ling-b" #(w/update! {:task_id "card-0030" :establishes []}))
          (intact "dropped in todo"))
        (testing "a check may be added"
          (w/as "ling-b" #(w/update! {:task_id "card-0030" :establishes ["unit" "lint"]}))
          (is (= ["unit" "lint"] (:establishes (w/content store "card-0030")))))))))

(deftest the-operator-and-the-creator-remove-a-required-check
  (w/with-world (merge (w/ling "ling-c") (w/ling "ling-r"))
    {:store-opts {:decode-content? true}}
    (fn [store]
      (testing "the operator, by the role the server sets on a verified identity"
        (w/seed-card! store "card-0031")
        (w/as "ling-r" {:session-role :operator :verified? false}
              #(w/update! {:task_id "card-0031" :establishes []}))
        (is (seq (:establishes (w/content store "card-0031"))))
        (w/as "pedro" {:session-role :operator} #(w/update! {:task_id "card-0031" :establishes []}))
        (is (empty? (:establishes (w/content store "card-0031")))))
      (testing "the creator on record"
        (let [answer (w/as "ling-c" #(mk/handle-mem-kanban-create
                                      {:title "made" :establishes ["unit"] :sha "s1"
                                       :directory "/tmp"}))
              id     (:id (json/read-str (:text answer) :key-fn keyword))
              read   (fn [] (let [c (w/content store id)]
                              (if (string? c) (json/read-str c :key-fn keyword) c)))]
          (is (string? id))
          (is (= ["unit"] (:establishes (read))))
          (w/as "ling-r" #(w/update! {:task_id id :establishes []}))
          (is (= ["unit"] (:establishes (read))) "another agent")
          (w/as "ling-c" #(w/update! {:task_id id :establishes []}))
          (is (empty? (:establishes (read)))))))))

(deftest a-required-check-is-attested-by-an-agent-that-never-held-the-card
  (w/with-world (merge (w/ling "ling-a") (w/ling "ling-r"))
    (fn [store]
      (w/seed-card! store "card-0032" :requires [{:check "unit" :sha "s1"}])
      (w/as "ling-a" #(w/remember! "evid-0020" "my own prerequisite"))
      (w/as "ling-a" #(w/take! "card-0032"))
      (is (= "todo" (w/status store "card-0032")) "the agent taking the card")
      (is (nil? (w/owner store "card-0032")))
      (w/as "ling-r" #(w/remember! "evid-0021" "an independent report"))
      (w/as "ling-a" #(w/take! "card-0032"))
      (is (= "doing" (w/status store "card-0032"))))))

(deftest a-reviewer-of-the-coordinator-that-holds-the-card-is-independent
  (w/with-world (merge (w/ling "ling-r" w/coordinator "review-card")
                       (w/ling "ling-s"))
    (fn [store]
      (doseq [id ["ling-r" "ling-s"]]
        (let [card (str "card-" id)]
          (w/seed-card! store card :status "review" :claim {:owner w/coordinator :since "t"})
          (w/as id #(w/close-with-tag! card))
          (is (= "done" (w/status store card)) id)))
      (testing "and by signed memory"
        (w/seed-card! store "card-0033" :status "review" :claim {:owner w/coordinator :since "t"})
        (w/as "ling-r" #(w/remember! "evid-0022" "review report"))
        (w/as "ling-r" #(w/close! "card-0033"))
        (is (= "done" (w/status store "card-0033")))))))

(deftest a-sibling-reviewer-closes-a-builders-card
  (w/with-world (merge (w/ling "ling-b") (w/ling "ling-r" w/coordinator "review-card"))
    (fn [store]
      (w/seed-card! store "card-0034")
      (w/as "ling-b" #(w/take! "card-0034"))
      (w/as "ling-r" #(w/close-with-tag! "card-0034"))
      (is (= "done" (w/status store "card-0034"))))))

;; -----------------------------------------------------------------------------
;; Create, and the switch
;; -----------------------------------------------------------------------------

(deftest a-create-retried-with-its-reserved-id-answers-the-card
  (w/with-world (w/ling "ling-c")
    (fn [store]
      (let [create #(w/as "ling-c" (fn [] (mk/handle-mem-kanban-create
                                           {:title "made" :establishes ["unit"] :directory "/tmp"
                                            :tags % :reserved_id "20261222000000-0a0b0c0d"})))
            first-answer (create ["one"])
            stored       (ms/entries store)
            retry        (create ["two" "evidence:unit@s1"])]
        (is (not (:isError first-answer)))
        (is (not (:isError retry)) (str (:text retry)))
        (is (= (:text first-answer) (:text retry)))
        (is (= stored (ms/entries store)) "the retry writes nothing")))))

(deftest off-a-card-closes-without-evidence-and-keeps-no-writer
  (w/with-world (w/ling "ling-a") {:on? false}
    (fn [store]
      (w/seed-card! store "card-0040" :status "review" :claim {:owner "ling-a" :since "t"})
      (w/as "ling-a" #(w/close-with-tag! "card-0040"))
      (is (= "done" (w/status store "card-0040")))
      (is (nil? (:evidence-by (w/content store "card-0040")))))))

(deftest the-three-rulings-live-in-one-policy-function
  (let [holders [{:id "ling-a" :ancestors [w/coordinator]}
                 {:id w/coordinator}]]
    (testing "ruling 2: a required check is attested only by someone that never held the card"
      (is (true? (policy/permits? {:act :attest-requirement
                                   :record {:writer "ling-r"}
                                   :holders holders :card-id "card-0041"})))
      (is (false? (policy/permits? {:act :attest-requirement
                                    :record {:writer "ling-a"}
                                    :holders holders :card-id "card-0041"}))))
    (testing "ruling 3: a coordinator's reviewer is independent unless spawned for the card"
      (is (true? (policy/permits? {:act :attest-close
                                   :record {:writer "ling-r" :ancestors [w/coordinator]}
                                   :holders holders :card-id "card-0041"})))
      (is (false? (policy/permits? {:act :attest-close
                                    :record {:writer "ling-r" :cards ["card-0041"]}
                                    :holders holders :card-id "card-0041"}))))
    (testing "ruling 1: only the operator or the creator removes a check"
      (is (true? (policy/permits? {:act :remove-check :actor "pedro" :creator "ling-a"
                                   :operator? true})))
      (is (true? (policy/permits? {:act :remove-check :actor "ling-a" :creator "ling-a"})))
      (is (false? (policy/permits? {:act :remove-check :actor "ling-b" :creator "ling-a"})))
      (is (false? (policy/permits? {:act :remove-check :actor "ling-b" :creator nil}))))))
