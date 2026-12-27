(ns hive-mcp.tools.kanban.triple-provenance-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.agent.identity :as identity]
            [hive-mcp.context.request :as req]
            [hive-mcp.protocols.memory :as mem]
            [hive-mcp.test.stub.memory-store :as ms]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.kanban.triple-attest :as attest]
            [hive-mcp.tools.memory.crud :as crud]
            [hive-mcp.tools.memory.evidence-provenance :as provenance]
            [hive-system.crypto.ed25519-der :as ed]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.evidence-seal :as seal]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private check-tags ["check:unit" "sha:s1" "stamp:proven"])
(def ^:private verdict-tag "verdict:pass@s1")
(def ^:private card {:id "20261221000000-11111111" :type "note"
                     :tags ["kanban" "review"]
                     :content {:task-type "kanban" :title "Work" :status "review"
                               :establishes ["unit"] :sha "s1" :claim {:owner "author"}}})

(defn- with-writer [id f]
  (req/with-request-context {:identity {:verified? true :caller-id id :claimant :server-loop}}
    (f)))

(defn- with-test-signer [f]
  (let [signer (identity/->signer (ed/generate-keypair))]
    (binding [seal/*signer* (constantly signer)]
      (with-redefs [attest/slave-row (fn [id] {:slave/id id :slave/spawned-by "coordinator:c"
                                               :slave/parent "coordinator:c"})]
        (f)))))

(defn- close-refusal [entry memories & [writer]]
  (let [event [:kanban/update (cond-> {:new-status "done"}
                              writer (assoc :add-tags [verdict-tag]))]
        ports {:get-entry (constantly nil) :evidence-entries (fn [_ _] memories)}]
    (binding [triple/*enabled?* true]
      (triple/refusal {:path :update :task-id (:id entry) :new-status "done"
                       :ctx (triple/ctx-for entry event ports)}))))

(deftest legacy-close-explains-re-attestation
  (let [entry (-> card
                  (assoc :tags ["kanban" "review" verdict-tag])
                  (assoc-in [:content :establishes] [{:check "review" :kind :verdict}])
                  (assoc-in [:content :evidence-by] {verdict-tag "reviewer"}))
        refused (close-refusal entry [])]
    (is (= [verdict-tag] (:unverified-writers refused)))
    (is (re-find #"unverified writer.*re-attest" (:message refused)))
    (with-redefs [attest/slave-row (constantly {:slave/id "reviewer"
                                               :slave/spawned-by "coordinator:c"
                                               :slave/parent "coordinator:c"})]
      (is (nil? (with-writer "reviewer" #(close-refusal entry [] true)))))))

(deftest coordinator-lane-needs-server-session-role
  (let [c "coordinator:sample"
        entry (-> card
                  (assoc-in [:content :establishes] [{:check "review" :kind :verdict}])
                  (assoc-in [:content :claim] {:owner "coordinator:holder"}))]
    (with-test-signer
      (fn []
        (with-redefs [attest/slave-row (constantly nil)]
          (req/with-request-context {:identity {:verified? true :caller-id c :claimant :coordinator}}
            (is (nil? (attest/writer-record c)))
            (is (= :establishes-evidence (:rule (close-refusal entry [] true)))))
          (req/with-request-context {:identity {:verified? false :caller-id c :session-role :coordinator}}
            (is (nil? (attest/writer-record c))))
          (req/with-request-context {:identity {:verified? true :caller-id c :session-role :coordinator}}
            (is (= {:writer c} (attest/writer-record c)))
            (is (nil? (close-refusal entry [] true)))))))))

(deftest signed-memory-binds-writer-and-basis
  (with-test-signer
    (fn []
      (let [entry {:id "evidence-1" :project-id "p" :content "report" :tags check-tags}
            issue (fn [writer]
                    (update entry :tags conj (with-writer writer #(provenance/mint-tag entry))))
            independent (issue "reviewer")
            claimed (issue "author")]
        (is (= "reviewer" (get-in (first (triple/entry-facts [independent])) [:writer-record :writer])))
        (is (nil? (close-refusal card [independent])))
        (is (= :establishes-evidence (:rule (close-refusal card [claimed]))))
        (is (= :establishes-evidence (:rule (close-refusal card [(update entry :tags into ["agent:reviewer" "agent-verified"])]))))
        (doseq [changed [(assoc independent :id "evidence-2")
                         (assoc independent :project-id "q")
                         (assoc independent :content "different report")
                         (update independent :tags #(replace {"check:unit" "check:other"} %))
                         (update independent :tags #(replace {"sha:s1" "sha:s2"} %))
                         (update independent :tags #(vec (remove #{"stamp:proven"} %)))
                         (update independent :tags pop)]]
          (is (empty? (triple/entry-facts [changed]))))))))

(deftest generic-card-writes-refuse-before-storage
  (ms/with-stub-store
    (fn []
      (let [store (ms/->stub [card])
            id (:id card)
            edited {:id id :content "replacement"}]
        (ms/install! store)
        (binding [triple/*enabled?* true]
          (is (:isError (crud/handle-edit edited)))
          (doseq [dry-run [true false]]
            (let [result (crud/handle-batch-edit {:dry-run dry-run :operations [edited]})]
              (is (re-find #"Card-triple guards" (:text result)))))
          (is (:isError (crud/handle-update-tags {:id id :add_tags [verdict-tag "evidence:unit@s1"]
                                                  :remove_tags ["kanban"]})))
          (is (:isError (crud/handle-add {:type "note" :content "test report" :reserved_id id
                                          :tags ["evidence:unit@s1"]})))
          (is (:isError (crud/handle-add {:type "note" :content (json/write-str (:content card))})))
          (is (= (:tags card) (:tags (mem/get-entry store id))))
          (is (= (:content card) (:content (mem/get-entry store id)))))))))

(deftest card-retag-cannot-restore-a-detached-writer-record
  (binding [triple/*enabled?* true]
    (doseq [delta [{:add-tags [verdict-tag]} {:remove-tags [verdict-tag]}]]
      (is (= :kanban/evidence-retag-refused
             (:error (events/dispatch-retag! (assoc delta :task-id (:id card)))))))))

(deftest memory-add-stamps-only-the-verified-new-write
  (with-test-signer
    (fn []
      (ms/with-stub-store
        (fn []
          (let [store (ms/->stub [])
                put (fn [id content tags]
                      (crud/handle-add {:type "note" :reserved_id id :content content
                                        :directory "/tmp" :agent_id "asserted" :tags tags}))
                lookup #(mem/get-entry store %)]
            (ms/install! store)
            (binding [triple/*enabled?* true]
              (is (not (:isError (with-writer "reviewer" #(put "evidence-1" "unique report" check-tags)))))
              (let [signed (lookup "evidence-1")]
                (is (= "reviewer" (:writer (provenance/verified-writer signed))))
                (is (not (:isError (put "evidence-2" "unverified report" (:tags signed)))))
                (is (nil? (provenance/verified-writer (lookup "evidence-2"))))
                (is (not (:isError (with-writer "reviewer" #(put "evidence-2" "unverified report" check-tags)))))
                (is (nil? (provenance/verified-writer (lookup "evidence-2"))))
                (is (not (:isError (crud/handle-update-tags {:id "evidence-1" :remove_tags ["stamp:proven"]}))))
                (is (empty? (triple/entry-facts [(lookup "evidence-1")])))))
            (testing "off, a new add mints no writer record (review defect D)"
              (binding [triple/*enabled?* false]
                (is (not (:isError (with-writer "reviewer" #(put "evidence-3" "an off report" check-tags)))))
                (is (nil? (provenance/verified-writer (lookup "evidence-3"))))))))))))
