(ns hive-mcp.tools.kanban.handover-test
  "kanban release and kanban transfer: a claim is cleared or handed over only
   while the expected owner holds it, checked under the per-card lock. Driven
   through the kanban tool, over an in-memory store whose reads are slow
   enough that two unserialized verbs on one card would overlap.
   (kanban 20261222205215-401020e5)"
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-mcp.protocols.memory :as proto]
            [hive-mcp.tools.consolidated.kanban :as kanban]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.triple :as triple]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private tid "20261222000000-401020e5")

(defn- card [status owner]
  {:id      tid
   :type    "note"
   :tags    ["kanban" status "priority-medium" "scope:project:p"]
   :content (cond-> {:task-type "kanban" :title "T" :status status
                     :priority "medium" :description "kept"}
              owner (assoc :claim {:owner owner :since "t0"}))})

(defn- slow-store
  "An in-memory store whose reads take `read-ms`; `writes` counts updates."
  [entries writes read-ms]
  (reify proto/IMemoryStore
    (connect! [_ _] true) (disconnect! [_] nil) (connected? [_] true)
    (health-check [_] {:healthy? true}) (add-entry! [_ entry] (:id entry))
    (get-entry [_ id] (Thread/sleep (long read-ms)) (get @entries id))
    (update-entry! [_ id updates]
      (when (contains? @entries id)
        (swap! writes inc)
        (swap! entries update id merge updates)
        id))
    (delete-entry! [_ id] (swap! entries dissoc id) true)
    (query-entries [_ _] [])
    (search-similar [_ _ _] []) (supports-semantic-search? [_] false)
    (cleanup-expired! [_] nil) (entries-expiring-soon [_ _ _] [])
    (find-duplicate [_ _ _ _] nil) (store-status [_] {}) (reset-store! [_] nil)))

(defn- with-card
  "Run `f` over a store holding `entry`. `f` takes {:content (fn []) :writes atom}."
  ([entry f] (with-card entry 0 f))
  ([entry read-ms f]
   (let [previous (proto/registered-stores)
         entries  (atom {tid entry})
         writes   (atom 0)]
     (try
       (proto/register-store! :default (slow-store entries writes read-ms))
       (f {:content #(get-in @entries [tid :content]) :writes writes})
       (finally
         (proto/unregister-store! :default)
         (when-let [old (get previous :default)] (proto/register-store! :default old)))))))

(defn- release! [expected]
  (kanban/handle-kanban {:command "release" :task_id tid :expected_owner expected}))

(defn- transfer! [expected new-owner]
  (kanban/handle-kanban {:command "transfer" :task_id tid
                         :expected_owner expected :new_owner new-owner}))

(defn- steal! [owner]
  (events/dispatch-claim! {:task-id tid :owner owner :steal-claim? true}))

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))
(defn- holder [{:keys [content]}] (get-in (content) [:claim :owner]))
(defn- refused-naming? [resp owner]
  (boolean (and (:isError resp) (str/includes? (:text resp) (str "held by " owner)))))

(deftest the-holder-releases-its-card
  (doseq [status ["todo" "doing" "review"]]
    (testing status
      (with-card (card status "ling-a")
        (fn [db]
          (let [resp (release! "ling-a")]
            (is (not (:isError resp)) (pr-str resp))
            (is (true? (:released (body resp)))))
          (is (= (:content (card status nil)) ((:content db)))
              "only the claim is gone: status and text stay; off, no holders list is written")))))
  (testing "with the guards on the releaser stays on record as a holder"
    (doseq [status ["todo" "doing" "review"]]
      (testing status
        (with-card (card status "ling-a")
          (fn [db]
            (binding [triple/*enabled?* true]
              (let [resp (release! "ling-a")]
                (is (not (:isError resp)) (pr-str resp))
                (is (true? (:released (body resp))))))
            (is (= (assoc (:content (card status nil)) :holders [{:id "ling-a"}])
                   ((:content db)))
                "the releaser stays on record as a holder")))))))

(deftest the-holder-transfers-its-card
  (with-card (card "doing" "ling-a")
    (fn [db]
      (let [resp (transfer! "ling-a" "ling-b")]
        (is (not (:isError resp)) (pr-str resp))
        (is (= "ling-b" (get-in (body resp) [:claim :owner]))))
      (is (= "ling-b" (holder db)))
      (is (not= "t0" (get-in ((:content db)) [:claim :since])))
      (is (= "doing" (:status ((:content db))))))))

(deftest an-owner-that-is-not-the-holder-is-refused
  (with-card (card "doing" "ling-a")
    (fn [db]
      (is (refused-naming? (release! "ling-x") "ling-a"))
      (is (refused-naming? (transfer! "ling-x" "ling-b") "ling-a"))
      (is (zero? @(:writes db)))
      (is (= {:owner "ling-a" :since "t0"} (:claim ((:content db))))))))

(deftest a-card-stolen-after-the-read-keeps-its-new-holder
  (testing "undo: ling-a read its own claim, ling-c steals, ling-a releases"
    (with-card (card "todo" "ling-a")
      (fn [db]
        (is (r/ok? (steal! "ling-c")))
        (is (refused-naming? (release! "ling-a") "ling-c"))
        (is (= "ling-c" (holder db))))))
  (testing "take-over: ling-b read ling-a as holder, ling-c steals, ling-b takes over"
    (with-card (card "todo" "ling-a")
      (fn [db]
        (is (r/ok? (steal! "ling-c")))
        (is (refused-naming? (transfer! "ling-a" "ling-b") "ling-c"))
        (is (= "ling-c" (holder db)))))))

(deftest a-steal-running-at-the-same-time-is-never-erased
  ;; Whichever verb gets the lock first, the thief ends up holding the card.
  (doseq [[label verb] {"release"  #(release! "ling-a")
                        "transfer" #(transfer! "ling-a" "ling-b")}
          _ (range 5)]
    (testing label
      (with-card (card "todo" "ling-a") 20
        (fn [db]
          (let [go    (promise)
                steal (future @go (steal! "ling-c"))
                other (future @go (verb))]
            (deliver go true)
            (is (r/ok? @steal))
            (let [resp @other]
              (is (or (not (:isError resp)) (refused-naming? resp "ling-c")) (pr-str resp)))
            (is (= "ling-c" (holder db)))))))))

(deftest a-second-release-finds-the-card-free
  (with-card (card "todo" "ling-a")
    (fn [db]
      (is (true? (:released (body (release! "ling-a")))))
      (let [again (release! "ling-a")]
        (is (not (:isError again)) (pr-str again))
        (is (false? (:released (body again)))))
      (is (= 1 @(:writes db)) "the second release writes nothing")
      (testing "a free card has no claim to transfer"
        (is (refused-naming? (transfer! "ling-a" "ling-b") "nobody"))
        (is (nil? (holder db)))))))

(deftest a-done-card-is-never-given-a-holder
  (with-card (card "done" "ling-a")
    (fn [db]
      (is (:isError (transfer! "ling-a" "ling-b")))
      (is (zero? @(:writes db))))))

(deftest owners-are-compared-by-identity-not-spelling
  (with-card (card "doing" "coordinator:618b88f3")
    (fn [db]
      (is (not (:isError (transfer! "coordinator:618b88f3-hive" "coordinator:4242-hive"))))
      (is (= "coordinator:4242" (holder db))))))

(deftest missing-params-are-refused-before-any-read
  (with-card (card "doing" "ling-a")
    (fn [db]
      (doseq [[resp param] [[(release! nil) "expected_owner"]
                            [(release! " ") "expected_owner"]
                            [(transfer! nil "ling-b") "expected_owner"]
                            [(transfer! "ling-a" "") "new_owner"]
                            [(kanban/handle-kanban {:command "release" :expected_owner "ling-a"}) "task_id"]]]
        (is (:isError resp))
        (is (str/includes? (:text resp) param) (:text resp)))
      (is (= "ling-a" (holder db)))))
  (testing "an unknown card"
    (with-card (card "doing" "ling-a")
      (fn [_]
        (is (:isError (kanban/handle-kanban {:command "release" :task_id "nope"
                                             :expected_owner "ling-a"})))))))

(deftest a-transfer-passes-the-card-triple-guard-a-claim-passes
  (with-card (assoc-in (card "todo" "ling-a") [:content :requires] ["gone"])
    (fn [db]
      (binding [triple/*enabled?* true]
        (let [resp (transfer! "ling-a" "ling-b")]
          (is (:isError resp))
          (is (str/includes? (:text resp) "requires not met") (:text resp)))
        (is (= "ling-a" (holder db)))
        (is (not (:isError (release! "ling-a"))) "a release writes no holder, so it is not gated")))))
