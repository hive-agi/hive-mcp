(ns hive-mcp.tools.kanban.attachments-test
  "[KANBAN-IMAGES] `kanban attach` / `attachments` / `detach` and the listing
   in `kanban get`, through the real handlers on the stub memory store. The
   hive-knowledge :ka/store extension is registered as a port that answers a
   record for a file under a temp root; nothing is redefined."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.test.stub.memory-store :as ms]
            [hive-mcp.tools.consolidated.kanban :as kanban-tool]
            [hive-mcp.tools.kanban.attachments :as att]
            [hive-mcp.tools.memory-kanban :as mk]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private card
  {:id      "t1"
   :type    "note"
   :tags    ["kanban" "todo" "priority-medium" "scope:project:p"]
   :content {:task-type "kanban" :title "T" :description "d" :status "todo" :priority "medium"}})

(defn- sha-of [name] (apply str (take 64 (cycle (format "%08x" (Math/abs (long (hash name))))))))

(defn- fake-store
  "The :ka/store port: answers the record hive-knowledge would, for PATH."
  [{:keys [path caption role evidence_sha agent_id]}]
  (if (= path "/nope.png")
    {:error :invalid-file :message "/nope.png is not a regular file"}
    (let [sha (sha-of path)]
      {:ok (cond-> {:sha256 sha :mime "image/png" :name (last (clojure.string/split path #"/"))
                    :path (str "/proj/.hive/artifacts/kanban-images/" sha)
                    :caption caption :role (or role "context") :added-by agent_id
                    :added-at "2026-12-17T00:00:00Z"}
             evidence_sha (assoc :evidence-sha evidence_sha))
       :artifact {:status :registered :id "m1"}})))

(use-fixtures :each
  (fn [f]
    (ms/with-stub-store
      (fn []
        (ms/install! (ms/->stub [card]))
        (ext/register! att/store-extension fake-store)
        (try (f) (finally (ext/deregister! att/store-extension)))))))

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))

(defn- call [params] (kanban-tool/handle-kanban params))

(deftest pure-card-side
  (let [a {:sha256 (apply str (repeat 64 "a")) :path "/x/a" :caption nil :role "context"}
        b {:sha256 (apply str (repeat 64 "b")) :path "/x/b" :caption "c" :role "evidence"}]
    (is (= [a b] (-> [] (att/with-attachment a) (att/with-attachment b))))
    (is (= [(assoc a :caption "x") b] (att/with-attachment [a b] (assoc a :caption "x"))) "same sha replaces")
    (is (= [b] (att/without-attachment [a b] "aaaaaaaa")))
    (is (= [a b] (att/without-attachment [a b] "aaaa")) "short prefix removes nothing")
    (is (= [{:sha256 (:sha256 a) :path "/x/a" :role "context"}] (att/listing [a])) "nil fields dropped")
    (is (= [a] (att/attachments-of {"attachments" [(update-keys a name)]})) "string-keyed content reads")))

(deftest attach-list-detach-round-trip
  (testing "attach"
    (let [r (body (call {:command "attach" :task_id "t1" :path "/home/u/shot.png"
                         :caption "the bug" :role "evidence" :evidence_sha "84b5fc5"}))]
      (is (= "t1" (:task_id r)))
      (is (= {:sha256 (sha-of "/home/u/shot.png") :path (str "/proj/.hive/artifacts/kanban-images/" (sha-of "/home/u/shot.png"))
              :caption "the bug" :role "evidence" :name "shot.png" :mime "image/png" :evidence-sha "84b5fc5"}
             (:attachment r)))
      (is (= "registered" (get-in r [:artifact :status])))))
  (is (not (:isError (call {:command "attach" :task_id "t1" :path "/home/u/two.png"}))))
  (testing "attachments lists both, in order"
    (let [r (body (call {:command "attachments" :task_id "t1"}))]
      (is (= ["shot.png" "two.png"] (mapv :name (:attachments r))))
      (is (= ["evidence" "context"] (mapv :role (:attachments r))))))
  (testing "kanban get lists them (path, caption, role, sha256), never bytes"
    (doseq [g [(body (mk/handle-mem-kanban-get {:task_id "t1"}))
               (body (mk/handle-mem-kanban-get {:task_id "t1" :verbosity "compact"}))]]
      (is (= 2 (count (:attachments g))))
      (is (every? #(every? % [:sha256 :path :role]) (:attachments g)))
      (is (= "the bug" (:caption (first (:attachments g)))))))
  (testing "detach by an 8-char prefix"
    (let [r (body (call {:command "detach" :task_id "t1" :sha256 (subs (sha-of "/home/u/shot.png") 0 8)}))]
      (is (= ["two.png"] (mapv :name (:attachments r))))))
  (testing "the card keeps its other fields"
    (let [g (body (mk/handle-mem-kanban-get {:task_id "t1" :verbosity "compact"}))]
      (is (= ["T" "d" "todo"] [(:title g) (:description g) (:status g)]))
      (is (= ["two.png"] (mapv :name (:attachments g)))))))

(deftest refusals
  (is (:isError (call {:command "attach" :task_id "t1"})) "no path")
  (is (:isError (call {:command "attach" :path "/a.png"})) "no task")
  (is (re-find #"invalid-file" (:text (call {:command "attach" :task_id "t1" :path "/nope.png"}))))
  (is (:isError (call {:command "attach" :task_id "missing" :path "/a.png"})) "no such card")
  (is (:isError (call {:command "detach" :task_id "t1" :sha256 (apply str (repeat 64 "f"))})) "no such record")
  (is (:isError (call {:command "attachments" :task_id "missing"})))
  (testing "without the hive-knowledge addon"
    (ext/deregister! att/store-extension)
    (is (re-find #"not mounted" (:text (call {:command "attach" :task_id "t1" :path "/a.png"}))))))
