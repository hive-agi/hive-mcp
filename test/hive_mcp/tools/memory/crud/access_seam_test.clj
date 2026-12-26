(ns hive-mcp.tools.memory.crud.access-seam-test
  "The :memory.entry/accessed extension seam on `memory get`: it fires once
   per read of an existing entry, does nothing without a handler, and a
   failing handler never fails the read. The host writes nothing on the read."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.memory.crud.retrieve :as retrieve]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.test-support.registry-isolation :as isolation]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private writes (atom []))

(defrecord MapStore [entries]
  mem-proto/IMemoryStore
  (connect! [_ _] nil)
  (disconnect! [_] nil)
  (connected? [_] true)
  (health-check [_] {:healthy? true})
  (add-entry! [_ _] nil)
  (get-entry [_ id] (get entries id))
  (update-entry! [_ id updates] (swap! writes conj [id updates]) (get entries id))
  (delete-entry! [_ _] nil)
  (query-entries [_ _] [])
  (search-similar [_ _ _] [])
  (supports-semantic-search? [_] false)
  (cleanup-expired! [_] nil)
  (entries-expiring-soon [_ _ _] nil)
  (find-duplicate [_ _ _ _] nil)
  (store-status [_] {:configured? true})
  (reset-store! [_] nil))

(def ^:private entry
  {:id "e1" :type "note" :content "real" :tags ["t"] :project-id "origin-project"})

(defn- with-store-and-handler
  "Run F with a one-entry store in the default slot and HANDLER (or none)
   registered under the access key; restore both afterwards."
  [handler f]
  (isolation/with-restored-store-registry
    (fn []
      (mem-proto/register-store! :default (->MapStore {"e1" entry}))
      (mem-proto/register-store! :kanban (->MapStore {}))
      (when handler (ext/register! retrieve/access-extension-key handler))
      (try (f)
           (finally (ext/deregister! retrieve/access-extension-key))))))

(deftest the-announcement-is-pure-and-names-both-projects
  (is (= {:id "e1" :tags ["t"] :entry-project-id "origin-project"
          :accessing-project-id "reader" :directory "/r"}
         (retrieve/access-announcement entry "reader" "/r"))))

(deftest a-read-announces-the-entry-once
  (reset! writes [])
  (let [seen (atom [])]
    (with-store-and-handler (fn [a] (swap! seen conj a) :ignored)
      (fn []
        (let [answer (retrieve/handle-get-full {:id "e1" :directory "/tmp"})]
          (is (re-find #"real" (:text answer)) "the entry is still answered"))
        (testing "absent entries announce nothing"
          (retrieve/handle-get-full {:id "ghost"}))))
    (is (= 1 (count @seen)))
    (is (= {:id "e1" :entry-project-id "origin-project" :directory "/tmp"}
           (select-keys (first @seen) [:id :entry-project-id :directory])))
    (is (contains? (first @seen) :accessing-project-id))
    (is (= [] @writes) "the host writes nothing on the read path")))

(deftest no-handler-is-a-no-op
  (reset! writes [])
  (with-store-and-handler nil
    (fn []
      (is (re-find #"real" (:text (retrieve/handle-get-full {:id "e1"}))))))
  (is (= [] @writes)))

(deftest a-failing-handler-does-not-fail-the-read
  (with-store-and-handler (fn [_] (throw (ex-info "extension failure" {})))
    (fn []
      (let [answer (retrieve/handle-get-full {:id "e1"})]
        (is (not (:isError answer)))
        (is (re-find #"real" (:text answer)))))))
