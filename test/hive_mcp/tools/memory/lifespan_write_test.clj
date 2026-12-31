(ns hive-mcp.tools.memory.lifespan-write-test
  "Changing how long an entry lives changes no text, so it needs no embedding
   (eight promotes in a row had failed with \"Embedding
   chain ran out of time\")."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.events.write-events :as write-events]
            [hive-mcp.test.stub.memory-store :as stub]
            [hive-mcp.tools.memory.lifecycle :as lifecycle]
            [hive-spi.memory.ports :as ports]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each stub/with-stub-store)

(def ^:private entry
  {:id "e1" :type "note" :content "text" :tags ["t"] :duration "medium"})

(defn- install-with-metadata! []
  (let [inner (stub/->stub [entry])
        store (reify
                ports/IMemoryStore
                (get-entry [_ id] (ports/get-entry inner id))
                (update-entry! [_ _ _]
                  (throw (ex-info "Embedding chain ran out of time" {})))
                ports/IMemoryStoreMetadataWrite
                (update-metadata! [_ id u] (ports/update-metadata! inner id u)))]
    (stub/install! store)
    inner))

(defn- body [r] (json/read-str (:text r) :key-fn keyword))

(deftest a-lifespan-change-never-embeds
  (doseq [[label call expected]
          [["promote" #(lifecycle/handle-promote {:id "e1"}) "long"]
           ["demote" #(lifecycle/handle-demote {:id "e1"}) "short"]
           ["set-duration" #(lifecycle/handle-set-duration {:id "e1" :duration "long"}) "long"]]]
    (testing label
      (let [inner (install-with-metadata!)
            r     (call)]
        (is (not (:isError r)) (:text r))
        (is (= expected (when-not (:isError r) (:duration (body r)))))
        (is (= expected (:duration (ports/get-entry inner "e1"))))
        (is (= "text" (:content (ports/get-entry inner "e1"))))))))

(deftest a-store-without-metadata-writes-still-works
  (stub/install! (stub/->observing (stub/->stub [entry])))
  (is (= "long" (:duration (body (lifecycle/handle-promote {:id "e1"}))))))

(defn- install-refusing! []
  (stub/install! (reify
                   ports/IMemoryStore
                   (get-entry [_ _] entry)
                   ports/IMemoryStoreMetadataWrite
                   (update-metadata! [_ _ _]
                     {:success? false :error :store/down :message "store is down"}))))

(deftest a-refused-write-is-not-reported-as-a-promotion
  (install-refusing!)
  (let [r (lifecycle/handle-promote {:id "e1"})]
    (is (:isError r))
    (is (str/includes? (str (:text r)) "store is down"))))

(defn- announced
  "[id fields] of every write announced while `f` runs."
  [f]
  (let [seen (atom [])]
    (write-events/register-listener! ::seen #(swap! seen conj [(:id %) (set (:fields %))]))
    (try (f) @seen
         (finally (write-events/unregister-listener! ::seen)))))

(deftest a-lifespan-change-is-announced-once-and-only-when-it-happened
  (doseq [[label call] [["promote" #(lifecycle/handle-promote {:id "e1"})]
                        ["demote" #(lifecycle/handle-demote {:id "e1"})]
                        ["set-duration" #(lifecycle/handle-set-duration {:id "e1" :duration "long"})]]]
    (testing label
      (install-with-metadata!)
      (is (= [["e1" #{:duration :expires}]] (announced call)) "written through the metadata port")
      (install-refusing!)
      (is (= [] (announced call)) "the store refused it"))))
