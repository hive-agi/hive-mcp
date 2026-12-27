(ns hive-mcp.tools.memory.crud.refusal-test
  "A read refused because the entry is sealed in an enclave names the enclave
   and the way to open it; it never answers 'not found'. Fake stores only."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.data.json :as json]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.test-support.registry-isolation :as isolation]
            [hive-mcp.tools.memory.crud.refusal :as refusal]
            [hive-mcp.tools.memory.crud.retrieve :as retrieve]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defrecord MapStore [entries]
  mem-proto/IMemoryStore
  (connect! [_ _] nil)
  (disconnect! [_] nil)
  (connected? [_] true)
  (health-check [_] {:healthy? true})
  (add-entry! [_ _] nil)
  (get-entry [_ id] (get entries id))
  (update-entry! [_ id _] (get entries id))
  (delete-entry! [_ _] nil)
  (query-entries [_ _] [])
  (search-similar [_ _ _] [])
  (supports-semantic-search? [_] false)
  (cleanup-expired! [_] nil)
  (entries-expiring-soon [_ _ _] nil)
  (find-duplicate [_ _ _ _] nil)
  (store-status [_] {:configured? true})
  (reset-store! [_] nil))

(defn- with-fakes
  "Run F with an empty fake store and, when EXPLAINER is given, registered
   under the refusal extension key; the key is always cleared afterwards."
  [explainer f]
  (isolation/with-restored-store-registry
    (fn []
      (mem-proto/register-store! :default (->MapStore {"here" {:id "here" :type "note" :content "x" :tags []}}))
      (mem-proto/register-store! :kanban (->MapStore {}))
      (try
        (when explainer (ext/register! refusal/extension-key explainer))
        (f)
        (finally (ext/deregister! refusal/extension-key))))))

(def ^:private sealed-in-private
  (fn [id] (when (= id "hidden") {:enclave "private" :next "ask the operator to run `cloak on`"})))

(deftest sealed-explanation-is-pure
  (is (= {:enclave "e" :next "n"} (refusal/sealed-explanation {:enclave "e" :next "n"})))
  (is (= refusal/default-next (:next (refusal/sealed-explanation {:enclave "e"}))))
  (is (nil? (refusal/sealed-explanation nil)))
  (is (nil? (refusal/sealed-explanation {:enclave ""})))
  (is (nil? (refusal/sealed-explanation {:enclave :not-a-string}))))

(deftest explain-is-safe
  (with-fakes (fn [_] (throw (ex-info "boom" {}))) #(is (nil? (refusal/explain "x"))))
  (with-fakes nil #(is (nil? (refusal/explain "x")))))

(deftest get-full-names-the-enclave
  (with-fakes sealed-in-private
    (fn []
      (let [r (retrieve/handle-get-full {:id "hidden"})]
        (is (:isError r))
        (is (re-find #"sealed in enclave private" (:text r)))
        (is (re-find #"cloak on" (:text r)))
        (is (not (re-find #"not found" (:text r)))))
      (testing "a genuinely absent id stays not-found"
        (is (re-find #"Entry not found" (:text (retrieve/handle-get-full {:id "ghost"})))))
      (testing "a readable entry is unchanged"
        (is (re-find #"\"x\"|x" (:text (retrieve/handle-get-full {:id "here"}))))))))

(deftest get-metadata-names-the-enclave
  (with-fakes sealed-in-private
    (fn []
      (is (re-find #"sealed in enclave private" (:text (retrieve/handle-get-metadata {:id "hidden"}))))
      (is (re-find #"Entry not found: ghost" (:text (retrieve/handle-get-metadata {:id "ghost"})))))))

(deftest update-tags-names-the-enclave
  (with-fakes sealed-in-private
    (fn []
      (is (re-find #"sealed in enclave private" (:text (retrieve/handle-update-tags {:id "hidden" :tags ["t"]})))))))

(deftest batch-get-separates-sealed-from-missing
  (with-fakes sealed-in-private
    (fn []
      (let [a (json/read-str (:text (retrieve/handle-batch-get {:ids ["here" "hidden" "ghost"]}))
                             :key-fn keyword)]
        (is (= ["here"] (mapv :id (:entries a))))
        (is (= ["ghost"] (:missing a)))
        (is (= [{:id "hidden" :enclave "private" :next "ask the operator to run `cloak on`"}]
               (:sealed a)))))))

(deftest no-extension-keeps-the-plain-answer
  (with-fakes nil
    (fn []
      (is (re-find #"Entry not found" (:text (retrieve/handle-get-full {:id "hidden"}))))
      (let [a (json/read-str (:text (retrieve/handle-batch-get {:ids ["hidden"]})) :key-fn keyword)]
        (is (= ["hidden"] (:missing a)))
        (is (not (contains? a :sealed)))))))
