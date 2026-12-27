(ns hive-mcp.tools.memory.crud.content-path-test
  "content_path reads a plain file into :content and never seals. Temp files
   and fake stores only."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.test-support.registry-isolation :as isolation]
            [hive-mcp.tools.consolidated.memory :as consolidated]
            [hive-mcp.tools.memory.crud :as crud]
            [hive-mcp.tools.memory.crud.content-path :as cp])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- tmp-file
  "A temp file holding BYTES (string or byte array); returns its absolute path."
  [content]
  (let [p (Files/createTempFile "content-path-test" ".txt" (make-array FileAttribute 0))]
    (Files/write p (if (string? content) (.getBytes ^String content "UTF-8") ^bytes content)
                 (make-array java.nio.file.OpenOption 0))
    (.toFile p)
    (.deleteOnExit (.toFile p))
    (str p)))

(deftest reads-the-file-as-content
  (let [path (tmp-file "line one\n(?i)\\bsecret\\b\nünïcode ✓\n")
        {:keys [ok error]} (cp/resolve-params {:type "note" :content_path path :tags ["a"]})]
    (is (nil? error))
    (is (= "line one\n(?i)\\bsecret\\b\nünïcode ✓\n" (:content ok)) "verbatim, trailing newline kept")
    (is (not (contains? ok :content_path)))
    (is (not (contains? ok :sealed)) "never marks the write sealed")
    (is (= ["a"] (:tags ok)))))

(deftest no-content-path-is-untouched
  (let [p {:type "note" :content "x"}]
    (is (= {:ok p} (cp/resolve-params p)))))

(deftest refusals
  (testing "relative, missing, directory, blank, wrong type"
    (is (re-find #"absolute" (:error (cp/resolve-params {:content_path "rel/x.txt"}))))
    (is (re-find #"not a regular file" (:error (cp/resolve-params {:content_path "/no/such/file-xyz"}))))
    (is (re-find #"not a regular file" (:error (cp/resolve-params {:content_path (System/getProperty "java.io.tmpdir")}))))
    (is (re-find #"non-blank" (:error (cp/resolve-params {:content_path "  "}))))
    (is (re-find #"non-blank" (:error (cp/resolve-params {:content_path 42})))))
  (testing "exclusive with every other content source"
    (let [path (tmp-file "x")]
      (doseq [k [:content :content_file :find :replace]]
        (is (re-find (re-pattern (name k))
                     (:error (cp/resolve-params {:content_path path k "y"})))
            (str "clashes with " k)))
      (is (:ok (cp/resolve-params {:content_path path :content ""})) "a blank :content is no source")))
  (testing "invalid UTF-8"
    (is (re-find #"UTF-8" (:error (cp/resolve-params {:content_path (tmp-file (byte-array [(unchecked-byte 0xC3) (unchecked-byte 0x28)]))})))))
  (testing "over the size limit"
    (with-redefs [cp/max-bytes 4]
      (is (re-find #"over 4 bytes" (:error (cp/resolve-params {:content_path (tmp-file "12345")})))))))

(deftest guard-refuses-before-the-handler-runs
  (let [calls (atom [])
        h     (cp/guard (fn [p] (swap! calls conj p) {:type "text" :text "ran"}))]
    (testing "refusal"
      (let [r (h {:content_path "rel.txt"})]
        (is (:isError r))
        (is (re-find #"Nothing was written" (:text r)))
        (is (empty? @calls))))
    (testing "resolution"
      (is (= "ran" (:text (h {:content_path (tmp-file "body")}))))
      (is (= [{:content "body"}] @calls)))
    (testing "no content_path passes straight through"
      (reset! calls [])
      (h {:content "c"})
      (is (= [{:content "c"}] @calls)))))

(def ^:private writes (atom []))

(defrecord RecStore [entries]
  mem-proto/IMemoryStore
  (connect! [_ _] nil)
  (disconnect! [_] nil)
  (connected? [_] true)
  (health-check [_] {:healthy? true})
  (add-entry! [_ _] nil)
  (get-entry [_ id] (get entries id))
  (update-entry! [_ id updates]
    (swap! writes conj [id updates])
    (merge (get entries id) updates))
  (delete-entry! [_ _] nil)
  (query-entries [_ _] [])
  (search-similar [_ _ _] [])
  (supports-semantic-search? [_] false)
  (cleanup-expired! [_] nil)
  (entries-expiring-soon [_ _ _] nil)
  (find-duplicate [_ _ _ _] nil)
  (store-status [_] {:configured? true})
  (reset-store! [_] nil))

(deftest edit-stores-the-file-text-unsealed
  (reset! writes [])
  (isolation/with-restored-store-registry
    (fn []
      (mem-proto/register-store! :default (->RecStore {"e1" {:id "e1" :type "note" :content "old" :tags []}}))
      (mem-proto/register-store! :kanban (->RecStore {}))
      (let [path (tmp-file "new text from a file")
            r    (crud/handle-edit {:id "e1" :content_path path})]
        (is (not (:isError r)) (:text r))
        (is (= [["e1" "new text from a file"]]
               (mapv (fn [[id u]] [id (:content u)]) @writes)))
        (is (not-any? #(contains? (second %) :sealed) @writes)))
      (testing "a refused path writes nothing"
        (reset! writes [])
        (is (:isError (crud/handle-edit {:id "e1" :content_path "rel.txt"})))
        (is (empty? @writes))))))

(deftest memory-tool-advertises-content-path
  (let [props (get-in consolidated/tool-def [:inputSchema :properties])]
    (is (= "string" (get-in props ["content_path" :type])))
    (is (str/includes? (get-in props ["content_path" :description]) "never sealed"))))
