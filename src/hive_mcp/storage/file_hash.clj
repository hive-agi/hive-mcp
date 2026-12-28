(ns hive-mcp.storage.file-hash
  "Content hashing for files on disk: SHA-256 of a string, and an
   mtime-keyed hash of a file's contents.

   Kernel code. It reads a file and hashes bytes; it knows nothing about
   discs, the knowledge graph or any store, which is why the kernel may call
   it directly (swarm.coordinator hashes a claimed file at acquire and at
   release to detect a change during the claim). It lived under
   `hive-mcp.knowledge-graph.disc.hash` because its first caller was the disc
   graph; that prefix is a hive-memory extraction target, so the name was a
   filing mistake rather than coupling (lever 20260919135625-54c352a0).

   `hive-mcp.knowledge-graph.disc.hash` is a call-through facade over this
   namespace and dies with the hive-memory extraction."
  (:require [clojure.java.io :as io]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [malli.core :as m])
  (:import [java.security MessageDigest]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn compute-hash
  "Compute SHA-256 hash of content string.
   Returns hex string."
  [content]
  (let [md (MessageDigest/getInstance "SHA-256")
        hash-bytes (.digest md (.getBytes (str content) "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) hash-bytes))))

;; mtime-keyed hash cache
;; Keyed by [path mtime-ms]. Only recomputes hash when file mtime changes.
;; Prevents redundant SHA-256 reads for unchanged files across staleness scans.
(def ^:private hash-cache
  "Cache of {[path mtime-ms] {:hash \"..\" :exists? true}}."
  (atom {}))

(defn clear-hash-cache!
  "Clear the mtime-keyed hash cache. Useful for testing or memory pressure."
  []
  (reset! hash-cache {}))

(defn file-content-hash
  "Read file and compute content hash with mtime-based caching.
   Returns {:hash \"..\" :exists? true} or {:exists? false}.
   Caches by [path mtime], skipping SHA-256 if the file is unchanged since
   the last call."
  [path]
  (let [result (r/guard Exception {:exists? false}
                        (let [file (io/file path)]
                          (if (.exists file)
                            (let [mtime (.lastModified file)
                                  cache-key [path mtime]]
                              (if-let [cached (get @hash-cache cache-key)]
                                cached
                                (let [entry {:hash (compute-hash (slurp file)) :exists? true}]
                                  (swap! hash-cache assoc cache-key entry)
                                  entry)))
                            {:exists? false})))]
    (when-let [err (::r/error (meta result))]
      (log/warn "Failed to hash file" {:path path :error (:message err)}))
    result))

;; Contracts

(def Sha256Hex
  [:re {:gen/schema :string
        :gen/fmap compute-hash}
   #"^[0-9a-f]{64}$"])

(def FileHash
  [:or
   [:map {:closed true} [:hash Sha256Hex] [:exists? [:= true]]]
   [:map {:closed true} [:exists? [:= false]]]])

;; content is `str`-ed first, so any value hashes
(m/=> compute-hash [:=> [:cat :any] Sha256Hex])
(m/=> clear-hash-cache! [:=> [:cat] [:= {} {}]])
;; path is whatever io/file accepts; nil and absent paths read {:exists? false}
(m/=> file-content-hash [:=> [:cat :any] FileHash])
