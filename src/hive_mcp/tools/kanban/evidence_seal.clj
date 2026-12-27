(ns hive-mcp.tools.kanban.evidence-seal
  "Signed records: who wrote a piece of card evidence, sealed by the server.

   `seal` signs a record together with the thing it speaks about (its basis)
   and answers a text token that a store keeps as it is; `unseal` answers the
   record only for the same domain and basis. A card record is bound to the
   card, the slot it fills and the writer; a memory record to the entry.

   Reuses the spawn signer at $XDG_STATE_HOME/hive-mcp/identity/spawn-signing-key.edn
   (default ~/.local/state), with separate signature domains. Its mode 0600
   does not isolate the key from a same-UID shell. This authenticates writes
   against callers confined to the tools, not callers with access to that
   key or arbitrary store/host access."
  (:require [clojure.edn :as edn]
            [hive-mcp.resilience.swallow :as swallow]
            [malli.core :as m])
  (:import [java.nio.charset StandardCharsets]
           [java.util Base64]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:dynamic *signer*
  "Server signer port. Tests bind this to a throwaway signer."
  (fn [] ((var-get (requiring-resolve 'hive-mcp.agent.identity/*signer*)))))

(def card-domain "hive-mcp/card-evidence/v1")
(def memory-domain "hive-mcp/memory-evidence/v1")

(def max-token-length 8192)

(defn- encode [^bytes bs] (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) bs))
(defn- decode [^String s] (.decode (Base64/getUrlDecoder) s))
(defn- utf8 [^String s] (.getBytes s StandardCharsets/UTF_8))

(defn- printed
  "`x` as EDN text, whatever print limits the caller has bound."
  [x]
  (binding [*print-length* nil *print-level* nil *print-meta* false
            *print-namespace-maps* false *print-readably* true *print-dup* false]
    (pr-str x)))

(defn- message [domain basis body]
  (utf8 (printed [domain basis body])))

(defn seal
  "The token of `record` signed for `basis` in `domain`, or nil when the
   signer cannot sign."
  [domain basis record]
  (swallow/attempt
   (let [body (printed record)]
     (str (encode (utf8 body)) "."
          (encode ((:sign (*signer*)) (message domain basis body)))))))

(defn unseal
  "The record in `token` if the server signed it for `basis` in `domain`,
   else nil. A malformed token, another basis or a missing key answer nil."
  [domain basis token]
  (when (and (string? token) (<= (count token) max-token-length))
    (when-let [[_ record signature] (re-matches #"([A-Za-z0-9_-]+)\.([A-Za-z0-9_-]+)" token)]
      (swallow/attempt
       (let [body (String. ^bytes (decode record) StandardCharsets/UTF_8)]
         (when (true? ((:verify (*signer*)) (message domain basis body) (decode signature)))
           (let [r (edn/read-string body)]
             (when (map? r) r))))))))

(m/=> seal [:=> [:cat :string :any :map] [:maybe :string]])
(m/=> unseal [:=> [:cat :string :any :any] [:maybe :map]])
