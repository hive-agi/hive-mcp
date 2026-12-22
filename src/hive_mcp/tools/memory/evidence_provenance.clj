(ns hive-mcp.tools.memory.evidence-provenance
  "Server-issued provenance for the run spine. Store the signed record in a
   tag because the common memory store projection preserves tags, not new
   top-level fields. Ordinary agent attribution tags are not authentication.

   Reuses the spawn signer at $XDG_STATE_HOME/hive-mcp/identity/spawn-signing-key.edn
   (default ~/.local/state), with a separate signature domain. Its mode 0600
   does not isolate the key from a same-UID shell. This authenticates writes
   against callers confined to the tools, not callers with access to that
   key or arbitrary store/host access."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-mcp.context.request :as request]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.tools.kanban.triple-attest :as attest]
            [malli.core :as m])
  (:import [java.nio.charset StandardCharsets]
           [java.util Base64]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private prefix "hive-evidence-writer:v1:")
(def ^:private domain "hive-mcp/memory-evidence/v1\n")

(defn- evidence-tag? [tag]
  (and (string? tag) (some #(str/starts-with? tag %) ["check:" "sha:" "stamp:"])))

(defn- binding-data [{:keys [id project-id content tags]}]
  ;; Sign the stored text itself, not caller/import-supplied hash metadata.
  (let [evidence (into (sorted-set) (filter evidence-tag?) tags)]
    (when (and (string? id) (not (str/blank? id)) (string? content)
               (some #(re-matches #"check:\S+" %) evidence)
               (some #(re-matches #"sha:\S+" %) evidence))
      [id (or project-id "") content (vec evidence)])))

(defn- encode [^bytes bs] (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) bs))
(defn- decode [^String s] (.decode (Base64/getUrlDecoder) s))
(defn- utf8 [^String s] (.getBytes s StandardCharsets/UTF_8))

(def ^:dynamic *signer*
  "Server signer port. Tests bind this to a throwaway signer."
  (fn [] ((var-get (requiring-resolve 'hive-mcp.agent.identity/*signer*)))))

(defn strip-records
  "Do not accept caller-supplied writer records on new adds or imports."
  [tags]
  (remove #(and (string? %) (str/starts-with? % prefix)) tags))

(m/=> strip-records [:=> [:cat [:maybe [:sequential :any]]] [:sequential :any]])

(defn mint-tag
  "Capture a record from the verified request only, for its new evidence
   entry. The signature covers the id, project, source text, every check,
   sha and stamp tag, and the writer record (including lineage)."
  [entry]
  (when-let [id (request/current-verified-caller-id)]
    (when-let [basis (binding-data entry)]
      (let [writer (attest/writer-record id)]
        (when (attest/verified-writer? writer)
          (swallow/attempt
           (let [body (pr-str writer)
                 bytes (utf8 (str domain (pr-str basis) "\n" body))]
             (str prefix (encode (utf8 body)) "." (encode ((:sign (*signer*)) bytes))))))))))

(m/=> mint-tag [:=> [:cat [:maybe :map]] [:maybe :string]])

(defn verified-writer
  "Return a writer record only if the stored signature and the entry's
   current identity, source text and evidence tags all agree. Missing,
   ambiguous or malformed records fail closed."
  [entry]
  (when-let [basis (binding-data entry)]
    (let [[tag & others] (filter #(and (string? %) (str/starts-with? % prefix)) (:tags entry))]
      (when (and tag (not (seq others)) (<= (count tag) 4096))
        (swallow/attempt
         (when-let [[_ record signature] (re-matches #"([A-Za-z0-9_-]+)\.([A-Za-z0-9_-]+)"
                                                     (subs tag (count prefix)))]
           (let [body (String. ^bytes (decode record) StandardCharsets/UTF_8)
                 bytes (utf8 (str domain (pr-str basis) "\n" body))]
             (when (true? ((:verify (*signer*)) bytes (decode signature)))
               (let [writer (edn/read-string body)]
                 (when (attest/verified-writer? writer) writer))))))))))

(m/=> verified-writer [:=> [:cat [:maybe :map]] [:maybe :map]])
