(ns hive-mcp.embeddings.role
  "Pure, revisioned text shaping for retrieval queries and stored documents.
   Shaping happens before the provider port; no embedding provider needs to
   know about query/document roles. A DOCUMENT template revision must be
   included in the embedding-space identity before a non-raw template is
   enabled. The query template of memory search (`memory-search.query-template`)
   changes no stored vector, so it is not part of that identity; it applies
   only to the models it was made for (`template-for-model`)."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def qwen-retrieval-instruction
  "Given a memory search query, retrieve stored memory passages relevant to the query")

(def TemplateSpec
  "A template revision, bare or under :template; nil means :raw. Unknown
   revisions are admitted and fail closed in the body."
  [:or [:maybe :keyword] [:map [:template {:optional true} [:maybe :keyword]]]])

(defn shape-query
  "Shape query TEXT according to SPEC (:template revision or revision keyword).
   Nil/:raw preserves the original bytes; unknown revisions fail closed."
  [spec text]
  (let [revision (if (map? spec) (:template spec) spec)]
    (case (or revision :raw)
      :raw text
      :qwen3-retrieval-v1
      (str "Instruct: " qwen-retrieval-instruction "\nQuery: " text)
      (throw (ex-info "Unknown query template revision"
                      {:template revision :role :query})))))

(def query-templates
  "Query template revision -> predicate over the embedding model names it was
   made for."
  {:raw                any?
   :qwen3-retrieval-v1 (fn [model]
                         (let [m (str/lower-case (str model))]
                           (and (str/includes? m "qwen3")
                                (str/includes? m "embed"))))})

(def QueryTemplate
  "A query template revision `shape-query` knows."
  (into [:enum] (sort (keys query-templates))))

(defn template-for-model
  "TEMPLATE (nil is :raw) when it was made for the embedding model named
   MODEL, else :raw. A nil MODEL, one nobody can name, takes only :raw. An
   unknown TEMPLATE fails closed."
  [template model]
  (let [t    (or template :raw)
        for? (or (get query-templates t)
                 (throw (ex-info "Unknown query template revision"
                                 {:template t :role :query
                                  :known (vec (sort (keys query-templates)))})))]
    (if (for? model) t :raw)))

(m/=> template-for-model [:=> [:cat [:maybe :keyword] [:maybe :string]] QueryTemplate])

(def default-intent
  "Retrieval intent used when a search names none."
  :memory/recall)

(def intent-instructions
  "Qwen3 query-side task descriptions keyed by RETRIEVAL INTENT (what the
   search call is for), never by the stored entry's type. English only.
   They describe the task; none prescribes a ranking."
  {:memory/recall
   (str "Given a software engineer's question about a system they maintain, "
        "retrieve engineering memories - incidents, decisions, conventions, "
        "principles, postmortems - that answer it.")
   :memory/incident
   (str "Given an error message, stack trace, or symptom, retrieve prior incident "
        "reports and diagnostic recipes describing the same failure and its fix.")
   :memory/convention
   (str "Given a description of a coding task, retrieve the team's conventions, "
        "axioms, and principles that constrain how it must be done.")
   :memory/decision
   "Given a design question, retrieve prior architectural decisions and their rationale."})

(defn intent-instruction
  "The instruction for INTENT (keyword or \"ns/name\" string); nil selects
   `default-intent`. An unknown intent fails closed."
  [intent]
  (let [k (cond (nil? intent)    default-intent
                (keyword? intent) intent
                :else            (keyword intent))]
    (or (get intent-instructions k)
        (throw (ex-info "Unknown retrieval intent"
                        {:intent intent :known (vec (keys intent-instructions))})))))

(defn shape-query-for-intent
  "Shape query TEXT with the Qwen3 instruction for INTENT:
   \"Instruct: <task>\\nQuery: <text>\". Query side only; documents are
   embedded raw through `shape-document`, which takes no intent."
  [intent text]
  (str "Instruct: " (intent-instruction intent) "\nQuery: " text))

(m/=> intent-instruction [:=> [:cat [:maybe [:or :keyword :string]]] :string])

(m/=> shape-query-for-intent [:=> [:cat [:maybe [:or :keyword :string]] :string] :string])

(m/=> shape-query [:=> [:cat TemplateSpec :string] :string])

(defn shape-document
  "Serialize ENTRY for a backend's document role. :raw/:content-only
   serialize content alone (including structured JSON content); :metadata-envelope
   mirrors the Chroma Type/Tags/Content document format. The caller chooses
   the mode explicitly so existing indexed vectors are never rewritten."
  [spec {:keys [content type tags]}]
  (let [revision (if (map? spec) (:template spec) spec)
        serialized (if (string? content) content (json/write-str content))]
    (case (or revision :raw)
      (:raw :content-only) serialized
      :metadata-envelope
      (str "Type: " type "\n"
           (when (seq tags) (str "Tags: " (str/join ", " tags) "\n"))
           "Content: " serialized)
      (throw (ex-info "Unknown document template revision"
                      {:template revision :role :document})))))

;; Non-string content is JSON-serialized, so content is open.
(m/=> shape-document [:=> [:cat TemplateSpec
                           [:map
                            [:content :any]
                            [:type {:optional true} :any]
                            [:tags {:optional true} [:maybe [:sequential :any]]]]]
                      :string])
