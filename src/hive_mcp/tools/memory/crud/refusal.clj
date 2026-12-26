(ns hive-mcp.tools.memory.crud.refusal
  "Say why a read of an entry came back empty when a sealing addon knows it.

   A row sealed in an enclave the caller cannot open answers as absent (the
   visibility layer hides it on purpose), which agents read as 'lost' or as a
   Milvus fault. The host cannot tell the two apart, so it asks the extension
   registered under `extension-key`: (fn [id]) -> nil, or
   {:enclave \"name\" :next \"how to open it\"}. With no extension, or one that
   answers nil or throws, the plain not-found answer stands."
  (:require [hive-mcp.extensions.delegate :as delegate]
            [hive-mcp.tools.core :as core :refer [mcp-error]]
            [malli.core :as m]
            [taoensso.timbre :as log]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def extension-key
  "Extension key a sealing addon registers its refusal explainer under."
  :memory.entry/refusal)

(def default-next
  "The way to open a sealed entry when the explainer names none."
  "ask the operator to open it with the `cloak` tool (`cloak status` says what to run)")

(defn sealed-explanation
  "Pure: the explanation map when X names an enclave, else nil."
  [x]
  (when (and (map? x) (string? (:enclave x)) (seq (:enclave x)))
    {:enclave (:enclave x)
     :next    (if (and (string? (:next x)) (seq (:next x))) (:next x) default-next)}))

(defn explain
  "The sealed-in-enclave explanation for entry `id`, or nil. Never throws."
  [id]
  (try
    (sealed-explanation
     (delegate/delegate-or-noop extension-key nil [id]))
    (catch Throwable t
      (log/warn "memory refusal explainer failed for" id ":" (ex-message t))
      nil)))

(defn message
  "Pure: the text for entry `id` sealed per `explanation`."
  [id {:keys [enclave next]}]
  (str "memory entry " id " is sealed in enclave " enclave
       " and this session cannot open it (the entry exists; it is not lost); " next))

(defn sealed-response
  "An MCP error saying entry `id` is sealed in an enclave, or nil when no
   extension explains it."
  [id]
  (when-let [why (explain id)]
    (mcp-error (message id why))))

(defn partition-missing
  "Split `ids` (answered as absent) into {:missing [id] :sealed [{:id :enclave :next}]}.
   :sealed is left out when empty."
  [ids]
  (let [rows   (mapv (fn [id] [id (explain id)]) ids)
        sealed (into [] (keep (fn [[id why]] (when why (assoc why :id id)))) rows)
        absent (into [] (keep (fn [[id why]] (when-not why id))) rows)]
    (cond-> {:missing absent}
      (seq sealed) (assoc :sealed sealed))))

(m/=> sealed-explanation [:=> [:cat :any] [:maybe [:map [:enclave :string] [:next :string]]]])
(m/=> explain [:=> [:cat :string] [:maybe [:map [:enclave :string] [:next :string]]]])
(m/=> message [:=> [:cat :string :map] :string])
(m/=> partition-missing [:=> [:cat [:sequential :string]] :map])
(m/=> sealed-response [:=> [:cat :string] [:maybe core/McpResponse]])
