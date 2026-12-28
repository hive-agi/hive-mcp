(ns hive-mcp.embeddings.query
  "Embedding the text of a QUERY, shaped with a query template. Stored
   documents never pass here: they are embedded through the provider chain of
   their entry, or `service/embed-for-collection`."
  (:require [hive-mcp.config.core :as global-config]
            [hive-mcp.embeddings.active :as active]
            [hive-mcp.embeddings.protocol :as proto]
            [hive-mcp.embeddings.role :as role]
            [hive-mcp.embeddings.service :as service]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- model-for-collection
  "Name of the embedding model that serves COLLECTION-NAME, in the order
   `service/get-provider-for` resolves its provider: the collection's own
   config, the configured provider of its dimension, the global provider. Nil
   when nobody can name it."
  [collection-name]
  (if-let [cfg (service/get-collection-config collection-name)]
    (:model cfg)
    (if-let [k (service/provider-key-for-collection collection-name)]
      (get-in (global-config/get-global-config) [:embedder :providers k :model])
      (:model (active/get-embedding-provider-spec)))))

(defonce ^:private noted
  ;; [template collection model applied] of every notice this process logged.
  (atom #{}))

(defn- note-once!
  "Record NOTICE; true for the call that recorded it first."
  [notice]
  (let [[before _] (swap-vals! noted conj notice)]
    (not (contains? before notice))))

(defn- resolve-template
  "The template of a query for COLLECTION-NAME when TEMPLATE is asked for. A
   template other than :raw is logged once per process, collection and
   outcome: at info when it is applied, at warn when the query stays raw."
  [collection-name template]
  (let [model   (model-for-collection collection-name)
        applied (role/template-for-model template model)]
    (when (and (not= :raw (or template :raw))
               (note-once! [template collection-name model applied]))
      (if (= template applied)
        (log/info "memory search query template" template "applied: collection"
                  collection-name "model" model)
        (log/warn "memory search query template" template "NOT applied, query sent as"
                  applied ": collection" collection-name "model"
                  (or model "unknown (nobody can name it)"))))
    applied))

(defn note-unasked!
  "Log at warn, once per process, that a search which asked for TEMPLATE was
   answered and no store has asked this namespace for it: the mounted store
   ignores the :query-template opt, so the query went out as given."
  [template]
  (when (and (not-any? #(= template (first %)) @noted)
             (note-once! [template nil nil nil]))
    (log/warn "memory search query template" template "NOT applied, query sent as :raw:"
              "the mounted memory store ignores :query-template (hive-milvus too old,"
              "or a store without query templates)")))

(m/=> note-unasked! [:=> [:cat :keyword] :nil])

(defn embed-query-for-collection
  "Embed the query TEXT for COLLECTION-NAME, shaped with TEMPLATE (nil is :raw)
   when the collection's model is one the template was made for, else as given.
   The cache below keys by the text that is embedded, so the vectors of two
   templates never answer for each other. An unknown TEMPLATE fails closed."
  [collection-name template text]
  (service/embed-for-collection
   collection-name
   (role/shape-query (resolve-template collection-name template) text)))

(m/=> embed-query-for-collection
      [:=> [:cat service/Collection [:maybe :keyword] :string] proto/Vector])
