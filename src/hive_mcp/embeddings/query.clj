(ns hive-mcp.embeddings.query
  "Embedding the text of a QUERY, shaped with a query template. Stored
   documents never pass here: they are embedded through the provider chain of
   their entry, or `service/embed-for-collection`."
  (:require [hive-mcp.config.core :as global-config]
            [hive-mcp.embeddings.active :as active]
            [hive-mcp.embeddings.protocol :as proto]
            [hive-mcp.embeddings.role :as role]
            [hive-mcp.embeddings.service :as service]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

(defn embed-query-for-collection
  "Embed the query TEXT for COLLECTION-NAME, shaped with TEMPLATE (nil is :raw)
   when the collection's model is one the template was made for, else as given.
   The cache below keys by the text that is embedded, so the vectors of two
   templates never answer for each other. An unknown TEMPLATE fails closed."
  [collection-name template text]
  (service/embed-for-collection
   collection-name
   (role/shape-query (role/template-for-model template (model-for-collection collection-name))
                     text)))

(m/=> embed-query-for-collection
      [:=> [:cat service/Collection [:maybe :keyword] :string] proto/Vector])
