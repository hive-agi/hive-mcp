(ns hive-mcp.embeddings.boot
  "Boot step that wires embeddings: the Chroma connection, the EmbeddingService
   and the per-collection provider routing.

   This is MEMORY DOMAIN work, not kernel work: every name it touches is a
   vector store or an embedding provider, and a build with no memory domain
   has nothing to configure. It used to sit in `hive-mcp.server.init`, which
   is why the kernel required chroma.core and three embeddings namespaces.

   The kernel now keeps only the entry point (`server.init/init-embedding-provider!`),
   which runs whatever contributed the `:embeddings` boot step: this namespace
   while it ships inside core (declared in
   resources/hive-mcp/boot-contributions.edn), the hive-memory addon at
   `initialize!` afterwards. With nobody contributing, boot skips the step and
   says so, which is what a kernel-only build should do."
  (:require [hive-mcp.embeddings.active :as active]
            [hive-mcp.config.core :as global-config]
            [hive-mcp.dns.result :as result]
            [hive-mcp.embeddings.config :as embedding-config]
            [hive-mcp.embeddings.host-services :as host-services]
            [hive-mcp.embeddings.ollama :as ollama]
            [hive-mcp.embeddings.service :as embedding-service]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn init-embedding-provider!
  "Initialize embedding providers for semantic memory search.

  Sets up (the vector-store connection is each backend addon's own):
  1. (none: Chroma moved to the hive-chroma addon)
  2. EmbeddingService (per-collection routing)
  3. Per-collection embedding configuration:
     - hive-mcp-memory  : Ollama
     - hive-mcp-presets : OpenRouter when configured, else Ollama
     - hive-mcp-plans   : OpenRouter when configured, else Ollama
     - hive-ingest      : OpenRouter when configured
  4. Global fallback provider (Ollama)

  Configuration precedence:
  1. ~/.config/hive-mcp/config.edn :embeddings section
  2. ~/.config/hive-mcp/config.edn :services / :secrets sections
  3. Environment variables (OLLAMA_HOST, OPENROUTER_API_KEY, etc.) as fallback
  4. Built-in endpoint defaults (hosts only). Embedding models have no default:
     embeddings.ollama.model / embeddings.openrouter.model must be set, and a
     missing one is logged as an error naming the key.

  Optional opts :ollama-provider-fn is the provider-factory seam for the
  global fallback (default `ollama/->provider`, whose constructor probes
  <host>/api/tags over HTTP)."
  [& [{:keys [ollama-provider-fn] :or {ollama-provider-fn ollama/->provider}}]]
  ;; Publish the host services backend addons consume (hive-spi
  ;; vector.host-services) first: it needs no config, and a backend whose
  ;; initialize! runs after this step must find them even when the rest of
  ;; the wiring below fails.
  (result/rescue-log "register host services" nil (host-services/register!))
  (result/rescue-log "init-embedding-provider!" false
    ;; Load global config to get :embeddings section
                 (let [cfg (global-config/get-global-config)
                       embed-cfg (get cfg :embeddings {})
                       ollama-cfg (get embed-cfg :ollama {})
                       openrouter-cfg (get embed-cfg :openrouter {})]

      ;; No vector-store connection is configured here: each backend addon
      ;; (hive-chroma, hive-milvus, hive-qdrant) owns its own endpoint.

      ;; Initialize EmbeddingService for per-collection routing
                   (embedding-service/init!)

      ;; Ollama host from :embeddings > :services > env vars > default endpoint.
      ;; Embedding models come from :embeddings only; there is no default model.
                   (let [ollama-host (or (:host ollama-cfg)
                                         (global-config/get-service-value :ollama :host
                                                                          :env "OLLAMA_HOST"
                                                                          :default "http://localhost:11434"))
                         ollama-model (:model ollama-cfg)
                         openrouter-key? (boolean (global-config/get-secret :openrouter-api-key))
                         openrouter-model (when openrouter-key? (:model openrouter-cfg))
                         ollama-emb-cfg (when ollama-model
                                          (result/rescue nil
                                                         (embedding-config/ollama-config {:host ollama-host :model ollama-model})))
                         configure-ollama! (fn [collection]
                                             (when ollama-emb-cfg
                                               (result/rescue nil
                                                              (embedding-service/configure-collection! collection ollama-emb-cfg))))
                         configure-openrouter! (fn [collection]
                                                 (boolean
                                                  (and openrouter-model
                                                       (result/rescue false
                                                                      (embedding-service/configure-collection!
                                                                       collection
                                                                       (embedding-config/openrouter-config {:model openrouter-model}))
                                                                      true))))]

                     (when-not ollama-model
                       (log/error "No Ollama embedding model configured: set embeddings.ollama.model"
                                  "(hive config set embeddings.ollama.model <model-id>)."
                                  "Ollama-backed collections and the global fallback provider are left unconfigured."))
                     (when (and openrouter-key? (not openrouter-model))
                       (log/error "OPENROUTER_API_KEY is set but no OpenRouter embedding model is configured:"
                                  "set embeddings.openrouter.model (hive config set embeddings.openrouter.model <model-id>)."
                                  "OpenRouter-backed collections fall back to Ollama."))

        ;; Memory collection: Ollama
        ;; Presets collection: OpenRouter when configured, else Ollama
        ;; Plans collection: OpenRouter when configured, else Ollama with a truncation warning
        ;; Ingest collection: OpenRouter when configured
                     (doseq [{:keys [collection primary] :as spec} embedding-config/collection-provider-specs]
                       (let [openrouter-success? (when (= primary :openrouter)
                                                   (configure-openrouter! collection))
                             {:keys [provider message level]}
                             (embedding-config/collection-route spec openrouter-success?)]
                         (when (and (= provider :ollama) (not openrouter-success?))
                           (configure-ollama! collection))
                         (case level
                           :info (log/info message)
                           :warn (log/warn message)
                           nil)))

        ;; Global fallback provider (Ollama), only with a configured model
                     (when ollama-model
                       (active/set-embedding-provider! (ollama-provider-fn {:host ollama-host :model ollama-model})
                                                       {:impl :ollama :host ollama-host :model (str ollama-model)})
                       (log/info "Global fallback embedding provider: Ollama at" ollama-host))

                     (log/info "Embedding config from config.edn:" {:ollama-host ollama-host
                                                                    :ollama-model ollama-model
                                                                    :openrouter-model openrouter-model})
                     (log/info "EmbeddingService status:" (embedding-service/status))
                     true))))

;; rescue-log answers false on any failure; success answers true.
(m/=> init-embedding-provider!
      [:=> [:cat [:? [:map [:ollama-provider-fn {:optional true} ifn?]]]] :boolean])
