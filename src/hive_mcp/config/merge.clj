(ns hive-mcp.config.merge
  "Pure config transformations — no IO, no atoms, no logging.
   Collect/Promote layer: defaults, deep-merge, key-path parsing."
  (:require [clojure.string :as str]
            [hive-mcp.agent.provider.model :as model]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Defaults
;; =============================================================================

(def default-kg-backend
  "Canonical default KG backend. Referenced by config defaults and connection fallback."
  :datahike)

(def default-secret-slots
  "One nil-valued slot per secret key the seeded providers name.
   Derived, so a provider added to the seed cannot arrive without its slot."
  (into {} (comp (keep :secret-key) (map (fn [k] [k nil])))
        (vals model/seed-registry)))

(def default-transports
  "Shipped TransportChain config, one entry per capability port. A port entry
   is merged over :defaults; a user :chain vector replaces the shipped one."
  {:defaults   {:retry             {:attempts 3 :backoff-ms [200 1000 5000]}
                :probe-interval-ms 30000
                :sticky?           true}
   :delivery   {:chain [:nats-inbox :tmux :headless-ling :emacs :hivemind-shout]}
   :events     {:chain [:nats :local-channel]
                :retry {:attempts 1 :backoff-ms [0]}
                :probe-interval-ms 5000}
   :spawn      {:chain [:headless :tmux :vterm]}
   :repl       {:chain [:headless-nrepl :emacs-cider]}
   ;; Emacs is a vessel, never a requirement: the head is plain git (hive-git
   ;; on the CLI), so every verb runs with no Emacs daemon and no wait on one;
   ;; the editor is an optional enhancement for the ops it alone can run.
   :git-editor {:chain [:hive-git :emacs]}
   ;; a dispatch starts an agent and is not idempotent: one attempt per adapter
   :task-dispatch {:chain [:hive-agent-swarm :local-headless]
                   :retry {:attempts 1 :backoff-ms [0]}}})

(def default-config
  "Default configuration. Used as base — user config.edn is deep-merged on top."
  {:project-roots []
   ;; MCP tool-surface shaping. Two complementary knobs:
   ;;   :visible  — allowlist of tool-root names that stay in tools/list.
   ;;               Tools NOT listed here are marked :deprecated (hidden from
   ;;               discovery, still callable via tools/call → back-compat).
   ;;               nil/absent ⇒ no gating (legacy behavior).
   ;;   :absorbed — denylist of addon tool names dropped from standalone
   ;;               roots in get-base-tools (folded as subcommands instead).
   ;; The "neat 9": the 8 substrate generators (the classifier-kernel partition
   ;; f: tool → primary substrate) + `multi`, the universal batch/DSL spine.
   ;;   substrates: fs code memory project swarm git emacs web
   ;; auth + events are cross-cutting, NOT substrate generators — folded out of
   ;; the visible surface (gate-hidden, still callable by name). Likewise the
   ;; folded roots preset/migrate_kanban/transcript are re-exposed as subdomains
   ;; of swarm/project and stay gated-hidden here for back-compat.
   :tool-roots {:visible #{"fs" "code" "memory" "project" "swarm"
                           "git" "emacs" "web" "multi"}
                :absorbed []}
   :defaults {:kg-backend default-kg-backend
              :hot-reload false
              :presets-path nil}
   :project-overrides {}
   :parent-rules []
   :memory {:default-store :chroma
            ;; Kanban-store routing toggle. Decouples kanban from the
            ;; :default slot so it can be served by a dedicated qdrant
            ;; collection (sub-10ms tag-filtered queries). Values:
            ;;   :default    — kanban reads/writes go through :default
            ;;                 (current milvus path; backward compat).
            ;;   :dual-read  — read :kanban first, fall back to :default
            ;;                 on miss. Writes fan out to both for soak.
            ;;   :kanban     — read+write only the :kanban slot.
            ;; Cutover sequence: :default → migrate → :dual-read →
            ;; :kanban. Each flip is config-only; no code change.
            :kanban-store  :default
            :routes {:decision    :chroma
                     :snippet     :chroma
                     :preference  :chroma
                     :pattern     :chroma
                     :system      :chroma
                     :context     :chroma
                     :reflection  :chroma
                     :note        :chroma}
            ;; Routes can also be maps for dual-write scenarios:
            ;; :snippet {:primary :milvus :projection :chroma}
            :stores {:chroma {:addon :hive-chroma
                              :host "localhost"
                              :port 8000}
                     ;; Example: Milvus store (uncomment to enable)
                     ;; :milvus {:addon :hive-milvus
                     ;;          :host "localhost"
                     ;;          :port 19530
                     ;;          :collection "hive_memory"}
                     ;; Example: Proximum store (uncomment to enable)
                     ;; :proximum {:addon :hive-proximum
                     ;;            :host "localhost"
                     ;;            :port 50051}
                     }}
   ;; Contract: these defaults carry no model id, model list or provider
   ;; choice (:agent-defaults, :models, embedding models). The user's
   ;; config.edn is the only source of those.
   :embeddings {:ollama {:host "http://localhost:11434"}
                ;; Explicit opt-in: boot probes local routed models off-thread.
                :warmup {:enabled false}}
   :embedder {;; Memory types that are structurally addressed (fetched by
              ;; tag/id/project-id, never semantic search) — the write path
              ;; skips embedding them. hive-di-configurable per profile; addons
              ;; may also self-register via embeddings.service/register-no-embed-type!
              :no-embed-types #{}
              ;; Every type embeds into one space. A configured provider is also
              ;; a searched collection, so adding one here fans reads out over it.
              :routes {}}
   :services {:chroma {:mode :local :host "localhost" :port 8000}
              :ollama {:mode :local :host "http://localhost:11434"}
              :datahike {:mode :local :path "data/kg"}
              :nrepl {:mode :local :port 7910}
              :prometheus {:mode :local :url "http://localhost:9090"}
              :loki {:mode :local :url "http://localhost:3100"}
              :websocket {:mode :local :enabled false :port nil :project-dir nil}
              :ws-channel {:mode :local :port 9999}
              :channel {:mode :local :port 9998}
              :olympus {:mode :local :ws-port 7911}
              :overarch {:mode :local :jar nil}
              :presets {:mode :local :dir nil}
              :kg {:mode :local :backend default-kg-backend
                   :writer {:backend :self}}
              :project {:mode :local :id nil :dir nil :src-dirs ["src"]}
              :forge {:mode :local :legacy false :budget-routing false
                      ;; Max ms to wait for a ling to register in DataScript + pass CLI
                      ;; check before dispatch is attempted. Claude CLI can take 10-30s
                      ;; to start, so 60s is the safe default. Configurable via:
                      ;;   {:services {:forge {:readiness-timeout-ms 90000}}}
                      :readiness-timeout-ms 60000}
              :nats {:mode :local
                     :enabled false
                     :url "nats://localhost:4222"
                     :connection-timeout 5000
                     :max-reconnects 5
                     :reconnect-wait 1000}
              :scheduler {:mode :local :enabled true :interval-minutes 60
                          :memory-limit 50 :edge-limit 100 :disc-enabled true}
              :memory-store {:backend :chroma}
              :qdrant-carto {:mode :local
                             :host "localhost"
                             :port 6333
                             :collection "carto-snippets"}
              :carto-store {:backend :qdrant-carto}}
   :cartography {:sentinel-path (str (System/getProperty "user.home")
                                     "/.config/hive-mcp/data/carto/preferred-backend.edn")
                 :strict-mode?  true}
   ;; Both keys are PROJECTIONS of the provider seed, never a second copy:
   ;; the slot a provider's key occupies and the entry itself come from
   ;; `hive-mcp.agent.provider.model/seed-registry`. A user config.edn is
   ;; deep-merged over this, and `provider/effective-registry` re-reads it.
   :secrets default-secret-slots
   :llm-providers model/seed-registry
   :transports default-transports
   :hivemind {;; Max chars preserved in a shout :message / :task before truncation.
              ;; One bad shout fans out (per-agent ring × backbone × subscribers),
              ;; so aggressive bound protects every downstream context window.
              :shout-message-cap 2048}
   :headless {;; Default concrete backend keyword for the abstract :headless
              ;; spawn-mode. :auto = registry-driven preference per provider.
              ;; Concrete keys (e.g. :hive-agent) come from addons that register
              ;; via META-INF/hive-addons/*.edn + register-headless!.
              ;; hive-mcp source MUST NOT name concrete backends — keywords here
              ;; are inert operator data.
              :default-backend :auto}})

;; =============================================================================
;; Pure Transformations
;; =============================================================================

(defn deep-merge
  "Recursively merge maps. User values take priority at every level.
   Missing keys in user-config are filled from defaults at any depth."
  [defaults user-config]
  (reduce-kv
   (fn [acc k default-val]
     (if (contains? acc k)
       (let [user-val (get acc k)]
         (if (and (map? default-val) (map? user-val))
           (assoc acc k (deep-merge default-val user-val))
           acc)) ; user value wins
       (assoc acc k default-val))) ; fill missing from default
   user-config
   defaults))

(defn parse-key-path
  "Parse a dotted key string into a keyword path vector."
  [key-str]
  (when (and key-str (not (str/blank? key-str)))
    (mapv keyword (str/split key-str #"\."))))

(defn resolve-key-path
  "Re-type each segment of keyword path KP against what CONFIG already holds.
   A segment whose keyword is absent at its level but whose string form is
   present (model-aliases is keyed by strings) resolves to that string key, so
   a dotted set updates the entry in place instead of adding a keyword sibling.
   Anything else stays a keyword. Pure."
  [config kp]
  (loop [node config, [k & more :as ks] (seq kp), out []]
    (if (empty? ks)
      out
      (let [s (name k)
            k' (if (and (map? node) (not (contains? node k)) (contains? node s)) s k)]
        (recur (when (map? node) (get node k')) more (conj out k'))))))

(def ConfigMap
  "A config map: keyword keys, nested maps allowed."
  [:map-of :any :any])

(def KeyPath
  "A parsed dotted key path."
  [:vector :keyword])

(m/=> deep-merge [:=> [:cat ConfigMap [:maybe ConfigMap]] [:maybe ConfigMap]])

(m/=> parse-key-path [:=> [:cat [:maybe :string]] [:maybe KeyPath]])

;; Same length as the path in, one resolved segment (keyword or string) per
;; input segment; any value as config, since a non-map node leaves the rest
;; of the path as keywords.
(m/=> resolve-key-path [:=> [:cat :any [:maybe [:sequential :keyword]]] [:vector [:or :keyword :string]]])
