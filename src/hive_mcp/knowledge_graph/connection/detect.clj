(ns hive-mcp.knowledge-graph.connection.detect
  (:require [malli.core :as m]
            [clojure.java.io :as io]
            [hive-dsl.result :as r]
            [hive-mcp.config.core :as config]
            [hive-mcp.config.path :as config-path]
            [hive-mcp.knowledge-graph.scope :as scope]
            [taoensso.timbre :as log]))

(declare walk-hierarchy-for-kg-backend detect-backend detect-writer-config)

(defn walk-hierarchy-for-kg-backend
  "Walk up .hive-project.edn hierarchy to find :kg-backend.
   Parent is more authoritative than child — first match walking UP wins.
   Returns keyword or nil."
  []
  (r/rescue nil
            (let [cwd (System/getProperty "user.dir")
                  home (System/getProperty "user.home")]
              (loop [dir (io/file cwd)
               ;; Collect configs child→parent, then reverse for parent-first
                     configs []]
                (cond
                  (nil? dir) nil
                  (= (.getAbsolutePath dir) home)
            ;; Check home dir then stop
                  (let [all-configs (if-let [cfg (scope/read-direct-project-config (.getAbsolutePath dir))]
                                      (conj configs cfg)
                                      configs)
                  ;; Parent-first: last found = most ancestral = highest authority
                        parent-first (reverse all-configs)]
                    (some :kg-backend parent-first))

                  :else
                  (let [cfg (scope/read-direct-project-config (.getAbsolutePath dir))]
                    (recur (.getParentFile dir)
                           (if cfg (conj configs cfg) configs))))))))

(m/=> walk-hierarchy-for-kg-backend [:=> [:cat] [:maybe :keyword]])

(defn backend-from
  "The KG backend for detection inputs: PROPERTY (hive.kg.backend), TEST-RUN?,
   HIERARCHY (a thunk reading the .hive-project.edn hierarchy, not called in a
   test run), ENV (HIVE_KG_BACKEND) and CONFIG (:services.kg.backend), each a
   keyword or nil. Answers {:backend ... :hierarchy ...}."
  [{:keys [property test-run? hierarchy env config]}]
  (let [hierarchy-backend (when-not test-run? (when hierarchy (hierarchy)))]
    {:backend (or property hierarchy-backend env config config/default-kg-backend)
     :hierarchy hierarchy-backend}))

(m/=> backend-from [:=> [:cat [:map
                               [:property {:optional true} [:maybe :keyword]]
                               [:test-run? {:optional true} :boolean]
                               [:hierarchy {:optional true} [:maybe ifn?]]
                               [:env {:optional true} [:maybe :keyword]]
                               [:config {:optional true} [:maybe :keyword]]]]
                    [:map [:backend :keyword] [:hierarchy [:maybe :keyword]]]])

(defn detect-backend
  "Detect the desired KG backend from configuration sources.

   Priority (highest → lowest):
   0. `hive.kg.backend` system property — explicit JVM override. The :test
      aliases set -Dhive.kg.backend=datascript so cold test JVMs use an
      ephemeral in-memory store and never open (and lock-contend) a prod
      file backend. See axiom 20260122235103-7151cc29.
   1. .hive-project.edn hierarchy (parent > child > grandchild); skipped in a
      test run (hive-mcp.config.path/test-run?)
   2. HIVE_KG_BACKEND env var (explicit override)
   3. config.edn :services.kg.backend (global default)
   4. Fallback: config/default-kg-backend"
  []
  (let [prop-backend (some-> (System/getProperty "hive.kg.backend") keyword)
        env-backend (some-> (System/getenv "HIVE_KG_BACKEND") keyword)
        config-backend (config/get-service-value :kg :backend :parse keyword)
        {:keys [backend] hierarchy-backend :hierarchy}
        (backend-from {:property prop-backend
                       :test-run? (config-path/test-run?)
                       :hierarchy walk-hierarchy-for-kg-backend
                       :env env-backend
                       :config config-backend})]
    (log/info "KG backend detection"
              {:property prop-backend
               :hierarchy hierarchy-backend
               :env env-backend
               :config config-backend
               :selected backend})
    backend))

(m/=> detect-backend [:=> [:cat] :keyword])

(defn detect-writer-config
  "Detect the writer backend config from :services.kg.writer in config.edn.
   Returns nil for :self (local) or the writer map for remote backends.

   Example config.edn:
     {:services {:kg {:backend :datahike
                      :writer {:backend :datahike-server
                               :url \"http://localhost:4444\"
                               :token \"your-token\"}}}}

   Or for kabel:
     {:services {:kg {:backend :datahike
                      :writer {:backend :kabel
                               :peer-id #uuid \"aaaa...\"
                               :local-peer <peer-atom>}}}}"
  []
  (r/rescue nil
            (let [writer-cfg (config/get-service-value :kg :writer)]
              (when (and (map? writer-cfg)
                         (not= :self (:backend writer-cfg)))
                (log/info "KG writer config detected" {:writer writer-cfg})
                writer-cfg))))

(m/=> detect-writer-config [:=> [:cat] [:maybe :map]])
