(ns hive-mcp.tools.consolidated.migration
  "Consolidated Migration CLI tool."
  (:require [hive-mcp.tools.cli :as cli :refer [make-cli-handler]]
            [hive-mcp.tools.composite :as composite]
            [hive-mcp.tools.migration :as migration-handlers]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def keyword-params
  "Params the MCP boundary must coerce from string to keyword before dispatch:
   the underlying handlers dispatch on them with `case`, which never matches a
   string. Downstream results therefore carry these params as keywords."
  #{:scope :target :adapter :latest})

(defn- coerce-params
  "Coerce string values to keywords for params used with case keyword dispatch."
  [params]
  (reduce (fn [m k]
            (let [v (get m k)]
              (if (string? v)
                (assoc m k (keyword v))
                m)))
          params
          keyword-params))

(def ^:private p
  "The `migration` params as the advertised schema declares them."
  {"scope"               {:type "string" :enum ["kg" "memory" "full"] :default "kg"
                          :description "What to back up or export"}
   "dir"                 {:type "string" :default "data/backups" :description "Backup directory"}
   "adapter"             {:type "string" :enum ["edn" "json"] :default "edn"
                          :description "Export/import format"}
   "path"                {:type "string" :description "Backup or export file path"}
   "latest"              {:type "string" :enum ["kg" "memory"]
                          :description "Restore the newest backup of this scope"}
   "dry-run"             {:type "boolean" :default false :description "Preview without applying"}
   "target"              {:type "string" :enum ["datascript" "datalevin" "datahike"]
                          :description "Backend to switch or sync to"}
   "db-path"             {:type "string" :description "Database path for a persistent backend"}
   "backup"              {:type "boolean" :default true :description "Back up before switching"}
   "backend"             {:type "string" :description "Only backups of this backend"}
   "limit"               {:type "integer" :default 20 :description "Most backups to list"}
   "directory"           {:type "string" :description "Working directory the project-id is derived from"}
   "project-id"          {:type "string" :description "Explicit project-id scope"}
   "force-cross-project" {:type "boolean" :default false
                          :description "Allow restoring a backup taken in another project"}})

(def command-specs
  "The `migration` commands as data, the source of `migration help`
   (`composite/command-docs`). The advertised inputSchema stays the
   hand-written one below."
  {"status"   {:summary "Show the active KG/memory backend and its counts."}
   "backup"   {:summary "Write a timestamped snapshot."
               :params  (select-keys p ["scope" "dir" "adapter" "directory" "project-id"])}
   "restore"  {:summary  "Restore a backup, from a path or the newest of a scope."
               :params   (select-keys p ["path" "latest" "adapter" "dry-run" "directory" "project-id" "force-cross-project"])
               :exclusive [["path" "latest"]]
               :examples ["migration {\"command\": \"restore\", \"latest\": \"kg\", \"dry-run\": true}"
                          "migration {\"command\": \"restore\", \"path\": \"data/backups/kg-2026-11-30.edn\"}"]}
   "list"     {:summary "List the available backups."
               :params  (select-keys p ["dir" "scope" "backend" "limit" "directory" "project-id"])}
   "switch"   {:summary  "Change the KG backend, backing up first by default."
               :params   (select-keys p ["target" "db-path" "backup" "dry-run"])
               :required ["target"]}
   "sync"     {:summary  "Mirror the KG to a secondary backend."
               :params   (select-keys p ["target"])
               :required ["target"]}
   "export"   {:summary "Export to a file through an adapter."
               :params  (select-keys p ["path" "adapter" "scope"])}
   "import"   {:summary  "Import a file through an adapter."
               :params   (select-keys p ["path" "adapter" "dry-run"])
               :required ["path"]}
   "validate" {:summary  "Check a backup file's integrity."
               :params   (select-keys p ["path"])
               :required ["path"]}
   "adapters" {:summary "List the export/import adapters."}})

(def handlers
  "The `migration` verbs, stored as VARS so a reload of
   `hive-mcp.tools.migration` reaches this table (20260817195749-0d407e9c).
   Opted into documented help through ::composite/command-specs."
  ^{::composite/command-specs #'command-specs
    ::cli/tool-name           "migration"
    ::cli/command-docs        #(composite/command-docs "migration" handlers)}
  {:status   #'migration-handlers/cmd-status
   :backup   #'migration-handlers/cmd-backup
   :restore  #'migration-handlers/cmd-restore
   :list     #'migration-handlers/cmd-list
   :switch   #'migration-handlers/cmd-switch
   :sync     #'migration-handlers/cmd-sync
   :export   #'migration-handlers/cmd-export
   :import   #'migration-handlers/cmd-import
   :validate #'migration-handlers/cmd-validate
   :adapters #'migration-handlers/cmd-adapters})

(def handle-migration
  "Coerces string params to keywords before dispatch for MCP compatibility."
  (let [cli-handler (make-cli-handler #'handlers)]
    (fn [params]
      (cli-handler (coerce-params params)))))

(def tool-def
  {:name "migration"
   :consolidated true
   :description "KG/Memory migration: status (backend info), backup (timestamped snapshot), restore (from backup), list (available backups), switch (change backend), sync (mirror to secondary), export/import (with adapters), validate (check integrity), adapters (list available). Use command='help' to list all."
   :inputSchema {:type "object"
                 :properties {"command" {:type "string"
                                         :enum ["status" "backup" "restore" "list" "switch" "sync" "export" "import" "validate" "adapters" "help"]
                                         :description "Migration operation to perform"}
                              "scope" {:type "string"
                                       :enum ["kg" "memory" "full"]
                                       :description "Scope for backup/export (default: kg)"}
                              "dir" {:type "string"
                                     :description "Backup directory (default: data/backups)"}
                              "adapter" {:type "string"
                                         :enum ["edn" "json"]
                                         :description "Export/import adapter (default: edn)"}
                              "path" {:type "string"
                                      :description "Backup file path (for restore/validate/export/import)"}
                              "latest" {:type "string"
                                        :enum ["kg" "memory"]
                                        :description "Restore latest backup for scope"}
                              "dry-run" {:type "boolean"
                                         :description "Preview without applying (default: false)"}
                              "target" {:type "string"
                                        :enum ["datascript" "datalevin" "datahike"]
                                        :description "Target backend for switch/sync"}
                              "db-path" {:type "string"
                                         :description "Database path for persistent backends"}
                              "backup" {:type "boolean"
                                        :description "Create backup before switch (default: true)"}
                              "backend" {:type "string"
                                         :description "Filter backups by backend"}
                              "limit" {:type "integer"
                                       :description "Max results (default: 20)"}
                              "directory" {:type "string"
                                           :description "Working directory for project-id derivation (Go ctx pattern)"}
                              "project-id" {:type "string"
                                            :description "Explicit project-id for scope filtering (backup/restore/list)"}
                              "force-cross-project" {:type "boolean"
                                                     :description "Allow restoring backup from different project (default: false)"}}
                 :required ["command"]}
   :handler #'handle-migration})

(def tools [tool-def])
