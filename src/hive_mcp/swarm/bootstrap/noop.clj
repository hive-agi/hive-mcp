;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-mcp.swarm.bootstrap.noop
  "NoopBootstrap - explicit Null Object for swarm bootstrap.

   Compat shim: moved to hive-agent.swarm.bootstrap.noop in hive-agent. Every public var delegates there
   through requiring-resolve; hive-mcp does not compile-depend on hive-agent."
  (:require [hive-mcp.swarm.delegate :as delegate]
            [malli.core :as m]
            [hive-mcp.swarm.bootstrap.protocol :as bp]))

(defn- impl [sym]
  (delegate/resolve-var "hive-agent.swarm.bootstrap.noop" sym))

(defn ->NoopBootstrap
  {:arglists '([])}
  [& args]
  (apply (impl '->NoopBootstrap) args))

(m/=> ->NoopBootstrap [:=> [:cat] bp/Bootstrap])

(defn map->NoopBootstrap
  {:arglists '([m])}
  [& args]
  (apply (impl 'map->NoopBootstrap) args))

;; a record takes any extra keys
(m/=> map->NoopBootstrap [:=> [:cat [:map-of :keyword :any]] bp/Bootstrap])

(defn make-noop-bootstrap
  {:arglists '([])}
  [& args]
  (apply (impl 'make-noop-bootstrap) args))

(m/=> make-noop-bootstrap [:=> [:cat] bp/Bootstrap])
