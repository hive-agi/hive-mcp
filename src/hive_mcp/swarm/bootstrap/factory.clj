(ns hive-mcp.swarm.bootstrap.factory
  "Factory for ISwarmBootstrap implementations.

   OCP: adding a new bootstrap source means adding a new defmethod here
   and a new namespace under `hive-mcp.swarm.bootstrap.*`. No other code
   changes.

   Resolution priority for the bootstrap source keyword:
     1. explicit `:source` arg (e.g. from integrant config)
     2. `services.swarm-sync.source` in config.edn
     3. shipped default — `:datahike` when the durable backend is on the
        classpath (the projection of ling identity, no editor involved), else
        `:none` (a null bootstrap that loads nothing and warns nothing)

   The editor is a vessel, not a default: `:emacs` is opt-in through
   `services.swarm-sync.source` and is never asked without one."
  (:require [hive-spi.swarm.bootstrap :as proto]
            [hive-spi.editor.services :as svc]
            [clojure.data.json :as json]
            [hive-mcp.swarm.bootstrap.noop :as noop]
            [hive-mcp.swarm.bootstrap.datahike :as datahike]
            [taoensso.timbre :as log] [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-mcp.swarm.bootstrap.protocol :as bp]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn addon-present?
  "True when the durable bootstrap backend is on the classpath: the datahike
   shim answers a bootstrap rather than the delegate's :swarm/addon-missing. A
   host without the addon cannot build it and ships `:none`."
  []
  (try
    (boolean (datahike/make-datahike-bootstrap))
    (catch clojure.lang.ExceptionInfo e
      (not (true? (:swarm/addon-missing (ex-data e)))))
    (catch Throwable _ false)))

(m/=> addon-present? [:=> [:cat] :boolean])

(defn default-source
  "The shipped bootstrap source: `:datahike` when the durable backend is on
   the classpath, else `:none`. Never `:emacs`: with no editor the vessel
   answers nothing and every new host would boot with a 'swarm vessel status
   unavailable' warning and no rehydration.

   The one-arity form takes the classpath probe `present?` as a parameter, so
   a caller (or a test) can pin the default without depending on what is
   loaded on this host."
  ([] (default-source (addon-present?)))
  ([present?] (if present? :datahike :none)))

(m/=> default-source
      [:function
       [:=> [:cat] [:enum :datahike :none]]
       [:=> [:cat :boolean] [:enum :datahike :none]]])

(defn- resolve-source
  "Pure: pick the source keyword from explicit arg → config → shipped default.
   Config values may arrive as strings (e.g. \"datahike\" from config.edn),
   so we keywordize the result to match multimethod dispatch keys. `available?`
   is the injected classpath probe (`addon-present?` by default), so a caller
   can pin the default without depending on what is loaded."
  ([source-arg config-fn] (resolve-source source-arg config-fn addon-present?))
  ([source-arg config-fn available?]
   (or (some-> source-arg keyword)
       (rescue nil (some-> (config-fn :swarm-sync :source) keyword))
       (if (available?) :datahike :none))))

(defmulti ^:private build-bootstrap
  "Open extension point: dispatch on :source to construct the impl."
  (fn [source _opts] source))

(defn- parse-slaves
  "Slave maps from a swarm status JSON payload; [] when it does not parse."
  [json-str]
  (or (rescue nil (:slaves-detail (json/read-str json-str :key-fn keyword))) []))

(defmethod build-bootstrap :emacs
  [_ {:keys [timeout-ms] :or {timeout-ms 5000}}]
  (reify proto/ISwarmBootstrap
    (-load-slaves [_this]
      (let [{:keys [success result error]}
            (svc/invoke :vessel :dispatch {:op :swarm/status :slave-id nil} timeout-ms)]
        (if success
          (parse-slaves result)
          (do (log/warn "swarm.bootstrap.factory: swarm vessel status unavailable:" error)
              []))))
    (-snapshot-slave! [this _slave-id _slave-data] this)
    (-forget-slave! [this _slave-id] this)
    (-close! [_this] nil)))

(defmethod build-bootstrap :datahike
  [_ opts]
  (if-let [make (rescue nil (requiring-resolve 'hive-mcp.swarm.bootstrap.datahike/make-datahike-bootstrap))]
    (make opts)
    (do (log/warn "swarm.bootstrap.factory: :datahike backend not on classpath — using NoopBootstrap")
        (noop/make-noop-bootstrap))))

(defrecord NullBootstrap []
  ;; A bootstrap that loads nothing and keeps nothing, built in hive-mcp with
  ;; no addon on the classpath: the addon's NoopBootstrap raises
  ;; :swarm/addon-missing without it, so `:none` would not boot on a host that
  ;; has no durable backend at all.
  proto/ISwarmBootstrap
  (-load-slaves [_this] [])
  (-snapshot-slave! [this _slave-id _slave-data] this)
  (-forget-slave! [this _slave-id] this)
  (-close! [_this] nil))

(defmethod build-bootstrap :none
  [_ _opts]
  ;; Always the in-tree NullBootstrap: `:none` is the shipped default on a host
  ;; with no durable backend, so it must build whether or not the addon is on
  ;; the classpath (the addon's NoopBootstrap raises :swarm/addon-missing
  ;; without the addon, which would make the default unbuildable there).
  (->NullBootstrap))

(defmethod build-bootstrap :default
  [source _opts]
  (log/warn "swarm.bootstrap.factory: unknown source" source "— falling back to a null bootstrap")
  (->NullBootstrap))

(defn make-bootstrap
  "Construct an ISwarmBootstrap from explicit args + config fallback.

   Args:
     opts — {:source :emacs|:datahike|:none ...backend-specific...}

   Config fallback (when :source absent): reads
     `services.swarm-sync.source` via the injected config-fn.

   The config-fn arg keeps this namespace pure of imports from
   hive-mcp.config.core (DIP); the caller (server/init.clj) wires it.
   `:addon-available?` (optional boolean) pins the classpath probe that picks
   the shipped default, so tests do not depend on what is loaded."
  [{:keys [source addon-available?] :as opts} config-fn]
  (let [probe (if (some? addon-available?) (constantly addon-available?) addon-present?)
        resolved (resolve-source source config-fn probe)
        impl (build-bootstrap resolved (dissoc opts :source :addon-available?))]
    (log/info "swarm.bootstrap.factory: built" resolved "bootstrap")
    impl))

(def ConfigFn
  "The injected config read: (config-fn :swarm-sync :source) -> source or nil.
   A throwing read falls back to the shipped default."
  [:=> [:cat :keyword :keyword] :any])

;; an unknown :source falls back to NoopBootstrap, so the source is open
(m/=> make-bootstrap [:=> [:cat [:map [:source {:optional true} [:maybe [:or :keyword :string]]]
                                  [:addon-available? {:optional true} [:maybe :boolean]]]
                            ConfigFn]
                      bp/Bootstrap])

;; Re-export protocol fns so callers can avoid a second require.
(def load-slaves     proto/-load-slaves)
(def snapshot-slave! proto/-snapshot-slave!)
(def forget-slave!   proto/-forget-slave!)
(def close!          proto/-close!)
