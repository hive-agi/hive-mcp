(ns hive-mcp.swarm.delegate
  "Resolution for the swarm compat shims.

   The swarm lives in hive-agent, an optional addon. A shim resolves each var
   there on demand. When hive-agent is absent from the classpath, a function
   call raises ex-info with :swarm/addon-missing and a load-time value
   resolves to nil, so hive-mcp still loads and boots without the swarm."
  (:require [clojure.java.io :as io]
            [taoensso.timbre :as log]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- ns->resource
  "Classpath resource path of namespace NS-STR's source, without extension."
  [ns-str]
  (-> ns-str (.replace "." "/") (.replace "-" "_")))

(defn available?
  "True when namespace NS-STR can be found on the classpath."
  [ns-str]
  (let [base (ns->resource ns-str)]
    (boolean (or (io/resource (str base ".clj"))
                 (io/resource (str base ".cljc"))
                 (io/resource (str base "__init.class"))))))

(def NsStr
  "A namespace name as a string."
  [:string {:min 1}])

(m/=> available? [:=> [:cat NsStr] :boolean])

(defn addon-missing
  "The ex-info a shim raises when NS-STR's library is not on the classpath.
   The library is named after NS-STR's first segment (hive-agent,
   hive-datascript)."
  [ns-str sym]
  (let [lib (first (.split ^String ns-str "\\."))]
    (ex-info (str "The swarm needs " lib ", which is not on the classpath ("
                  ns-str "/" (name sym) ")")
             {:swarm/addon-missing true
              :addon lib
              :ns ns-str
              :var (name sym)})))

(def AddonMissing
  "The ex-info a shim raises without its addon."
  [:fn {:gen/fmap (fn [_] (ex-info "addon" {:swarm/addon-missing true :addon "x" :ns "x.y" :var "z"}))
        :gen/schema :nil}
   #(and (instance? clojure.lang.ExceptionInfo %)
         (true? (:swarm/addon-missing (ex-data %))))])

;; sym is named, so a symbol, keyword or string all work
(m/=> addon-missing [:=> [:cat NsStr [:or :symbol :keyword :string]] AddonMissing])

(defonce ^:private warned (atom #{}))

(defn- missing-var
  "Stand-in for NS-STR/SYM when its addon is absent. Deref yields nil, logged
   once per namespace; any call raises addon-missing."
  [ns-str sym]
  (proxy [clojure.lang.AFn clojure.lang.IDeref] []
    (deref []
      (when-not (contains? @warned ns-str)
        (swap! warned conj ns-str)
        (log/warn "swarm addon hive-agent absent; shim value is nil" {:ns ns-str}))
      nil)
    (throwArity [_]
      (throw (addon-missing ns-str sym)))))

(defn resolve-var
  "The var NS-STR/SYM, loading NS-STR on first use. When NS-STR is not on the
   classpath, a stand-in: deref yields nil and a call raises addon-missing."
  [ns-str sym]
  (if (available? ns-str)
    (requiring-resolve (symbol ns-str (name sym)))
    (missing-var ns-str sym)))

;; a Var when the namespace is present (nil when that version lacks the var),
;; else the missing-var stand-in: derefs to nil, throws AddonMissing on call
(m/=> resolve-var [:=> [:cat NsStr [:or :symbol :string]]
                   [:maybe [:fn {:gen/elements [#'clojure.core/identity]}
                            #(instance? clojure.lang.IDeref %)]]])

(defn addon-outdated
  "The ex-info a shim raises when NS-STR is on the classpath but its version
   predates SYM: the addon is installed, just older than this host expects."
  [ns-str sym]
  (let [lib (first (.split ^String ns-str "\\."))]
    (ex-info (str ns-str "/" (name sym) " is not in the " lib " on the classpath; "
                  "it predates this host. Upgrade " lib ".")
             {:swarm/addon-outdated true
              :addon lib
              :ns ns-str
              :var (name sym)})))

(def AddonOutdated
  "The ex-info a shim raises with an addon older than the var it needs."
  [:fn {:gen/fmap (fn [_] (ex-info "addon" {:swarm/addon-outdated true :addon "x" :ns "x.y" :var "z"}))
        :gen/schema :nil}
   #(and (instance? clojure.lang.ExceptionInfo %)
         (true? (:swarm/addon-outdated (ex-data %))))])

(m/=> addon-outdated [:=> [:cat NsStr [:or :symbol :keyword :string]] AddonOutdated])

(defn resolve-required
  "Like `resolve-var`, for a var a NEWER addon introduced. Present namespace
   and var: the var. Absent namespace: the missing-var stand-in, whose call
   raises addon-missing. Present namespace WITHOUT the var: throws
   addon-outdated here, so an older addon is a clear error rather than a
   call on nil."
  [ns-str sym]
  (or (resolve-var ns-str sym)
      (throw (addon-outdated ns-str sym))))

(defn ensure-adapters!
  "Make sure the host adapters fill the swarm port slots before a shim
   delegates. The adapters are resolved late: a static require would close a
   load cycle through the events adapter. A failure here (for instance a call
   made while that cycle is still loading) leaves the ports on their noops
   until a later call installs them; it is logged at debug, never thrown.
   Returns nil."
  []
  (try ((requiring-resolve 'hive-mcp.swarm.adapters.boot/ensure!))
       (catch Throwable t
         (log/debug "swarm adapters not ensured; ports stay on noops" {:error (ex-message t)})))
  nil)

(m/=> ensure-adapters! [:=> [:cat] :nil])

;; never nil: an outdated addon throws AddonOutdated instead
(m/=> resolve-required [:=> [:cat NsStr [:or :symbol :string]]
                        [:fn {:gen/elements [#'clojure.core/identity]}
                         #(instance? clojure.lang.IDeref %)]])
