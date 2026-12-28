(ns hive-mcp.extensions.reactive-test
  "A contribution made AFTER boot reaches the advertised surface: its composite
   is rebuilt, and every active addon's schema-extensions are re-read."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-mcp.addons.core :as addon-core]
            [hive-mcp.extensions.reactive :as reactive]
            [hive-mcp.extensions.registry :as ext]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- clean [f]
  (ext/clear-all!)
  (addon-core/reset-registry!)
  (reactive/uninstall!)
  (try (f)
       (finally
         (reactive/uninstall!)
         (ext/clear-all!)
         (addon-core/reset-registry!))))

(use-fixtures :each clean)

(defn- registered-tool [tool-name]
  (first (filter #(= tool-name (:name %)) (ext/get-registered-tools))))

(defn- command-enum [tool]
  (set (get-in tool [:inputSchema :properties "command" :enum])))

(deftest a-late-contribution-rebuilds-its-composite
  (reactive/install!)
  (is (nil? (registered-tool "analysis")))
  (ext/contribute-commands! "analysis" :probe
                            {"probe-lint" {:handler (fn [_] {:type "text" :text "ok"})
                                           :description "probe"}})
  (let [t (registered-tool "analysis")]
    (is (some? t) "the composite is built and registered by the contribution itself")
    (is (contains? (command-enum t) "probe-lint")))
  (testing "a retraction that empties the tool removes the composite, as boot would never have built it"
    (ext/retract-commands! "analysis" :probe)
    (is (nil? (registered-tool "analysis"))))
  (testing "a retraction that leaves commands rebuilds without the retracted one"
    (ext/contribute-commands! "analysis" :keep {"kept" {:handler identity}})
    (ext/contribute-commands! "analysis" :probe {"probe-lint" {:handler identity}})
    (ext/retract-commands! "analysis" :probe)
    (let [t (registered-tool "analysis")]
      (is (some? t))
      (is (contains? (command-enum t) "kept"))
      (is (not (contains? (command-enum t) "probe-lint"))))))

(deftest a-contribution-to-a-non-whitelisted-tool-builds-no-composite
  (reactive/install!)
  (ext/contribute-commands! "code" :probe {"probe" {:handler identity}})
  (is (nil? (registered-tool "code"))
      "a non-whitelisted name folds into its core tool, never overwrites it"))

(deftest overarch-is-no-longer-a-whitelisted-composite
  (is (not (contains? reactive/composite-descriptions "overarch"))
      "hive-overarch folds into the code tool as arch-* verbs")
  (reactive/install!)
  (ext/contribute-commands! "overarch" :probe {"probe" {:handler identity}})
  (is (nil? (registered-tool "overarch"))
      "a contribution to the retired overarch name builds no composite"))

(defn- schema-addon [id exts-atom]
  (reify proto/IAddon
    (addon-id [_] id)
    (addon-type [_] :native)
    (capabilities [_] #{:tools})
    (initialize! [_ _] {:success? true})
    (shutdown! [_] nil)
    (tools [_] [])
    (schema-extensions [_] @exts-atom)
    (health [_] {:status :ok})
    (excluded-tools [_] #{})
    (hooks [_] {})))

(deftest schema-extensions-are-re-read-on-a-late-contribution
  (let [exts (atom {"code" {"probe_param" {:type "string"}}})]
    (addon-core/register-addon! (schema-addon "probe.schema" exts))
    (addon-core/init-addon! "probe.schema")
    (is (= {"probe_param" {:type "string"}} (ext/get-schema-extensions "code")))
    (reset! exts {"code" {"probe_param" {:type "string"}
                          "late_param"  {:type "boolean"}}})
    (reactive/install!)
    (ext/contribute-commands! "code" :probe.schema {"late" {:handler identity}})
    (is (= {:type "boolean"} (get (ext/get-schema-extensions "code") "late_param"))
        "the advertised schema follows the addon's CURRENT schema-extensions")))

(deftest a-re-drained-schema-is-owned-by-its-addon
  (testing "params re-drained for an addon are filed under ITS id, so retracting that owner withdraws them"
    (let [exts (atom {"code" {"probe_param" {:type "string"}}})]
      (addon-core/register-addon! (schema-addon "probe.owned" exts))
      (addon-core/init-addon! "probe.owned")
      (reset! exts {"code" {"probe_param" {:type "string"}
                            "late_param"  {:type "boolean"}}})
      (is (= ["code"] (reactive/redrain-schema-extensions!)))
      (is (= {:type "boolean"} (get (ext/get-schema-extensions "code") "late_param")))
      (ext/retract-schemas-by-owner! "probe.owned")
      (is (nil? (get (ext/get-schema-extensions "code") "late_param"))
          "an anonymous (default-owner) registration would have survived this retraction")
      (is (nil? (get (ext/get-schema-extensions "code") "probe_param"))))))

(deftest refresh-surface-without-a-server-reports-what-it-could-do
  (let [out (reactive/refresh-surface! "analysis")]
    (is (false? (:composite out)) "nothing contributed, nothing to build")
    (is (vector? (:schema-tools out)))
    (is (vector? (:multi-dispatch out))
        "the multi dispatch reconcile reports the tools it re-seated")
    (is (= :surface/refresh-unavailable (get-in out [:server-tools :error]))
        "no server context must be an explicit failed Result")))

(defn- installed-listener []
  (get @@#'ext/contribution-listeners :reactive-surface))

(deftest the-listener-is-registered-by-var
  (testing "install! registers the symbol-resolving trampoline by VAR, never a closure"
    (reactive/install!)
    (is (identical? #'reactive/contribution-listener (installed-listener))))
  (testing "install! is idempotent by id"
    (reactive/install!)
    (reactive/install!)
    (is (= 1 (count (filter #{:reactive-surface} (keys @@#'ext/contribution-listeners)))))))

(deftest a-rebound-listener-runs-without-reinstalling
  (testing "what a core reload does to the var (rebind its root) reaches the next contribution"
    (reactive/install!)
    (let [seen     (atom [])
          original @#'reactive/on-contribution]
      ;; Rebinding the root is exactly the effect of reloading the namespace;
      ;; install! is NOT called again.
      (alter-var-root #'reactive/on-contribution (constantly #(swap! seen conj (:tool-name %))))
      (try
        (ext/contribute-commands! "overarch" :probe.rebind {"probe" {:handler identity}})
        (is (= ["overarch"] @seen))
        (finally
          (alter-var-root #'reactive/on-contribution (constantly original)))))))
