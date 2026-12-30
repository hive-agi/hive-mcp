(ns hive-mcp.addons.guard-remount-test
  "GUARD-REMOUNT-GAP, the host half: while the guard addon is remounted, no
   call through the MCP floor runs unjudged.

   The remount is the one `hot reload` drives: unregister-addon! (which shuts
   the addon down), then register-addon! and init-addon! of a new instance. The
   addons here send a call through the floor from inside their own initialize!,
   so every moment is hit without sleeping."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.addons.core :as addons]
            [hive-mcp.addons.protocol :as proto]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.server.routes.middleware :as mw]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- clean-slate
  "Empty addon registry, extension registry and floor around each test."
  [f]
  (let [reset-all! (fn []
                     (addons/reset-registry!)
                     (ext/clear-all!)
                     (mw/reset-guard-floor!))]
    (reset-all!)
    (try (f) (finally (reset-all!)))))

(use-fixtures :each clean-slate)

(defrecord GuardAddon [id decide probe init-result]
  proto/IAddon
  (addon-id [_] id)
  (addon-type [_] :native)
  (capabilities [_] #{})
  (initialize! [_ _opts] (probe :initialize) init-result)
  (shutdown! [_] (probe :shutdown) {:success? true :errors []})
  (tools [_] [])
  (schema-extensions [_] {})
  (health [_] {:status :ok :details {}})
  (hooks [_] {:guard/decide decide :other/hook (constantly id)}))

(def ^:private ok {:success? true :errors []})

(defn- deny-as
  "A guard that refuses every call and names itself."
  [who]
  (fn [_harness _raw] {:guard/verdict :deny :guard/reason (str "judged by " who)}))

(defn- floor
  "A call through the floor. Records the arguments of every call that ran, and
   per moment the text the caller got."
  [ran moments]
  (let [h (mw/wrap-handler-guard (fn [args] (swap! ran conj args) [{:type "text" :text "ran"}])
                                 "mcp__hive__bash")]
    (fn [moment]
      (swap! moments conj [moment (:text (first (h {:command "sed -i x" :moment moment})))]))))

(defn- mount! [addon]
  (addons/register-addon! addon)
  (addons/init-addon! (proto/addon-id addon)))

(defn- judged-by? [who [_moment text]]
  (str/includes? (str text) (str "judged by " who)))

(deftest a-remount-never-leaves-the-floor-without-a-judge
  (let [ran     (atom [])
        moments (atom [])
        call!   (floor ran moments)]
    (mount! (->GuardAddon "g" (deny-as "old") (constantly nil) ok))
    (call! :mounted)
    (addons/unregister-addon! "g")
    (call! :unregistered)
    (mount! (->GuardAddon "g" (deny-as "new") call! ok))
    (call! :mounted-again)
    (is (= [] @ran) "a forbidden call ran during the remount")
    (is (= [:mounted :unregistered :initialize :mounted-again] (mapv first @moments)))
    (is (every? (partial judged-by? "old") (butlast @moments)))
    (is (judged-by? "new" (last @moments)) "and the new guard took over")
    (is (= 0 (:refused (mw/guard-floor))) "no call met an empty seat")))

(deftest a-remount-that-fails-leaves-the-old-guard-answering
  (let [ran     (atom [])
        moments (atom [])
        call!   (floor ran moments)]
    (mount! (->GuardAddon "g" (deny-as "old") call! ok))
    (addons/unregister-addon! "g")
    (is (false? (:success? (mount! (->GuardAddon "g" (deny-as "new") call!
                                                 {:success? false :errors ["no rules"]})))))
    (addons/unregister-addon! "g")
    (call! :after)
    (is (judged-by? "old" (last @moments)))
    (is (= [{:command "sed -i x" :moment :initialize}] @ran)
        "only the very first mount, which had no guard before it, let a call by")))

(deftest only-the-guard-hook-survives-a-teardown
  (doseq [teardown! [addons/shutdown-addon! addons/unregister-addon!]]
    (testing (str teardown!)
      (mount! (->GuardAddon "g" (deny-as "old") (constantly nil) ok))
      (is (ext/extension-available? :other/hook))
      (teardown! "g")
      (is (not (ext/extension-available? :other/hook)))
      (is (ext/extension-available? :guard/decide))
      (addons/reset-registry!)
      (ext/clear-all!)))
  (is (= #{:guard/decide} addons/kept-hook-keys)))
