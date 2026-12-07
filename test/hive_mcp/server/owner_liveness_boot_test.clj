(ns hive-mcp.server.owner-liveness-boot-test
  "Where the coordinator owner-liveness adapter is installed at boot (review
   20261207160614-7aadb009 B4). resources/hive/system.edn has no edge
   between :hive/events and :hive/extensions, and Integrant orders
   :hive/extensions first, so an install from init-events! ran AFTER the
   addons. The install now runs inside load-extensions!, before the
   extension loader mounts any addon, on both boot paths (the Integrant
   :hive/extensions key and nrepl-init!). The adapters' answers do not
   depend on the order either: see owner-liveness-test
   the-answers-do-not-depend-on-the-install-order."
  (:require [clojure.test :refer [deftest is]]
            [hive-mcp.server.init :as init]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: AGPL-3.0-or-later

(defn- calls-during [f]
  (let [calls (atom [])]
    (with-redefs [init/install-owner-liveness! (fn [] (swap! calls conj :install) nil)
                  init/verify-memory-store!    (fn [] nil)]
      (with-redefs-fn {(requiring-resolve 'hive-mcp.extensions.loader/load-extensions!)
                       (fn [& _] (swap! calls conj :loader) [])}
        f))
    @calls))

(deftest the-adapter-is-installed-before-any-addon-mounts
  (is (= [:install :loader] (calls-during init/load-extensions!))))

(deftest init-events-no-longer-installs-it
  ;; installing it there ran after the addons under Integrant's order
  (let [calls (atom [])]
    (with-redefs [init/install-owner-liveness! (fn [] (swap! calls conj :install) nil)]
      (init/init-events!))
    (is (= [] @calls))))
