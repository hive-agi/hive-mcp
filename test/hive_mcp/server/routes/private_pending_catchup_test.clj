(ns hive-mcp.server.routes.private-pending-catchup-test
  "A private run with no caller id leaves nothing in the middleware's
   pending-catchup buffer: its key would be the shared \"coordinator\", where
   the next caller drains it. Card 20261125140846-11b9a3f1 item 4.

   No with-redefs: the drain seam is the registered :cu/piggyback-drain
   provider and the privacy is the registered :catchup/private-view? provider,
   both through the real middleware."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.server.routes.middleware :as middleware]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private extension-keys [:cu/piggyback-drain :catchup/private-view?])

(defn- restore-state [t]
  (let [prior (mapv (fn [k] [k (ext/get-extension k ::absent)]) extension-keys)]
    (try
      (run! ext/deregister! extension-keys)
      (reset! @#'middleware/pending-catchup {})
      (t)
      (finally
        (doseq [[k value] prior]
          (if (= ::absent value)
            (ext/deregister! k)
            (ext/register! k value)))
        (reset! @#'middleware/pending-catchup {})))))

(use-fixtures :each restore-state)

(defn- drain!
  "Run the middleware's catchup drain with a provider offering a 3,000-char
   block that cannot fit a 600-char budget, so it is always DEFERRED. Returns
   the drain result and leaves whatever the drain retained in the buffer."
  [caller-id request-ctx]
  (ext/register! :cu/piggyback-drain
                 (fn [_ _] {:big (apply str (repeat 3000 "x"))}))
  (#'middleware/drain-catchup-piggyback caller-id request-ctx))

(def ^:private pending @#'middleware/pending-catchup)

(deftest a-private-no-caller-id-run-retains-no-pending-block
  (testing "a shared no-id run retains the deferred block under coordinator"
    (ext/register! :catchup/private-view? (fn [_ _] false))
    (drain! "coordinator" {:char-budget 600 :project-id "hive-mcp"})
    (is (seq (get @pending "coordinator"))
        "POSITIVE CONTROL: the shared run parked the deferred block"))
  (testing "a private no-id run retains nothing"
    (reset! pending {})
    (ext/register! :catchup/private-view? (fn [_ _] true))
    (drain! "coordinator" {:char-budget 600 :project-id "hive-mcp"})
    (is (empty? @pending)
        "nothing was parked under the shared key for another caller")
    (is (not (contains? @pending "coordinator")))))

(deftest a-private-run-with-a-caller-id-still-buffers-for-itself
  (testing "a private run with its own caller id is not the shared key"
    (ext/register! :catchup/private-view? (fn [_ _] true))
    (drain! "coordinator:aaa" {:char-budget 600 :project-id "hive-mcp"})
    (is (seq (get @pending "coordinator:aaa"))
        "a caller with its own id keeps its deferred block, private or not")))

(deftest a-shared-run-with-a-caller-id-still-buffers
  (ext/register! :catchup/private-view? (fn [_ _] false))
  (drain! "coordinator:bbb" {:char-budget 600 :project-id "hive-mcp"})
  (is (seq (get @pending "coordinator:bbb"))))
