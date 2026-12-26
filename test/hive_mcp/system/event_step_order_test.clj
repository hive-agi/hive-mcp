;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-mcp.system.event-step-order-test
  "An addon hangs a step on an event when it mounts. hive-mcp registers its
   events when :hive/events starts, and a registration replaces the chain. So
   the events must start before the addons, or every such step is lost without
   a trace (kanban 20261222234102-56873ab9).

   The system is built from the real profile configs in the order Integrant
   gives them. Only the two keys under test do anything."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.events.contributions :as contributions]
            [hive-mcp.events.core :as ev]
            [hive-mcp.server.core :as core]
            [hive-mcp.server.init :as init]
            [hive.events :as lib]
            [integrant.core :as ig]))

(def ^:private profiles [:desktop :k8s-headless :k8s-minimal :bare])

(def ^:private hooked-events [:memory/query :memory/search :memory/get])

(defn- start-in-order!
  "Build PROFILE's system in Integrant's order: :hive/events registers for
   real, :hive/extensions runs MOUNT!, every other key does nothing."
  [profile mount!]
  (let [config (core/load-system-config profile)]
    (ig/build config (keys config)
              (fn [k _]
                (case k
                  :hive/events     (init/init-events!)
                  :hive/extensions (mount!)
                  nil)))))

(deftest a-step-an-addon-appends-is-still-there-after-start
  (doseq [profile profiles]
    (testing (str "profile " profile)
      (ev/with-clean-registry
        (let [appended (atom {})]
          (start-in-order! profile
                           #(doseq [event hooked-events]
                              (swap! appended assoc event
                                     (lib/append-interceptor! event {:id ::step}))))
          (doseq [event hooked-events]
            (is (true? (@appended event)) (str event " existed when the addon mounted"))
            (is (some #{::step} (map :id (ev/get-interceptors event)))
                (str event " still has the step"))))))))

(deftest handlers-an-addon-contributes-at-mount-are-registered
  (let [handlers (contributions/contributed :handlers)
        effects  (contributions/contributed :effects)]
    (try
      (ev/with-clean-registry
        (start-in-order! :desktop
                         #(contributions/contribute!
                           :handlers ::late
                           {:install! (fn [] (ev/reg-event ::late-event [] (fn [_ _] {})))
                            :events   #{::late-event}}))
        (is (ev/handler-registered? ::late-event)))
      (finally
        (contributions/reset!!)
        (doseq [[kind entries] {:handlers handlers :effects effects}
                [k entry]      entries]
          (contributions/contribute! kind k entry))))))
