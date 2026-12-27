(ns hive-mcp.presence.hooks
  "Presence lifecycle hooks. Store-port-only operations shared by coordinator
   request, kanban, session, and shout boundaries; no NATS dependency."
  (:require [hive-mcp.presence.store :as store]
            [clojure.string :as str]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private refresh-interval-ms 60000)

(def ^:dynamic *now*
  "Clock seam for deterministic refresh tests; returns a Date."
  #(java.util.Date.))

(defn refresh!
  "Refresh a card only when its last update is at least one minute old."
  [card]
  (let [previous (store/fetch-card (:inbox card))
        now (*now*)
        elapsed (when previous (- (inst-ms now) (inst-ms (:updated-at previous))))]
    (if (and previous (some? elapsed) (< elapsed refresh-interval-ms))
      {:refreshed? false :reason :throttled}
      (do (store/put-card! (assoc card :updated-at now))
          {:refreshed? true}))))



(defn claim-title!
  "Set the matching coordinator card title from a kanban claim unless an explicit inbox-arm title owns it."
  [owner title]
  (when (and (string? owner) (.startsWith ^String owner "coordinator:")
             (string? title) (not (str/blank? title)))
    (let [card (some #(when (= owner (:agent-id %)) %) (store/all-cards))]
      (when (and card (not= :explicit (:title-source card)))
        (store/put-card! (assoc card :title title :title-source :claim
                               :updated-at (java.util.Date.)))
        true))))

(defn remove-for-agent!
  "Remove all presence cards published by this coordinator identity."
  [agent-id]
  (when (string? agent-id)
    (let [cards (filter #(= agent-id (:agent-id %)) (store/all-cards))]
      (doseq [card cards] (store/remove-card! (:inbox card)))
      (count cards))))

(defn title-for-agent
  "Current title for a coordinator agent's presence card, or nil."
  [agent-id]
  (when (and (string? agent-id) (str/starts-with? agent-id "coordinator:"))
    (let [inbox (str/replace-first agent-id ":" "-")]
      (:title (store/fetch-card inbox)))))

(m/=> refresh! [:=> [:cat :map] [:map [:refreshed? :boolean]]])
(m/=> claim-title! [:=> [:cat :any :any] [:maybe :boolean]])
(m/=> remove-for-agent! [:=> [:cat :any] [:maybe :int]])
(m/=> title-for-agent [:=> [:cat :any] [:maybe :string]])
