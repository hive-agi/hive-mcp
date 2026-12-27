(ns hive-mcp.tools.memory.duration
  "Duration management for memory entries."
  (:import [java.time ZonedDateTime])
  (:require [malli.core :as m]
            [hive-mcp.tools.memory.schema :as ms]
            [clojure.string :as str]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1


(def duration-order
  "Duration categories ordered from shortest to longest."
  ["ephemeral" "short" "medium" "long" "permanent"])

(def duration-days
  "Duration category to days mapping; nil means permanent."
  {"ephemeral" 1
   "short" 7
   "medium" 30
   "long" 90
   "permanent" nil})

(defn calculate-expires
  "Calculate expiration timestamp for given duration."
  [duration]
  (when-let [days (get duration-days (or duration "long"))]
    (str (.plusDays (ZonedDateTime/now) days))))

(defn- normalize-duration
  "The duration as a tier name. A store may hand back a keyword (:short) or
   a padded string; a value outside the tiers reads as the default \"long\",
   the same as a missing one, so it can never index -1 and land on ephemeral."
  [duration]
  (let [d (some-> duration name str/trim str/lower-case)]
    (if (some #{d} duration-order) d "long")))

(defn shift-duration
  "Shift duration by delta steps (+1 = promote, -1 = demote)."
  [current-duration delta]
  (let [current (normalize-duration current-duration)
        idx (.indexOf duration-order current)
        new-idx (cond
                  (pos? delta) (min (+ idx delta) (dec (count duration-order)))
                  (neg? delta) (max (+ idx delta) 0)
                  :else idx)
        new-dur (nth duration-order new-idx)]
    {:new-duration new-dur
     :changed? (not= new-dur current)
     :at-boundary? (= new-idx idx)}))

(defn valid-duration?
  "Check if duration string is valid."
  [duration]
  (contains? (set duration-order) duration))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> calculate-expires
      [:=> [:cat [:any {:gen/schema [:maybe ms/DurationName]}]]

       [:maybe [:string {:gen/elements ["2026-11-19T00:00:00Z"]}]]])

(m/=> shift-duration
      ;; An unknown current duration indexes -1: a promote lands on "ephemeral"
      ;; and a demote or a 0 delta throws (nth -1). Input is the documented domain.
      [:=> [:cat [:maybe ms/DurationName] [:int {:gen/min -3 :gen/max 3}]] ms/ShiftResult])

(m/=> valid-duration? [:=> [:cat :any] :boolean])
