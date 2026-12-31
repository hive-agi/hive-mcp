(ns hive-mcp.server.routes.async-ack
  "The acknowledgement an async:true tool call returns at once."
  (:require [hive-mcp.server.routes.async-task.schema :as s]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def result-via
  "Where the caller finds the result of a queued call."
  "---TOOLRESULT--- block on your next hive call; pass async:false to get the result inline")

(defn ack
  "Ack map for a queued call: {:queued true :task-id :tool :result-via}, plus
   :timeout-ms when given, :durable false when the submission journal could
   not be written, and :waits-behind {:lane :running :queued} when the call
   has no free slot and starts only after others have ended."
  ([task-id tool-name timeout-ms durable?]
   (ack task-id tool-name timeout-ms durable? nil))
  ([task-id tool-name timeout-ms durable? waits-behind]
   (cond-> {:queued true :task-id task-id :tool tool-name :result-via result-via}
     timeout-ms     (assoc :timeout-ms timeout-ms)
     (not durable?) (assoc :durable false)
     waits-behind   (assoc :waits-behind waits-behind))))

(def Ack
  "The acknowledgement of a queued call."
  [:map
   [:queued [:= true]]
   [:task-id :any]
   [:tool :any]
   [:result-via :string]
   [:timeout-ms {:optional true} :any]
   [:durable {:optional true} [:= false]]
   [:waits-behind {:optional true} s/WaitsBehind]])

(m/=> ack [:function
           [:=> [:cat :any :any :any :any] Ack]
           [:=> [:cat :any :any :any :any [:maybe s/WaitsBehind]] Ack]])
