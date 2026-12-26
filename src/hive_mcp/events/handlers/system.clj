(ns hive-mcp.events.handlers.system
  "Event handlers for system-level events (Telemetry Phase 1).

   Handles:
   - :system/error - Structured error telemetry"

  (:require [hive-mcp.events.core :as ev]
            [taoensso.timbre :as log]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; :system/error Handler
;; =============================================================================

(defn- handle-system-error
  "Handle :system/error event - emit structured error for telemetry.

   Produces :emit-system-error effect to:
   1. Log with structured format
   2. Emit to WebSocket channel
   3. Store in DataScript

   Event shape:
   [:system/error {:error-type :harvest-failed
                   :source \"hooks/harvest-session-progress\"
                   :message \"Emacs unreachable\"
                   :context {:fn \"...\"}}]"
  [_coeffects [_ error-data]]
  (log/debug "[SYSTEM] Error event received:" (:error-type error-data))
  {:emit-system-error error-data})

;; =============================================================================
;; Registration
;; =============================================================================

(defonce ^:private *registered (atom false))

(defn register-handlers!
  "Register system event handlers. Call at startup.

   Handlers registered:
   - :system/error - Structured error telemetry

   Safe to call multiple times, and it REGISTERS every time: `reg-event` is
   addressed by key and last-writer-wins. The `defonce`'d flag used to skip the
   body, which meant a hot reload could not rewire this handler -- the namespace
   loaded, the registry kept the old closure, and nothing said so. Kanban
   20260916134011-1246379c.

   Returns true."
  []
  (let [first? (not @*registered)]
    (ev/reg-event :system/error [] handle-system-error)
    (reset! *registered true)
    (when first?
      (log/info "[hive-events] System handlers registered: :system/error"))
    true))

(m/=> register-handlers! [:=> [:cat] [:= true]])

(defn reset-registration!
  "Reset registration state. Primarily for testing."
  []
  (reset! *registered false))

(m/=> reset-registration! [:=> [:cat] [:= false]])
