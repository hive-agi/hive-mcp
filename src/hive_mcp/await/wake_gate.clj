(ns hive-mcp.await.wake-gate
  "What a wake asks and says when it starts a successor.

   Before an attempt, the registry asks the extension :await/wake-gate whether
   the owner may be resumed now. The answer nil means yes; a text says what the
   wake waits for. A wake that waits spends no attempt and is asked again.
   Without the extension every wake goes.

   While a successor is started, `*successor*` names it. Only the wake binds it,
   so a spawn that merely carries a successor's name gets none of its rights."
  (:require [hive-mcp.extensions.registry :as ext]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def extension-key :await/wake-gate)

(defn why-wait
  "What the wake of `owner` waits for, or nil when it may go. A gate that throws
   holds no wake back."
  [owner]
  (when-let [gate (ext/get-extension extension-key)]
    (try (gate owner)
         (catch Throwable t
           (log/warn t "await: the wake gate failed; the wake goes")
           nil))))

(m/=> why-wait [:=> [:cat :map] [:maybe :string]])

(def ^:dynamic *successor*
  "The name of the ling a wake is starting on this thread, else nil."
  nil)

(defn starting?
  "Is a wake starting the ling `ling-name` right now? The name is compared because
   the threads of the successor inherit the binding."
  [ling-name]
  (and (some? *successor*) (= *successor* ling-name)))

(m/=> starting? [:=> [:cat [:maybe :string]] :boolean])

(def ^:dynamic *wanted?*
  "0-arg port: is the awaiter whose wake runs on this thread still waiting for its
   successor? The registry binds it around an attempt."
  (constantly true))

(defn called-off?
  "Is a wake starting the ling `ling-name` right now, for a wait that was cancelled
   meanwhile? Asked by the spawn path right before the ling starts."
  [ling-name]
  (and (starting? ling-name) (not (*wanted?*))))

(m/=> called-off? [:=> [:cat [:maybe :string]] :boolean])
