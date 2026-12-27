(ns hive-mcp.server.warmup
  "The server's WARM-UP gate: is this process still booting?

   A hive-mcp restart spends 20-26 s inside Integrant init (addon mount,
   extension loading, embedding warm-up). A ling resumed inside that window
   calls a tool, the call lands on a handler that is not ready, and the
   CALLER's deadline expires: the timeout kills the ling instead of the call
   waiting. This namespace is the one fact behind the fix, so two things can
   be built on it:

     - `await-or-answer`  wait for readiness within the call's own budget, and
     - `warming-up-payload`  a typed `warming-up` payload naming `retry-in-s`
                          when the budget is spent, which the agent backend's
                          loop retries instead of dying on a timeout.

   State is ONE atom, deliberately dependency-light (no config, no registry,
   no telemetry): `hive-mcp.server.core` writes it on the boot thread and
   `hive-mcp.server.routes.middleware` and `hive-mcp.agent.executor` read it
   on every tool call.

   Before any boot records anything the gate is OPEN (`ready?` true): a REPL,
   a test, and a build that never went through `server.core/start!` behave
   exactly as before. Only an explicit `mark-warming!` closes it, so nothing
   is refused by accident.

   Wire shape (both readers agree on it — do not fork it):

     MCP content   [{:type \"text\" :isError true
                     :text \"{\\\"error\\\":\\\"warming-up\\\",...}\"}]
     delegation    {:success false :error \"...\" :warming-up {...}}

   The delegation map carries the typed sub-map as data so the agent
   backend's bridge needs no parsing; the MCP text is JSON so a client reads
   the same fields."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Knobs
;; =============================================================================

(def default-wait-ms
  "How long one tool call waits for the gate to open before it answers
   `warming-up`. Comfortably above the measured 20-26 s boot, so a call that
   arrives at t=0 waits and succeeds instead of bouncing. Overridable per call
   and by HIVE_WARMUP_WAIT_MS."
  30000)

(def max-wait-ms
  "Ceiling on the wait, whatever the caller asked for."
  120000)

(def default-retry-s
  "Seconds a `warming-up` answer tells the caller to wait before retrying.
   Overridable by HIVE_WARMUP_RETRY_S or the opts of `warming-up-answer`."
  5)

(def poll-ms
  "How often a waiting call re-reads the gate while the boot thread works."
  100)

(def ^:private env-wait-ms "HIVE_WARMUP_WAIT_MS")
(def ^:private env-retry-s "HIVE_WARMUP_RETRY_S")

(defn- env-long
  "Long value of environment variable NAME, or nil when unset or unparsable."
  [name]
  (let [v (System/getenv name)]
    (when (and (string? v) (re-matches #"\d+" v))
      (parse-long v))))

(defn wait-budget-ms
  "The wait budget a call gets when it names none: HIVE_WARMUP_WAIT_MS, else
   `default-wait-ms`, clamped to [0 max-wait-ms]. Pure."
  []
  (let [v (or (env-long env-wait-ms) default-wait-ms)]
    (max 0 (min max-wait-ms v))))

(m/=> wait-budget-ms [:=> [:cat] [:int {:min 0}]])

(defn retry-after-s
  "Seconds a `warming-up` answer asks the caller to wait: HIVE_WARMUP_RETRY_S,
   else `default-retry-s`, never below 1. Pure."
  []
  (max 1 (or (env-long env-retry-s) default-retry-s)))

(m/=> retry-after-s [:=> [:cat] [:int {:min 1}]])

;; =============================================================================
;; Schemas
;; =============================================================================

(def Gate
  "The warm-up state: open (`:warming? false`) or closed (`:warming? true`)."
  [:map
   [:warming? :boolean]
   [:since-ms {:optional true} [:maybe :int]]
   [:ready-at-ms {:optional true} [:maybe :int]]
   [:reason {:optional true} [:maybe :keyword]]
   [:boot-id {:optional true} [:maybe :string]]])

(def WarmupReport
  "What a read-only probe answers. `:ready?` is the gate itself; `:warming?`
   its complement, kept as its own key because a JSON reader should not have
   to negate. `:retry-in-s` is meaningful only while warming."
  [:map
   [:ready? :boolean]
   [:warming? :boolean]
   [:elapsed-ms {:optional true} [:maybe :int]]
   [:boot-ms {:optional true} [:maybe :int]]
   [:retry-in-s {:optional true} [:maybe [:int {:min 1}]]]
   [:reason {:optional true} [:maybe :keyword]]
   [:summary :string]])

;; =============================================================================
;; State
;; =============================================================================

(defonce ^:private gate*
  ;; nil until a boot closes it: an absent state is an OPEN gate.
  (atom nil))

(defn- now-ms [] (System/currentTimeMillis))

(defn reset-warmup!
  "Forget the warm-up state: the gate is open again. Test seam, and what a
   test-runner or a REPL calls after a boot it did not intend to simulate."
  []
  (reset! gate* nil)
  nil)

(m/=> reset-warmup! [:=> [:cat] :nil])

(defn mark-warming!
  "Close the gate: this process is booting. Returns the new state.

   `reason` is a keyword for a human reading the readiness probe (`:boot`
   default, `:stopping`, `:reload`). A second post without a `reset!` keeps
   the FIRST `:since-ms` so a slow boot's elapsed time stays honest."
  ([] (mark-warming! {:reason :boot}))
  ([{:keys [reason now] :or {reason :boot now (now-ms)}}]
   (let [state (swap! gate*
                      (fn [old]
                        (if (:warming? old)
                          old
                          {:warming?   true
                           :since-ms   (long now)
                           :reason     reason
                           :boot-id    (str (random-uuid))})))]
     (log/info "warm-up gate closed: this server is booting"
               {:reason reason :since-ms (:since-ms state)})
     state)))

(m/=> mark-warming! [:function [:=> [:cat] Gate] [:=> [:cat [:maybe :map]] Gate]])

(defn mark-ready!
  "Open the gate: the boot finished and the server serves. Returns the state.
   Idempotent; a call on an already-open gate records nothing."
  ([] (mark-ready! {:now (now-ms)}))
  ([{:keys [now] :or {now (now-ms)}}]
   (let [state (swap! gate*
                      (fn [old]
                        (let [old (or old {})]
                          {:warming?    false
                           :since-ms    (:since-ms old)
                           :ready-at-ms (long now)
                           :reason      nil
                           :boot-id     (:boot-id old)})))]
     (when (:since-ms state)
       (log/info "warm-up gate open: boot finished"
                 {:boot-ms (- ^long (:ready-at-ms state) ^long (:since-ms state))}))
     state)))

(m/=> mark-ready! [:function [:=> [:cat] Gate] [:=> [:cat [:maybe :map]] Gate]])

(defn warming?
  "True while the gate is closed. Never throws."
  []
  (boolean (:warming? @gate*)))

(m/=> warming? [:=> [:cat] :boolean])

(defn ready?
  "True when the gate is open: absent state counts as ready."
  []
  (not (warming?)))

(m/=> ready? [:=> [:cat] :boolean])

;; =============================================================================
;; Read-only probe
;; =============================================================================

(defn snapshot
  "The warm-up state as data, for a read-only probe and for logs."
  ([] (snapshot (now-ms)))
  ([now]
   (let [{:keys [warming? since-ms ready-at-ms reason]} @gate*
         now (long now)]
     (cond
       (and warming? since-ms)
       {:ready?     false
        :warming?   true
        :elapsed-ms (- now ^long since-ms)
        :retry-in-s (retry-after-s)
        :reason     reason
        :summary    (str "server is warming up (" (quot (- now ^long since-ms) 1000)
                         " s elapsed); retry in " (retry-after-s) " s")}

       (and (not warming?) since-ms ready-at-ms)
       {:ready?     true
        :warming?   false
        :boot-ms    (- ^long ready-at-ms ^long since-ms)
        :elapsed-ms (- now ^long ready-at-ms)
        :summary    (str "server ready (boot took "
                         (quot (- ^long ready-at-ms ^long since-ms) 1000) " s)")}

       :else
       {:ready?   true
        :warming? false
        :summary  "server ready (no boot recorded in this process)"}))))

(m/=> snapshot [:function [:=> [:cat] WarmupReport] [:=> [:cat :int] WarmupReport]])

;; =============================================================================
;; Waiting
;; =============================================================================

(defn wait-for-ready
  "Wait up to `budget-ms` for the gate to open. Returns the state as data:

     {:ready? true :waited-ms n}                 the gate opened (or was open)
     {:ready? false :waited-ms n :elapsed-ms n}   still warming at the deadline

   A budget of 0 reads the gate once, so a caller can probe without blocking.
   Never throws: an interrupted wait answers the last reading rather than
   propagating."
  ([] (wait-for-ready (wait-budget-ms)))
  ([budget-ms]
   (let [budget (max 0 (long (or budget-ms 0)))
         t0     (now-ms)
         deadline (+ t0 budget)]
     (loop []
       (let [now (now-ms)]
         (cond
           (ready?)
           {:ready? true :waited-ms (- now t0)}

           (>= now deadline)
           (assoc (snapshot now) :waited-ms (- now t0))

           :else
           (do (try (Thread/sleep (long (min poll-ms (max 1 (- deadline now)))))
                    (catch InterruptedException _ (.interrupt (Thread/currentThread))))
               (recur))))))))

(m/=> wait-for-ready
      [:function [:=> [:cat] :map] [:=> [:cat [:maybe :int]] :map]])

;; =============================================================================
;; The typed answer
;; =============================================================================

(def error-code "warming-up")

(defn warming-up-payload
  "The typed `warming-up` payload as data: `{:error \"warming-up\"
   :retry-in-s n :elapsed-ms n :message s}`."
  ([] (warming-up-payload {}))
  ([{:keys [retry-in-s elapsed-ms message]}]
   (let [r (max 1 (long (or retry-in-s (retry-after-s))))
         e (or elapsed-ms (:elapsed-ms (snapshot)))]
     (cond-> {:error       error-code
              :retry-in-s  r
              :message     (or message
                               (str "hive-mcp is warming up"
                                    (when e (str " (" (quot (long e) 1000) " s elapsed)"))
                                    "; retry in " r " s"))}
       e (assoc :elapsed-ms (long e))))))

(m/=> warming-up-payload
      [:function [:=> [:cat] :map] [:=> [:cat [:maybe :map]] :map]])

(defn warming-up-content
  "The MCP content array for a call refused while the server warms up: one
   text block holding `warming-up-payload` as JSON, marked `:isError true`."
  ([] (warming-up-content {}))
  ([opts]
   [{:type    "text"
     :isError true
     :text    (json/write-str (warming-up-payload opts))}]))

(m/=> warming-up-content
      [:function [:=> [:cat] [:vector :map]] [:=> [:cat [:maybe :map]] [:vector :map]]])

(defn warming-up-result
  "The DELEGATION answer for a call refused while the server warms up:
   `{:success false :error <message> :warming-up <payload>}`. The typed
   sub-map is what the agent backend's bridge keys its retry on."
  ([] (warming-up-result {}))
  ([opts]
   (let [p (warming-up-payload opts)]
     {:success    false
      :error      (:message p)
      :warming-up p})))

(m/=> warming-up-result
      [:function [:=> [:cat] :map] [:=> [:cat [:maybe :map]] :map]])

(defn await-or-answer
  "Wait for the gate within BUDGET-MS and answer either nil (the gate is open:
   run the call) or `warming-up-payload` (the budget is spent: refuse it).

   ONE decision, in one place, for both call lanes (the MCP middleware chain
   and agent delegation), so they cannot drift."
  ([] (await-or-answer (wait-budget-ms)))
  ([budget-ms]
   (when (warming?)
     (let [r (wait-for-ready budget-ms)]
       (when-not (:ready? r)
         (warming-up-payload {:elapsed-ms (:elapsed-ms r)}))))))

(def ^:private deadline-param-keys
  "The argument names a caller uses to state its OWN deadline, as they arrive
   keywordized or as wire strings: a per-call timeout. One of these is the
   budget a warming call may wait inside, so the wait never outlives the
   deadline the call was given."
  [:timeout_ms :timeout-ms "timeout_ms" "timeout-ms"])

(defn- positive-long
  "`v` as a positive long, or nil. A string number is parsed; junk is nil."
  [v]
  (let [n (cond (integer? v) (long v)
                (number? v)   (some-> (double v) long)
                (string? v)   (some-> (str/trim v) parse-long)
                :else         nil)]
    (when (and n (pos? n)) n)))

(defn budget-for
  "The wait budget a call with ARGS gets: its own declared `timeout_ms` when
   it is smaller, else `wait-budget-ms`, clamped to [0 max-wait-ms]. A call
   with no deadline waits the default."
  ([] (budget-for {}))
  ([args]
   (let [own    (some->> deadline-param-keys
                         (some (fn [k] (positive-long (get args k)))))
         budget (or (env-long env-wait-ms) default-wait-ms)]
     (long (max 0 (min max-wait-ms
                       (if (and own (< own budget)) own budget)))))))

(m/=> budget-for
      [:function [:=> [:cat] [:int {:min 0}]] [:=> [:cat [:maybe :map]] [:int {:min 0}]]])

(m/=> await-or-answer
      [:function [:=> [:cat] [:maybe :map]] [:=> [:cat [:maybe :int]] [:maybe :map]]])
