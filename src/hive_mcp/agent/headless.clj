(ns hive-mcp.agent.headless
  "Headless ling process management - subprocess-based Claude Code instances."
  (:require [clojure.string :as str]
            [hive-mcp.agent.ring-buffer :as rb]
            [hive-dsl.result :as result]
            [hive-mcp.protocols.lifecycle :as lifecycle]
            [hive-spi.swarm.guards :as guards]
            [hive-mcp.system.registry :as reg]
            [taoensso.timbre :as log]
            [hive-mcp.agent.identity :as agent-identity]
            [hive-mcp.system.child-scope :as child-scope]
            [malli.core :as m]
            [hive-mcp.context.request :as request-ctx]
            [hive-ttracking.tracecontext :as tc]
            [clojure.data.json :as json])
  (:import [java.lang ProcessBuilder]
           [java.io BufferedReader InputStreamReader BufferedWriter OutputStreamWriter]
           [java.util.concurrent ConcurrentHashMap]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>

(declare dispatch-via-stdin! settle-exit! await-output-settle)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; ===========================================================================
;; Ring Buffer (delegates to hive-mcp.agent.ring-buffer)
;; ===========================================================================

(def ^:const default-buffer-capacity rb/default-buffer-capacity)
(def create-ring-buffer #'rb/create-ring-buffer)
(def ring-buffer-append! #'rb/ring-buffer-append!)
(def ring-buffer-contents #'rb/ring-buffer-contents)
(def ring-buffer-contents-since #'rb/ring-buffer-contents-since)
(def ring-buffer-stats #'rb/ring-buffer-stats)

;; ===========================================================================
;; Process Registry
;; ===========================================================================

(defonce ^:private ^ConcurrentHashMap process-registry
  (ConcurrentHashMap.))

(defonce ^:private shutdown-hook-registered?
  (atom false))

(defonce ^:private watchdog-state
  (atom {:running? false
         :sweep-count 0
         :last-sweep-at nil
         :last-cleaned []}))

(def ^:private ^:const watchdog-interval-s
  "Watchdog sweep interval in seconds."
  30)

(def ^:private ^:const drain-timeout-ms
  "Max time (ms) to drain reader output after process death."
  60000)

;; ===========================================================================
;; Result DSL Helpers
;; ===========================================================================

(defn- unwrap!
  "Convert a Result to its :ok value, or throw ex-info on :error.
   Maintains backward-compatible exception API for public functions.
   Uses if-let (scc-free) for CC optimization."
  [r]
  (if-let [v (when (contains? r :ok) (:ok r))]
    v
    (when-not (contains? r :ok)
      (let [msg (if-let [m (:message r)] m (name (:error r)))
            data (dissoc r :error :message :cause)]
        (if-let [cause (:cause r)]
          (throw (ex-info msg data cause))
          (throw (ex-info msg data)))))))

(defn- require-entry
  "Get registry entry for ling-id, returning Result."
  [ling-id]
  (if-let [entry (.get process-registry ling-id)]
    (result/ok entry)
    (result/err :headless/not-found
                {:ling-id ling-id
                 :message "Headless ling not found in registry"})))

(defn- require-not-registered
  "Ensure ling-id is NOT already in registry with a LIVE process, returning
   Result. A row whose process is already dead is not a name in use: its exit
   is classified (its result still lands under its task id), the entry is
   removed, and the name is reused instead of refused. Only a live process
   refuses the spawn."
  [ling-id]
  (if-let [entry (.get process-registry ling-id)]
    (let [^Process process (:process entry)]
      (if (and process (.isAlive process))
        (result/err :headless/duplicate-id
                    {:ling-id ling-id
                     :message "Headless ling already exists with this ID"})
        (do
          (when process
            (result/guard Exception nil (settle-exit! ling-id process entry)))
          (.remove process-registry ling-id)
          (log/info "Replaced a dead headless entry so the name can be reused"
                    {:ling-id ling-id})
          (result/ok ling-id))))
    (result/ok ling-id)))

(defn- require-alive
  "Check that process in entry is alive, returning Result with the process."
  [ling-id entry]
  (let [^Process process (:process entry)]
    (if-let [_ (when-not (.isAlive process) :dead)]
      (result/err :headless/not-alive
                  {:ling-id ling-id
                   :pid (.pid process)
                   :message "Headless ling process is not alive"})
      (result/ok process))))

;; ===========================================================================
;; Internal Helpers
;; ===========================================================================

(defn- register-shutdown-hook!
  "Register a JVM shutdown hook to stop watchdog and kill all headless processes."
  []
  (when (compare-and-set! shutdown-hook-registered? false true)
    (.addShutdownHook
     (Runtime/getRuntime)
     (Thread.
      (fn []
        (log/info "JVM shutdown hook: killing" (.size process-registry) "headless processes")
        (doseq [[ling-id entry] process-registry]
          (let [res (result/guard Exception nil
                                  (when-let [^Process process (:process entry)]
                                    (when (.isAlive process)
                                      (log/info "Killing headless process" {:ling-id ling-id :pid (.pid process)})
                                      (.destroyForcibly process))))]
            (when-let [err (::result/error (meta res))]
              (log/warn "Failed to kill headless process on shutdown"
                        {:ling-id ling-id :error (:message err)})))))
      "hive-headless-shutdown-hook"))
    (log/info "Registered JVM shutdown hook for headless processes")))

(defn- next-drain-deadline
  "Pure: the deadline (epoch ms) after which a reader of a dead process stops.
   An already-set DEADLINE is kept; a live process has none; a process seen dead
   for the first time gets `now + drain-ms`."
  [deadline dead? now drain-ms]
  (cond
    deadline deadline
    dead?    (+ now drain-ms)
    :else    nil))

(m/=> next-drain-deadline
      [:=> [:cat [:maybe :int] :boolean :int :int] [:maybe :int]])

(defn- reader-action
  "Pure: what a stream reader does next.
   :stop  -- the drain deadline has passed
   :sleep -- the process is dead and no data is ready, poll again later
   :read  -- read a line (live process, or a drain read with data available)"
  [deadline dead? ready? now]
  (cond
    (and deadline (> now deadline)) :stop
    (and dead? (not ready?))        :sleep
    :else                           :read))

(m/=> reader-action
      [:=> [:cat [:maybe :int] :boolean :boolean :int] [:enum :stop :sleep :read]])

(defn- read-stream-lines!
  "Boundary: pump lines from READER into BUFFER until EOF or the drain deadline.
   After process death, reads remaining output for up to `drain-timeout-ms`."
  [^BufferedReader reader buffer label ling-id ^Process process]
  (loop [deadline nil]
    (let [dead? (not (.isAlive process))
          now (System/currentTimeMillis)
          deadline' (next-drain-deadline deadline dead? now drain-timeout-ms)]
      (when (and dead? (nil? deadline))
        (log/debug (str "Headless " label " process died, draining")
                   {:ling-id ling-id :drain-ms drain-timeout-ms}))
      (case (reader-action deadline' dead? (and dead? (.ready reader)) (System/currentTimeMillis))
        :stop  (log/info (str "Headless " label " drain timeout reached")
                         {:ling-id ling-id})
        :sleep (do (Thread/sleep 1000)
                   (recur deadline'))
        :read  (when-let [line (.readLine reader)]
                 (ring-buffer-append! buffer line)
                 (when (str/includes? line "error")
                   (log/debug (str "Headless " label " [" ling-id "]: " line)))
                 (recur deadline'))))))

(defn- run-stream-reader!
  "Thread body: pump the stream, then log how the reader ended."
  [reader buffer label ling-id process]
  (try
    (read-stream-lines! reader buffer label ling-id process)
    (log/debug (str "Headless " label " reader exited") {:ling-id ling-id})
    (catch java.io.IOException _
      (log/debug (str "Headless " label " stream closed") {:ling-id ling-id}))
    (catch InterruptedException _
      (log/debug (str "Headless " label " reader interrupted") {:ling-id ling-id}))
    (catch Exception e
      (log/warn (str "Headless " label " reader error")
                {:ling-id ling-id :error (.getMessage e)}))))

(defn- start-stream-reader!
  "Start a daemon thread reading lines from a stream into a ring buffer.
   Includes drain timeout: after process death, reads remaining output
   for up to `drain-timeout-ms` before exiting."
  [stream buffer label ling-id ^Process process]
  (let [reader (BufferedReader. (InputStreamReader. stream))
        thread (Thread. ^Runnable #(run-stream-reader! reader buffer label ling-id process)
                        (str "hive-headless-" label "-" ling-id))]
    (.setDaemon thread true)
    (.start thread)
    thread))

(defn- build-command-parts
  "Build command parts for spawning a headless ling."
  [claude-cmd model task system-prompt]
  (let [claude-like? (str/includes? (or claude-cmd "claude") "claude")
        openrouter-model? (and model
                               (not= model "claude")
                               claude-like?)]
    (cond-> [(or claude-cmd "claude")]
      claude-like? (conj "-p")
      (and task claude-like?) (conj task)
      claude-like? (conj "--output-format" "stream-json" "--verbose"
                        "--permission-mode" "acceptEdits")
      openrouter-model? (conj "--model" model)
      (and system-prompt claude-like?) (conj "--append-system-prompt" system-prompt)
      (and task (not claude-like?)) (conj task))))

;; ===========================================================================
;; Spawn Helpers (decomposed from spawn-headless!)
;; ===========================================================================

(def ^:private forwarded-env-vars
  "Parent env vars to explicitly forward to child ProcessBuilder.
   These are critical for child ling operation and would be lost
   if the child's env were ever constructed fresh (not inherited)."
  ["OPENROUTER_API_KEY"
   "BB_MCP_NREPL_PORT"
   "OLLAMA_HOST"
   "HOME"
   "PATH"
   "TERM"])

(def withheld-env-vars
  "Env vars a child ling never receives, inherited or forwarded: each one
   would move a Claude, OpenAI or Kimi CLI off its OAuth subscription onto
   API-key billing or onto another endpoint."
  ["ANTHROPIC_API_KEY" "ANTHROPIC_AUTH_TOKEN" "ANTHROPIC_BASE_URL"
   "OPENAI_API_KEY" "MOONSHOT_API_KEY" "KIMI_API_KEY"])

(defonce ^:private trace-random
  ;; One SecureRandom for every span id a spawn draws (not one per spawn).
  (delay (tc/secure-random-fn)))

(defn trace-env
  "STD-04 O1: {\"TRACEPARENT\" ..} (and \"TRACESTATE\" when non-empty) for a
   child of the W3C trace context bound in the request context (:trace):
   same trace-id, flags and tracestate, fresh parent-id.

   Carrier rules: the child ling reads env TRACEPARENT / TRACESTATE (the
   upper-cased W3C header names). Nothing is invented outside a trace: empty
   when no valid context is bound. Fail open: any failure gives {} and the
   spawn proceeds untraced. The 0-arity draws from one shared SecureRandom."
  ([] (try (trace-env (:trace (request-ctx/request-ctx)) @trace-random)
           (catch Throwable _ {})))
  ([trace-ctx random-fn]
   (try
     (let [child (when trace-ctx (tc/child trace-ctx (tc/new-span-id random-fn)))]
       (into {} (map (fn [[k v]] [(str/upper-case k) v])) (tc/->headers child)))
     (catch Throwable _ {}))))

(m/=> trace-env [:function
                 [:=> [:cat] [:map-of :string :string]]
                 [:=> [:cat [:maybe map?] ifn?] [:map-of :string :string]]])

(defn build-child-env
  "Build environment variable map for a child ling process. Not pure: it
   reads the process environment, the bound request context (:trace) and a
   SecureRandom (TRACEPARENT span id); it performs no writes.

   Merges (in priority order, later wins):
   1. Forwarded parent env vars (OPENROUTER_API_KEY, etc.)
   2. Child-ling guard vars (HIVE_MCP_ROLE, HIVE_LING_DEPTH)
   3. Project dir (BB_MCP_PROJECT_DIR from cwd)
   4. Model override (OPENROUTER_MODEL when non-claude)
   5. Caller-provided env-extra, minus the reserved identity names
   6. Agent identity (CLAUDE_SWARM_SLAVE_ID = ling-id, always) and the spawn
      credential (HIVE_AGENT_CREDENTIAL). The server sets these last, so
      env-extra cannot override the slave id.
   and then drops every `withheld-env-vars` name, env-extra included.

   The credential is `:credential` when given. A backend that forwards only
   env-extra (hive-claude's process backend) carries the server-minted value
   inside it, put there by the spawn pipeline, so that value is kept when no
   `:credential` is given. It cannot be used to impersonate: a credential is
   bound to one agent id, and the slave id beside it is forced to `ling-id`."
  [ling-id {:keys [cwd env-extra model credential]}]
  (let [parent-vars (reduce (fn [m var-name]
                              (if-let [v (System/getenv var-name)]
                                (assoc m var-name v)
                                m))
                            {}
                            forwarded-env-vars)
        guard-vars (guards/child-ling-env)
        credential (or credential
                       (some (fn [[k v]] (when (= agent-identity/credential-env (name k)) (str v)))
                             env-extra))]
    (-> (cond-> (merge parent-vars guard-vars)
          cwd (assoc "BB_MCP_PROJECT_DIR" cwd)
          (and model (not= model "claude")) (assoc "OPENROUTER_MODEL" model))
        (merge (agent-identity/child-env env-extra ling-id credential))
        (merge (trace-env))
        (#(apply dissoc % withheld-env-vars)))))

(defn- configure-process-env!
  "Set up ProcessBuilder environment variables.

   Removes `withheld-env-vars` from the inherited environment, then applies
   build-child-env (pure calculation) to the ProcessBuilder's mutable
   environment."
  [^ProcessBuilder pb ling-id opts]
  (let [env (.environment pb)
        child-env (build-child-env ling-id opts)]
    (doseq [k withheld-env-vars]
      (.remove env k))
    (doseq [[k v] child-env]
      (.put env k v))))

(defn- create-process-builder
  "Create and configure a ProcessBuilder for headless ling.

   The argv goes through `child-scope/child-argv`, so the ling (and every
   build it starts) lands in a sibling ManagedOOMPreference=none user scope
   instead of the server's avoid scope when systemd-run is available.

   The builder holds the PLAIN argv: the scope prefix is applied at start
   time by `child-scope/start!` (see `start-process!`), once the child's
   environment is known, so the command is resolved against the PATH the
   child will see and a scope that fails to start is retried plain. The
   probe and prefix are read from `child-scope/*probe*` and
   `child-scope/*prefix*` at call time, the seam tests bind."
  [cmd-parts cwd]
  (doto (ProcessBuilder. ^java.util.List (vec cmd-parts))
    (.directory (java.io.File. ^String cwd))
    (.redirectErrorStream false)))

(defn- start-process!
  "Start the subprocess, returning Result.

   Started through `child-scope/start!`: scoped when available, plain when
   the command does not resolve (so a missing executable is still a
   :headless/spawn-failed error here, not a pid for a process that dies) or
   when systemd-run could not start the scope."
  [^ProcessBuilder pb ling-id cwd model cmd-parts]
  (try
    (result/ok (child-scope/start! pb))
    (catch Exception e
      (result/err :headless/spawn-failed
                  {:ling-id ling-id
                   :cwd cwd
                   :model model
                   :cmd cmd-parts
                   :message (str "Failed to start headless ling process: " (.getMessage e))
                   :cause e}))))

(defn- wire-streams!
  "Set up stream readers, buffers, and stdin writer for a process."
  [^Process process ling-id buffer-capacity]
  (let [stdout-buf (create-ring-buffer buffer-capacity)
        stderr-buf (create-ring-buffer buffer-capacity)]
    {:stdout-buffer stdout-buf
     :stderr-buffer stderr-buf
     :stdin-writer (BufferedWriter. (OutputStreamWriter. (.getOutputStream process)))
     :stdout-reader-thread (start-stream-reader! (.getInputStream process) stdout-buf "stdout" ling-id process)
     :stderr-reader-thread (start-stream-reader! (.getErrorStream process) stderr-buf "stderr" ling-id process)}))

(defn- build-registry-entry
  "Build the registry entry map for a spawned process. TASK-ID, when the
   spawn carries one, is kept so the process's exit is journaled as that
   task's result."
  [^Process process streams {:keys [cwd model task-id]}]
  (merge streams
         {:process process
          :pid (.pid process)
          :cwd cwd
          :model model
          :task-id task-id
          :started-at (System/currentTimeMillis)}))

(defn- build-spawn-result
  "Build the public spawn result map."
  [ling-id ^Process process streams model]
  {:ling-id ling-id
   :pid (.pid process)
   :process process
   :stdout-buf (:stdout-buffer streams)
   :stderr-buf (:stderr-buffer streams)
   :model model})

;; ===========================================================================
;; Kill Helpers (decomposed from kill-headless!)
;; ===========================================================================

(defn- terminate-process!
  "Terminate process gracefully or forcibly."
  [^Process process {:keys [force? timeout-ms ling-id pid]
                     :or {timeout-ms 5000}}]
  (if force?
    (.destroyForcibly process)
    (do
      (.destroy process)
      (when-not (.waitFor process timeout-ms java.util.concurrent.TimeUnit/MILLISECONDS)
        (log/warn "Headless ling didn't exit gracefully, force-killing"
                  {:ling-id ling-id :pid pid})
        (.destroyForcibly process)))))

(defn- await-exit-code
  "Wait for process exit and return exit code (-1 on timeout)."
  [^Process process]
  (result/guard Exception -1
                (.waitFor process 5000 java.util.concurrent.TimeUnit/MILLISECONDS)
                (.exitValue process)))

;; ===========================================================================
;; Exit classification — a finished process keeps its result
;; ===========================================================================

(def ExitVerdict
  "What `exit-verdict` answers for one headless process exit."
  [:map
   [:exit-code :int]
   [:status [:enum :completed :dead]]
   [:result [:maybe :string]]
   [:cause [:maybe :string]]])

(defn- json-event
  "One stdout line read as a stream-json event map, or nil when it is not a
   JSON object line."
  [line]
  (when (and (string? line) (str/starts-with? (str/trim line) "{"))
    (result/guard Exception nil
                  (let [v (json/read-str line :key-fn keyword)]
                    (when (map? v) v)))))

(defn- assistant-text
  "The text content of an `assistant` stream-json event, or nil."
  [ev]
  (let [content (get-in ev [:message :content])]
    (when (sequential? content)
      (not-empty (str/join "" (keep #(when (and (= "text" (:type %))
                                                (string? (:text %)))
                                       (:text %))
                                     content))))))

(defn result-event
  "The last stream-json `result` event among STDOUT-LINES (each a line
   string), or nil when the process emitted none. Pure."
  [lines]
  (->> lines
       (keep json-event)
       (filter #(= "result" (some-> (:type %) name)))
       last))

(m/=> result-event [:=> [:cat [:sequential :any]] [:maybe :map]])

(defn final-message
  "The final assistant text of STDOUT-LINES: the result event's `:result` when
   it carries one, else the last assistant event's text. nil when the run left
   no message. Pure."
  [lines]
  (let [events (->> lines (keep json-event) (reverse))]
    (or (some (fn [ev]
                (when (and (= "result" (some-> (:type ev) name))
                           (string? (:result ev))
                           (not (str/blank? (:result ev))))
                  (:result ev)))
              events)
        (some (fn [ev]
                (when (= "assistant" (some-> (:type ev) name))
                  (assistant-text ev)))
              events))))

(m/=> final-message [:=> [:cat [:sequential :any]] [:maybe :string]])

(defn exit-verdict
  "Pure: what a headless process EXIT-CODE means for its ling, given its
   stdout LINES and its STDERR-TAIL (the last non-blank stderr line, or nil).
   A clean exit (0) whose result event does not report an error is
   :completed, carrying the final message. Any other exit is :dead, carrying
   the cause: the result event's error text, else the stderr tail, else the
   exit code. Returns {:exit-code :status :result :cause}."
  [exit-code lines stderr-tail]
  (let [ev (result-event lines)
        reported-error? (true? (:is_error ev))
        result-text (when (and (string? (:result ev)) (not (str/blank? (:result ev))))
                      (:result ev))
        code (long (or exit-code -1))
        clean? (and (zero? code) (not reported-error?))
        tail (not-empty (str/trim (str stderr-tail)))]
    {:exit-code code
     :status (if clean? :completed :dead)
     :result (when clean? (or result-text (final-message lines)))
     :cause (when-not clean?
              (or (when reported-error? result-text)
                  tail
                  (when (some? exit-code) (str "process exited with code " exit-code))
                  "process exited"))}))

(m/=> exit-verdict [:=> [:cat [:maybe :int] [:sequential :any] [:maybe :string]] ExitVerdict])

(defn- last-non-blank
  "The last non-blank line of LINES, or nil."
  [lines]
  (last (filter #(and (string? %) (not (str/blank? %))) lines)))

(defn- mint-task-id
  "The task id a headless spawn that carries TASK serves when it named none:
   the host's dispatch shape `task-<NOW>-<first 8 of LING-ID>`. nil without a
   task. Pure: the caller supplies the clock."
  [ling-id task now]
  (when (and task (not (str/blank? (str task))))
    (str "task-" now "-" (subs (str ling-id) 0 (min 8 (count (str ling-id)))))))

(defn- register-spawn-task!
  "Record LING-ID's headless task as a dispatched task in the host, so
   `agent collect` finds its result by task_id (the journal entry the exit
   monitor writes) and by agent_id (its latest task row). Fail-soft: a host
   without the swarm layer leaves the spawn unchanged. Answers TASK-ID."
  [ling-id task-id prompt]
  (when task-id
    (result/guard Throwable nil
      (when-let [f (requiring-resolve 'hive-mcp.tools.swarm.channel/record-dispatched-task!)]
        (f task-id ling-id)))
    (result/guard Throwable nil
      (when-let [f (requiring-resolve 'hive-mcp.swarm.datascript.lings/add-task!)]
        (f task-id ling-id {:status :dispatched :prompt prompt}))))
  task-id)

(defn- record-exit-journal!
  "Journal LING-ID's exit as the result of TASK-ID, so `agent collect` returns
   it. Fail-soft: a missing journal layer never breaks the exit."
  [ling-id task-id verdict]
  (when task-id
    (result/guard Throwable nil
      (when-let [f (requiring-resolve 'hive-mcp.tools.swarm.channel/record-task-result!)]
        (f task-id
           (cond-> {:status (if (= :completed (:status verdict)) "completed" "error")
                    :result (or (:result verdict) (:cause verdict) "")
                    :slave-id ling-id
                    :timestamp (System/currentTimeMillis)}
             (:cause verdict) (assoc :error (:cause verdict))))))))

(defn- mark-exit-slave!
  "Write LING-ID's exit onto its registry row: :completed for a clean exit,
   :dead with the cause for a failed one. A completed run keeps its row
   visible (alive? is left as it was); a dead process is marked not alive.
   Fail-soft."
  [ling-id verdict]
  (result/guard Throwable nil
    (when-let [f (requiring-resolve 'hive-mcp.swarm.datascript.lings/update-slave!)]
      (f ling-id
         (cond-> {:slave/status (:status verdict)
                  :slave/status-changed-at (System/currentTimeMillis)}
           (= :dead (:status verdict)) (assoc :slave/alive? false)
           (:cause verdict) (assoc :ling/error-message (:cause verdict)))))))

(defn- await-output-settle
  "Boundary: wait until ENTRY's stdout buffer has stopped growing for
   SETTLE-MS, or MAX-WAIT-MS passes, so the reader thread has drained the
   final lines a dead process left in the pipe."
  [entry settle-ms max-wait-ms]
  (let [buf (:stdout-buffer entry)
        deadline (+ (System/currentTimeMillis) (long max-wait-ms))
        seen (fn [] (:total-lines-seen (ring-buffer-stats buf)))]
    (loop [last-seen (seen) quiet-since (System/currentTimeMillis)]
      (let [n (seen)
            now (System/currentTimeMillis)]
        (cond
          (>= (- now quiet-since) (long settle-ms)) (ring-buffer-contents buf)
          (>= now deadline) (ring-buffer-contents buf)
          (not= n last-seen) (do (Thread/sleep 25) (recur n now))
          :else (do (Thread/sleep 25) (recur n quiet-since)))))))

(defn- settle-exit!
  "Boundary: classify the exit of LING-ID's dead PROCESS against its registry
   ENTRY, journal the result under the entry's :task-id and write the row's
   status. A process the kill path already owns (:killed? on the entry) is
   not classified: the killer owns the row. Marks the entry
   :exit-classified? so the watchdog does not overwrite the row with :zombie.
   Returns the verdict, or nil when nothing was classified. Never throws."
  [ling-id ^Process process entry]
  (when (and process entry (not (:killed? entry)) (not (.isAlive process)))
    (let [verdict (result/guard Throwable nil
                    (exit-verdict (result/guard Exception -1 (.exitValue process))
                                  (ring-buffer-contents (:stdout-buffer entry))
                                  (last-non-blank (ring-buffer-contents (:stderr-buffer entry)))))]
      (when verdict
        (.replace process-registry ling-id entry (assoc entry :exit-classified? true
                                                          :exit-verdict verdict))
        (record-exit-journal! ling-id (:task-id entry) verdict)
        (mark-exit-slave! ling-id verdict)
        (log/info "Headless ling exited"
                  {:ling-id ling-id
                   :exit-code (:exit-code verdict)
                   :status (:status verdict)
                   :task-id (:task-id entry)
                   :cause (:cause verdict)})
        verdict))))

(defn- start-exit-monitor!
  "Start the daemon thread that classifies LING-ID's process exit: it waits
   for PROCESS to end, lets its output settle, then settles the exit against
   the registry entry current at that moment."
  [ling-id ^Process process entry]
  (let [thread (Thread.
                ^Runnable
                (fn []
                  (result/guard Throwable nil
                    (.waitFor process)
                    (await-output-settle entry 250 5000)
                    (settle-exit! ling-id process (.get process-registry ling-id))))
                (str "hive-headless-exit-" ling-id))]
    (.setDaemon thread true)
    (.start thread)
    thread))

;; ===========================================================================
;; Internal Logic (returns Result)
;; ===========================================================================

(defn- spawn-headless!*
  "Internal spawn logic returning Result.

   The spawned process gets an exit monitor (start-exit-monitor!) so its
   exit is classified: a clean exit stores the final message as the result
   of TASK-ID and marks the row :completed, a failed one marks it :dead with
   the cause. A spawn carrying a task but no :task-id mints one and registers
   it as a dispatched task, so `agent collect` finds the result by task_id
   or by agent_id."
  [ling-id {:keys [cwd task task-id model env-extra credential claude-cmd buffer-capacity system-prompt], :or {claude-cmd "claude", buffer-capacity default-buffer-capacity}}]
  (result/let-ok [_ (require-not-registered ling-id)]
                 (register-shutdown-hook!)
                 (let [task-id (or task-id (mint-task-id ling-id task (System/currentTimeMillis)))
                       cmd-parts (build-command-parts claude-cmd model task system-prompt)
                       pb (create-process-builder cmd-parts cwd)]
                   (configure-process-env! pb ling-id {:cwd cwd, :env-extra env-extra, :model model, :credential credential})
                   (log/info "Spawning headless ling" {:ling-id ling-id
                                                       :cwd cwd
                                                       :model (or model "claude")
                                                       :cmd (str/join " " cmd-parts)})
                   (result/let-ok [^Process process (start-process! pb ling-id cwd model cmd-parts)]
                                  (let [streams (wire-streams! process ling-id buffer-capacity)
                                        entry (build-registry-entry process streams {:cwd cwd :model model
                                                                                     :task-id task-id})]
                                    (.put process-registry ling-id entry)
                                    (register-spawn-task! ling-id task-id task)
                                    (start-exit-monitor! ling-id process entry)
                                    (log/info "Headless ling spawned" {:ling-id ling-id :pid (.pid process) :cwd cwd
                                                                       :model (or model "claude")})
                                    (result/ok (build-spawn-result ling-id process streams model)))))))

(defn- dispatch-stdin!*
  "Internal dispatch logic returning Result."
  [ling-id message]
  (result/let-ok [entry (require-entry ling-id)
                  _ (require-alive ling-id entry)]
                 (let [^BufferedWriter writer (:stdin-writer entry)]
                   (try
                     (.write writer ^String message)
                     (.newLine writer)
                     (.flush writer)
                     (log/debug "Dispatched to headless ling via stdin"
                                {:ling-id ling-id :message-length (count message)})
                     (result/ok true)
                     (catch java.io.IOException e
                       (result/err :headless/stdin-write-failed
                                   {:ling-id ling-id
                                    :message (str "Failed to write to headless ling stdin: " (.getMessage e))
                                    :cause e}))))))

(defn- kill-headless!*
  "Internal kill logic returning Result. The entry is marked :killed? before
   the process dies, so the exit monitor knows the killer owns this row and
   does not journal a result or write a :dead status over it."
  [ling-id {:keys [force? timeout-ms] :or {timeout-ms 5000}}]
  (result/let-ok [entry (require-entry ling-id)]
                 (let [^Process process (:process entry)
                       pid (:pid entry)
                       ^BufferedWriter writer (:stdin-writer entry)]
                   (log/info "Killing headless ling" {:ling-id ling-id :pid pid :force? force?})
                   (.replace process-registry ling-id entry (assoc entry :killed? true))
                   (result/rescue nil (.close writer)) ; best effort: the process is being killed anyway
                   (terminate-process! process {:force? force? :timeout-ms timeout-ms
                                                :ling-id ling-id :pid pid})
                   (let [exit-code (await-exit-code process)]
                     (.remove process-registry ling-id)
                     (log/info "Headless ling killed" {:ling-id ling-id :pid pid :exit-code exit-code})
                     (result/ok {:killed? true
                                 :ling-id ling-id
                                 :pid pid
                                 :exit-code exit-code})))))

;; ===========================================================================
;; Watchdog — periodic dead-process cleanup
;; ===========================================================================

(defn- mark-slave-zombie!
  "Best-effort DataScript stamp: :slave/alive? false, status :zombie.
   Resolved via requiring-resolve to avoid a hard load-order coupling
   (datascript layer is loaded later in some boot paths)."
  [ling-id]
  (result/guard Throwable nil
                (when-let [update-fn (requiring-resolve
                                      'hive-mcp.swarm.datascript.lings/update-slave!)]
                  (update-fn ling-id {:slave/alive? false
                                      :slave/status :zombie
                                      :slave/status-changed-at (System/currentTimeMillis)}))))

(defn- watchdog-sweep!
  "Scan process-registry for dead processes and clean them up.
   Invoked by sweep-coordinator via the HeadlessWatchdog ISweepable impl.

   First settles any exit the exit monitor has not yet classified (a process
   that died while its monitor thread was prevented from running), so its row
   keeps the classified status. An entry already classified keeps its row: the
   watchdog removes it and never overwrites a :completed or :dead row with
   :zombie. Any other dead entry transacts :slave/alive? false and :zombie,
   so the default `agent_status` view hides ghosts."
  []
  (try
    (let [dead-ids (reduce-kv
                    (fn [acc ling-id entry]
                      (let [^Process process (:process entry)]
                        (if (and process (not (.isAlive process)))
                          (conj acc ling-id)
                          acc)))
                    []
                    process-registry)]
      (doseq [ling-id dead-ids]
        (let [entry (.get process-registry ling-id)]
          (if (or (:exit-classified? entry) (:killed? entry))
            (do
              (log/debug "Watchdog: removing an already settled headless entry"
                         {:ling-id ling-id :pid (:pid entry)})
              (.remove process-registry ling-id))
            (do
              (log/warn "Watchdog: dead headless process detected, cleaning up"
                        {:ling-id ling-id :pid (:pid entry)})
              (result/guard Exception nil
                            (settle-exit! ling-id (:process entry) entry))
              (when-not (:exit-classified? (.get process-registry ling-id))
                (result/guard Exception nil
                              (kill-headless!* ling-id {:force? true}))
                (mark-slave-zombie! ling-id))))))
      (swap! watchdog-state
             (fn [s]
               (-> s
                   (update :sweep-count inc)
                   (assoc :last-sweep-at (System/currentTimeMillis))
                   (assoc :last-cleaned (vec dead-ids))))))
    (catch Exception e
      (log/error "Watchdog sweep error" {:error (.getMessage e)}))))

(defrecord HeadlessWatchdog []
  lifecycle/ISweepable
  (sweep-interval-s [_] watchdog-interval-s)
  (sweep-name [_] "headless/watchdog")
  (sweep! [_ _ctx]
    (watchdog-sweep!)
    {:swept (count (:last-cleaned @watchdog-state))
     :errors []}))

(defonce ^:private -watchdog-registered?
  (do (reg/register-sweep! (->HeadlessWatchdog)) true))

;; -----------------------------------------------------------------------------
;; Deprecated compatibility shims — sweep-coordinator now drives the watchdog.
;; -----------------------------------------------------------------------------

(defn start-watchdog!
  "DEPRECATED: sweep-coordinator now drives the headless watchdog. No-op shim
   retained for REPL / external callers that still invoke the old API."
  []
  (log/warn "start-watchdog! deprecated — sweep-coordinator drives watchdog now"))

(defn stop-watchdog!
  "DEPRECATED: use hive-mcp.system.sweep-coordinator/stop! to halt all sweeps."
  []
  (log/warn "stop-watchdog! deprecated — use system/sweep-coordinator/stop!"))

;; ===========================================================================
;; Public API
;; ===========================================================================

(defn spawn-headless!
  "Spawn a headless ling subprocess via ProcessBuilder."
  [ling-id {:keys [cwd] :as opts}]
  {:pre [(string? ling-id)
         (string? cwd)]}
  (unwrap! (spawn-headless!* ling-id opts)))

(defn dispatch-via-stdin!
  "Send a task to a headless ling via its stdin pipe."
  [ling-id message]
  {:pre [(string? ling-id)
         (string? message)]}
  (unwrap! (dispatch-stdin!* ling-id message)))

(defn kill-headless!
  "Terminate a headless ling process."
  ([ling-id] (kill-headless! ling-id {}))
  ([ling-id opts]
   (unwrap! (kill-headless!* ling-id opts))))

(defn headless-status
  "Get the status of a headless ling. A process that has exited carries the
   classified :exit-status (:completed | :dead) and :exit-cause when its exit
   was settled, so a backend reading the status reports the truth about a
   finished run instead of a blanket :dead."
  [ling-id]
  (when-let [entry (.get process-registry ling-id)]
    (let [^Process process (:process entry)
          alive? (.isAlive process)
          verdict (:exit-verdict entry)]
      (cond-> {:ling-id ling-id
               :pid (:pid entry)
               :alive? alive?
               :exit-code (when-not alive?
                            (result/guard Exception nil (.exitValue process)))
               :cwd (:cwd entry)
               :model (:model entry)
               :started-at (:started-at entry)
               :uptime-ms (- (System/currentTimeMillis) (:started-at entry))
               :stdout (ring-buffer-stats (:stdout-buffer entry))
               :stderr (ring-buffer-stats (:stderr-buffer entry))}
        verdict (assoc :exit-status (:status verdict)
                       :exit-result (:result verdict)
                       :exit-cause (:cause verdict))))))

(defn get-stdout
  "Get stdout contents of a headless ling."
  ([ling-id] (get-stdout ling-id {}))
  ([ling-id opts]
   (when-let [entry (.get process-registry ling-id)]
     (ring-buffer-contents (:stdout-buffer entry) opts))))

(defn get-stderr
  "Get stderr contents of a headless ling."
  ([ling-id] (get-stderr ling-id {}))
  ([ling-id opts]
   (when-let [entry (.get process-registry ling-id)]
     (ring-buffer-contents (:stderr-buffer entry) opts))))

(defn get-stdout-since
  "Get stdout lines appended after a given timestamp."
  [ling-id since]
  (when-let [entry (.get process-registry ling-id)]
    (ring-buffer-contents-since (:stdout-buffer entry) since)))

(defn list-headless
  "List all active headless ling processes."
  []
  (->> process-registry
       (.keySet)
       (map headless-status)
       (remove nil?)
       vec))

(defn headless-count
  "Get count of registered headless processes (alive + dead)."
  []
  (.size process-registry))

(defn active-process-count
  "Get breakdown of alive vs dead headless processes in the registry."
  []
  (let [total (.size process-registry)
        alive (reduce-kv
               (fn [n _id entry]
                 (if (.isAlive ^Process (:process entry)) (inc n) n))
               0
               process-registry)]
    {:active alive :total total :dead (- total alive)}))

(defn watchdog-status
  "Get current watchdog state."
  []
  @watchdog-state)

(defn headless?
  "Check if a ling-id corresponds to a headless process."
  [ling-id]
  (.containsKey process-registry ling-id))

(defn get-process
  "Get the raw Process handle for a headless ling."
  [ling-id]
  (when-let [entry (.get process-registry ling-id)]
    (:process entry)))

(defn get-stdout-buffer
  "Get the raw stdout ring buffer atom for a headless ling."
  [ling-id]
  (when-let [entry (.get process-registry ling-id)]
    (:stdout-buffer entry)))

(defn get-stderr-buffer
  "Get the raw stderr ring buffer atom for a headless ling."
  [ling-id]
  (when-let [entry (.get process-registry ling-id)]
    (:stderr-buffer entry)))

(defn kill-all-headless!
  "Kill all active headless processes."
  []
  (let [ids (vec (.keySet process-registry))
        results (for [id ids]
                  (let [res (result/guard Exception nil
                                          (kill-headless! id {:force? true}))]
                    (if-let [err (::result/error (meta res))]
                      {:success false :id id :error (:message err)}
                      {:success true :id id})))]
    {:killed (count (filter :success results))
     :errors (count (remove :success results))}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private SpawnOpts
  [:map
   [:cwd {:optional true} :any]
   [:task {:optional true} [:maybe :string]]
   [:task-id {:optional true} [:maybe :string]]
   [:model {:optional true} [:maybe :string]]
   [:env-extra {:optional true} [:maybe :map]]
   [:credential {:optional true} [:maybe :string]]
   [:claude-cmd {:optional true} [:maybe :string]]
   [:buffer-capacity {:optional true} :int]
   [:system-prompt {:optional true} [:maybe :string]]])

;; ---------------------------------------------------------------------------
;; Contract schemas. They live in this namespace because hive-mcp.agent.* is a
;; frozen extraction prefix (hive-mcp.kernel.census): no new namespace may be
;; added under it. Every schema generates.
;; ---------------------------------------------------------------------------

(def HeadlessStatus
  "What `headless-status` reports for a registered ling process. The exit
   keys are present once the process's exit was classified."
  [:map
   [:ling-id :any]
   [:pid :int]
   [:alive? :boolean]
   [:exit-code [:maybe :int]]
   [:exit-status {:optional true} [:maybe [:enum :completed :dead]]]
   [:exit-result {:optional true} [:maybe :string]]
   [:exit-cause {:optional true} [:maybe :string]]
   [:cwd :any]
   [:model :any]
   [:started-at :int]
   [:uptime-ms :int]
   [:stdout rb/BufferStats]
   [:stderr rb/BufferStats]])

(def ProcessCounts
  "What `active-process-count` reports."
  [:map [:active :int] [:total :int] [:dead :int]])

(def WatchdogState
  "What `watchdog-status` reports."
  [:map
   [:running? :boolean]
   [:sweep-count :int]
   [:last-sweep-at [:maybe :int]]
   [:last-cleaned [:sequential :any]]])

(def KillAllResult
  "What `kill-all-headless!` reports."
  [:map [:killed :int] [:errors :int]])

(def KillResult
  "What `kill-headless!` reports."
  [:map
   [:killed? :boolean]
   [:ling-id :any]
   [:pid :int]
   [:exit-code :int]])

(def ^:private SpawnResult
  [:map
   [:ling-id :string]
   [:pid :int]
   [:process [:fn {:gen/elements [nil]} #(instance? Process %)]]
   [:stdout-buf rb/RingBuffer]
   [:stderr-buf rb/RingBuffer]
   [:model [:maybe :string]]])

;; Env names and values are strings; the withheld names never appear.
(m/=> build-child-env
      [:=> [:cat :any [:maybe :map]] [:map-of :string :string]])

;; The ring-buffer aliases at the top of this file hold the Var (`#'rb/x`), so
;; each carries its own contract, the owner's shape, or instrumentation never
;; reaches a caller that goes through this facade.
(m/=> create-ring-buffer
      [:function
       [:=> [:cat] rb/RingBuffer]
       [:=> [:cat :int] rb/RingBuffer]])

(m/=> ring-buffer-append! [:=> [:cat rb/RingBuffer :any] rb/BufferState])

(m/=> ring-buffer-contents
      [:function
       [:=> [:cat rb/RingBuffer] [:vector :any]]
       [:=> [:cat rb/RingBuffer [:maybe [:map [:last-n {:optional true} [:maybe number?]]]]]
        [:vector :any]]])

(m/=> ring-buffer-contents-since
      [:=> [:cat rb/RingBuffer [:maybe :int]] [:vector rb/LineEntry]])

(m/=> ring-buffer-stats [:=> [:cat rb/RingBuffer] rb/BufferStats])

(m/=> start-watchdog! [:=> [:cat] :nil])

(m/=> stop-watchdog! [:=> [:cat] :nil])

;; The :pre conditions make both arguments strings.
(m/=> spawn-headless! [:=> [:cat :string SpawnOpts] SpawnResult])

(m/=> dispatch-via-stdin! [:=> [:cat :string :string] :boolean])

(m/=> kill-headless!
      [:function
       [:=> [:cat :any] KillResult]
       [:=> [:cat :any [:maybe :map]] KillResult]])

(m/=> headless-status [:=> [:cat :any] [:maybe HeadlessStatus]])

(m/=> get-stdout
      [:function
       [:=> [:cat :any] [:maybe [:sequential :any]]]
       [:=> [:cat :any [:maybe :map]] [:maybe [:sequential :any]]]])

(m/=> get-stderr
      [:function
       [:=> [:cat :any] [:maybe [:sequential :any]]]
       [:=> [:cat :any [:maybe :map]] [:maybe [:sequential :any]]]])

(m/=> get-stdout-since [:=> [:cat :any :any] [:maybe [:sequential :map]]])

(m/=> list-headless [:=> [:cat] [:vector HeadlessStatus]])

(m/=> headless-count [:=> [:cat] :int])

(m/=> active-process-count [:=> [:cat] ProcessCounts])

(m/=> watchdog-status [:=> [:cat] WatchdogState])

(m/=> headless? [:=> [:cat :any] :boolean])

(m/=> get-process [:=> [:cat :any] [:maybe [:fn {:gen/elements [nil]} #(instance? Process %)]]])

(m/=> get-stdout-buffer [:=> [:cat :any] [:maybe rb/RingBuffer]])

(m/=> get-stderr-buffer [:=> [:cat :any] [:maybe rb/RingBuffer]])

(m/=> kill-all-headless! [:=> [:cat] KillAllResult])

(comment)
  ;; (spawn-headless! "test-ling-1" {:cwd "/home/user/project"})
  ;; (headless-status "test-ling-1")
  ;; (get-stdout "test-ling-1" {:last-n 50})
  ;; (dispatch-via-stdin! "test-ling-1" "Find all test files and list them")
  ;; (kill-headless! "test-ling-1")
  ;; (list-headless)

