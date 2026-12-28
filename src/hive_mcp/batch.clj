(ns hive-mcp.batch
  "Pure batch-runner for cross-tool operations. Extracted from
   `hive-mcp.tools.multi` (T13 Phase 1) so that:

   - The runner is a bounded context with zero tool-specific knowledge.
   - `hive-mcp.tools.multi` becomes a thin hive-mcp-flavored wrapper that
     supplies handler resolution + FX emission.
   - Downstream (T13 Phase 2) a `Batchable` protocol will wrap this runner
     so any consolidated tool can opt into batch/dsl/collect semantics.

   This namespace owns:
   - Operation normalization (string->keyword keys, id auto-gen, deps coercion)
   - Validation pipeline (required fields, unique ids, dep references, cycles, ref-deps)
   - Wave assignment (delegated to extension :bx/i)
   - $ref resolution (delegates :bx/a–:bx/g)
   - Single-op execution with error isolation (handler injected)
   - Wave execution (delegates :bx/j)
   - Top-level `run-operations` orchestrator

   Zero behavior change versus pre-extraction `tools.multi/run-multi`.
   Extension hooks (:bx/*) are preserved verbatim."
  (:require [clojure.string :as str]
            [hive-mcp.batch.protocol :as proto]
            [hive-mcp.dns.result :as result]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.extensions.delegate :refer [delegate-or-noop]]
            [taoensso.timbre :as log]
            [hive-mcp.dsl.param-domain :as pd]
            [hive.events.multi :as ev-multi]
            [hive-mcp.tools.op-outcome :as op-outcome]
            [malli.core :as m]
            [hive-mcp.batch.ref-contract :as ref-contract]
            [hive-weave.parallel :as wp]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Extension delegation
;; =============================================================================

;; =============================================================================
;; Operation normalization
;; =============================================================================

(defn normalize-op
  "Normalize a single operation map from MCP JSON format.
   Converts string keys to keywords. Ensures :id and :tool are present.

   :id is the op's batch label. A caller-supplied :id that is not a `$N`
   compiler label is also recorded as the op's entity id under
   `pd/entity-id-key`, unless the op already carries one; a generated :id is
   never an entity id."
  [op]
  (let [normalized (into {} (map (fn [[k v]] [(keyword k) v]) op))
        caller-id  (:id normalized)]
    (cond-> normalized
      (str/blank? caller-id)
      (assoc :id (str "op-" (java.util.UUID/randomUUID)))

      (and (not (str/blank? caller-id))
           (not (pd/op-label? caller-id))
           (not (contains? normalized pd/entity-id-key)))
      (assoc pd/entity-id-key caller-id)

      (:depends_on normalized)
      (update :depends_on (fn [deps]
                            (cond
                              (string? deps) [deps]
                              (sequential? deps) (vec deps)
                              :else []))))))

;; =============================================================================
;; Reference resolution (delegated to extensions)
;; =============================================================================

(def ref-not-found
  "Sentinel keyword for an unresolvable `$ref`."
  :hive-mcp.tools.multi/ref-not-found)

(defn ref?
  "Predicate: is this value a $ref string?"
  [v]
  (and (string? v) (str/starts-with? v "$ref:")))

(defn parse-ref
  "Delegate to extension for reference parsing."
  [s]
  (delegate-or-noop :bx/a nil [s]))


(defn extract-result-data
  "Delegate to extension for result data extraction."
  [handler-result]
  (delegate-or-noop :bx/b handler-result [handler-result]))

(def ^:private creation-tool-specs
  "Creation tools (primary effect: produce a new addressable artifact),
   mapped to the result key that must carry the new id. Extend by adding a
   row — no dispatcher edit."
  {"memory" :id
   "kanban" :id
   "kg"     :edge-id})

(defn- creation-id-key
  "The id key a creation tool's result must carry, or nil when `tool` does
   not create an addressable artifact."
  [tool]
  (get creation-tool-specs (str tool)))

(defn enrich-op-result
  "Enrich an execute-op result with `:data` (parsed handler result) and a
   composed cross-layer `:success`. Only ever downgrades `:success`, never
   upgrades: a handler that did not throw but whose data is failed under
   `hive-mcp.tools.op-outcome/op-outcome` (with the creation tool's id key
   arming the nil-id rule) is reclassified as failed, with the classifier's
   message as `:error`. An op that already threw keeps its original `:error`."
  [{:keys [tool result success] :as op-result}]
  (let [data    (extract-result-data result)
        outcome (op-outcome/op-outcome data {:null-id-key (creation-id-key tool)})]
    (cond-> (assoc op-result :data data)
      (and success (:failed? outcome))
      (assoc :success false :error (:message outcome)))))

(defn resolve-ref
  "Delegate to extension for reference resolution."
  [parsed-ref results-by-id]
  (delegate-or-noop :bx/c ref-not-found [parsed-ref results-by-id]))

(defn resolve-refs-in-value
  "Delegate to extension for recursive reference resolution."
  [v results-by-id]
  (delegate-or-noop :bx/d v [v results-by-id]))

(defn resolve-op-refs
  "Delegate to extension for operation reference resolution."
  [op results-by-id]
  (delegate-or-noop :bx/e op [op results-by-id]))

(defn collect-ref-op-ids
  "Delegate to extension for reference collection."
  [op]
  (delegate-or-noop :bx/f #{} [op]))

(m/=> extract-result-data [:=> [:cat :any] :any])

(defn- validate-ref-deps
  "Delegate to extension for reference-dependency validation."
  [ops]
  (delegate-or-noop :bx/g [] [ops]))

;; =============================================================================
;; Validation sub-validators
;; =============================================================================

(defn- validate-required-fields
  "Check all ops have non-blank :id and :tool. Returns error vector.
   A tool-less op the DSL compiler already rejected carries its own :error,
   which is reported in place of the missing-:tool message."
  [ops]
  (into []
        (mapcat (fn [{:keys [id tool error] :as op}]
                  (cond-> []
                    (str/blank? id)
                    (conj (str "Operation missing :id — " (pr-str (select-keys op [:tool :command]))))
                    (str/blank? tool)
                    (conj (if (string? error)
                            (str "Operation '" id "': " error)
                            (str "Operation '" id "' missing :tool"))))))
        ops))

(defn- validate-unique-ids
  "Check for duplicate operation IDs. Returns error vector."
  [ops]
  (into []
        (comp (filter (fn [[_id cnt]] (> cnt 1)))
              (map (fn [[id cnt]]
                     (str "Duplicate operation ID: '" id "' (appears " cnt " times)"))))
        (frequencies (map :id ops))))

(defn- validate-dep-references
  "Check deps reference existing ops, no self-deps. Returns error vector."
  [ops]
  (let [id-set (set (map :id ops))]
    (into []
          (mapcat (fn [{:keys [id depends_on]}]
                    (when (seq depends_on)
                      (mapcat (fn [dep]
                                (cond-> []
                                  (= dep id)
                                  (conj (str "Operation '" id "' depends on itself"))
                                  (not (contains? id-set dep))
                                  (conj (str "Operation '" id "' depends on non-existent '" dep "'"))))
                              depends_on))))
          ops)))

(defn- detect-cycles
  "Cycle errors for OPS, empty when acyclic. Delegates to the :bx/h extension
   when one is registered; otherwise uses hive.events.multi/validate-ops and
   keeps only its circular-dependency findings, since the other checks it
   makes are already made here.

   The fallback reports cycles. Returning [] unconditionally let a genuine
   x <-> y cycle validate as {:valid true}.

   Staged, not exhaustive: validate-ops short-circuits on its first error
   class, so ops that are still missing :tool report that instead of the
   cycle. The structural checks beside this one catch those, and the cycle
   surfaces on the next pass once the ops are well-formed."
  [ops]
  (if-let [f (ext/get-extension :bx/h)]
    (f ops)
    (let [{:keys [valid errors]} (ev-multi/validate-ops ops)]
      (if valid
        []
        (into [] (filter #(str/includes? (str %) "Circular dependency")) errors)))))

(defn validate-ops
  "Validate an operations vector.
   Returns {:valid true} or {:valid false :errors [...]}."
  [ops]
  (let [basic-errors (into (validate-required-fields ops)
                           (concat (validate-unique-ids ops)
                                   (validate-dep-references ops)))]
    (if (seq basic-errors)
      {:valid false :errors basic-errors}
      (let [all-errors (into (detect-cycles ops)
                             (validate-ref-deps ops))]
        (if (seq all-errors)
          {:valid false :errors all-errors}
          {:valid true})))))

;; =============================================================================
;; Wave assignment
;; =============================================================================

(defn assign-waves
  "Assign operations to execution waves, so independent ops share a wave and
   dependents land in later ones. Delegates to the :bx/i extension when one is
   registered; otherwise uses the in-core Kahn sort from hive.events.multi.

   The fallback is a real topological sort, NOT a flat wave. Putting every op
   in wave 1 makes check-deps-satisfied, which only consults prior-wave
   results, fail every dependent op."
  [ops]
  (if-let [f (ext/get-extension :bx/i)]
    (f ops)
    (ev-multi/assign-waves ops)))

;; =============================================================================
;; Single-op execution (handler injected)
;; =============================================================================

(defn execute-op
  "Execute a single operation with error isolation, using an injected
   `resolve-handler` fn (tool-name -> handler-fn-or-nil).

   The handler receives the op without batch plumbing: :id, :tool,
   :depends_on and :wave are removed, and the op's entity id
   (`pd/entity-id-key`), when present, is handed over as :id.

   Returns {:id op-id :tool tool-name :command cmd :success bool :result map}
        or {:id op-id :tool tool-name :command cmd :success false :error string}.

   `:tool` and `:command` are echoed back for downstream stages."
  [resolve-handler {:keys [id tool command] :as op}]
  (try
    (let [handler (resolve-handler tool)]
      (if-not handler
        {:id id :tool tool :command command :success false
         :error (str "Tool not found: " tool)}
        (let [meta-keys    #{:id :tool :depends_on :wave :started-at-ms pd/entity-id-key}
              entity-id    (get op pd/entity-id-key)
              handler-args (-> (apply dissoc op meta-keys)
                               (cond-> (some? entity-id) (assoc :id entity-id))
                               (update :command #(if (keyword? %) (name %) %)))
              result (handler handler-args)]
          {:id id :tool tool :command command :success true :result result})))
    (catch Exception e
      (log/error {:event :op-execution-error
                  :op-id id
                  :tool  tool
                  :error (ex-message e)})
      {:id id :tool tool :command command :success false
       :error (ex-message e)})))

;; =============================================================================
;; Wave execution
;; =============================================================================

(def default-worker-timeout-ms
  "Per-op worker timeout (ms) a :bx/j wave executor applies to ordinary ops
   (hive-knowledge's execute-wave hardcodes 30000). Spawn ops get
   `spawn-worker-timeout-ms` instead."
  30000)

(def spawn-worker-timeout-ms
  "Per-op worker timeout (ms) for an `agent spawn` op inside a batch. A Codex
   ling spawned in a fresh git worktree can take well over 30 s to register,
   so the 30 s default worker timeout reported a started agent as a failure."
  180000)

(def ^:dynamic *spawn-worker-timeout-ms*
  "When bound, overrides `spawn-worker-timeout-ms` for this thread's batches."
  nil)

(defn spawn-worker-timeout
  "The spawn-op worker timeout in force: the bound override, else the def."
  []
  (or *spawn-worker-timeout-ms* spawn-worker-timeout-ms))

(m/=> spawn-worker-timeout [:=> [:cat] pos-int?])

(defn spawn-op?
  "True when OP is an agent spawn operation (`agent spawn`, `agent batch-spawn`
   or the DSL `agent` + `spawn`). Those need the longer worker timeout."
  [{:keys [tool command]}]
  (let [t (-> (str (or tool "")) (str/lower-case)
              (str/replace "." " ") (str/replace "_" " ") (str/trim))
        c (-> (str (or command "")) str/lower-case str/trim)]
    (or (= t "agent spawn")
        (and (= t "agent") (contains? #{"spawn" "batch-spawn"} c))
        (and (str/includes? t "agent") (= c "spawn")))))

(m/=> spawn-op? [:=> [:cat [:maybe [:map [:tool {:optional true} [:maybe :string]]
                                    [:command {:optional true} [:maybe :string]]]]]
                 :boolean])

(defn- execute-wave
  "Execute all operations in a single wave. Delegates to extension :bx/j
   (noop: mapv); each op runs under the calling thread's bindings.

   A spawn op is taken OUT of the delegated wave and run on hive-weave
   bounded-pmap under `spawn-worker-timeout`, because a :bx/j executor
   applies its own 30 s per-op timeout that a worktree spawn outlives.
   Non-spawn ops keep the executor's timeout untouched. The two partitions run
   CONCURRENTLY, so a spawn waiting 180 s on its worktree no longer holds the
   wave's other ops. Results are returned in input order."
  [resolve-handler wave-ops]
  (let [exec-one (bound-fn* (partial execute-op resolve-handler))
        spawn-ops (filterv spawn-op? wave-ops)
        other-ops (filterv (complement spawn-op?) wave-ops)
        exec-other (fn [ops]
                     (if-let [f (ext/get-extension :bx/j)]
                       (f ops exec-one)
                       (mapv exec-one ops)))
        other-f (when (seq other-ops)
                  (future (vec (exec-other other-ops))))
        [spawn-results other-results]
        (try
          [(when (seq spawn-ops)
             (vec (wp/bounded-pmap
                   {:concurrency 3 :timeout-ms (spawn-worker-timeout)}
                   exec-one spawn-ops)))
           (when other-f @other-f)]
          (finally
            (when (and other-f (not (realized? other-f)))
              (future-cancel other-f))))]
    (cond
      (empty? wave-ops) []
      (empty? spawn-ops) other-results
      (empty? other-ops) spawn-results
      :else
      (let [s (atom (seq spawn-results))
            o (atom (seq other-results))]
        (mapv (fn [op]
                (if (spawn-op? op)
                  (let [x (first @s)] (swap! s rest) x)
                  (let [x (first @o)] (swap! o rest) x)))
              wave-ops)))))

(defn- check-deps-satisfied
  "Check if all dependencies for an op have succeeded.
   Returns {:ok true} or {:ok false :failed-deps [ids]}."
  [{:keys [depends_on]} results-by-id]
  (if (empty? depends_on)
    {:ok true}
    (let [failed (filterv (fn [dep-id]
                            (let [r (get results-by-id dep-id)]
                              (or (nil? r) (not (:success r)))))
                          depends_on)]
      (if (empty? failed)
        {:ok true}
        {:ok false :failed-deps failed}))))

(defn- classify-op-refs
  "After `resolve-op-refs` has run, walk the ORIGINAL op's params to
   spot every `$ref:...` string and look up how it actually resolved
   against `results-by-id`. Prose params (pd/prose-param-keys) are never
   walked — a `$ref:` inside prose is quotation. A ref is `:broken` when:

     - the source op-id is missing from results (`ref-not-found`), OR
     - the resolved value is literally `nil`, OR
     - its path is exactly `id` (`:op-label`): that walks the op-result
       envelope, whose :id is the op's own label, never the entity the op
       created. It carries a `:hint` naming `$ref:<op>.data.id`, OR
     - no parser answered for it (`:unparsed`): without a `:bx/a` extension
       the host cannot resolve any ref, and the literal string must not
       reach a handler as a value.

   Returns `nil` when all refs OK (or no refs); otherwise
   `{:broken-refs [{:ref str :reason kw :hint str?} ...]}`."
  [original-op results-by-id]
  (let [refs (atom [])
        walk! (fn walk! [v]
                (cond
                  (ref? v)
                  (if-let [parsed (parse-ref v)]
                    (let [resolved (resolve-ref parsed results-by-id)]
                      (cond
                        ;; By property, not identity: each :bx/c provider owns
                        ;; its own namespaced ::ref-not-found (hive-knowledge's
                        ;; is not this ns's), so `identical?` let a missing op
                        ;; run with the literal "$ref:..." string.
                        (or (identical? resolved ref-not-found)
                            (ref-contract/not-found-sentinel? resolved))
                        (swap! refs conj {:ref v :reason :unresolved})
                        (nil? resolved)
                        (swap! refs conj {:ref v :reason :nil-resolved})
                        (= ["id"] (mapv name (:path parsed)))
                        (swap! refs conj {:ref v :reason :op-label
                                          :hint (str "$ref:" (:op-id parsed) ".data.id")})))
                    ;; No parser answered (no :bx/a extension, or a malformed
                    ;; ref). A ref that cannot be parsed cannot be resolved
                    ;; either, so the literal "$ref:..." string would reach the
                    ;; handler as a value. That is a broken ref, not a pass-through.
                    (swap! refs conj {:ref v :reason :unparsed}))

                  (map? v)
                  (run! walk! (vals v))

                  (sequential? v)
                  (run! walk! v)

                  :else nil))]
    (doseq [[_ v] (pd/ref-walkable-entries original-op)]
      (walk! v))
    (when (seq @refs)
      {:broken-refs @refs})))

(defn- broken-ref-skip
  "Build a skip result for an op whose ref(s) resolved to nil/missing.
   Mirrors the dependency-skip shape so consumers (format-results,
   wave summary counters) treat it identically."
  [op {:keys [broken-refs]}]
  (enrich-op-result
    {:id      (:id op)
     :tool    (:tool op)
     :command (:command op)
     :success false
     :error   (str "Skipped: broken-ref — "
                   (str/join ", " (mapv (fn [{:keys [ref reason hint]}]
                                          (str ref " (" (name reason)
                                               (when hint (str "; use " hint))
                                               ")"))
                                        broken-refs)))}))

(defn- swarm-slave-row
  "The registry row whose `:slave/id` is exactly AGENT-NAME, or nil. The swarm
   registry is an extraction target the kernel may not require, so the query is
   resolved by symbol at call time, as channel.lineage and tools.kanban.claim
   do; an absent addon answers nil.

   EXACT `:slave/id` only. `get-slave-by-name-or-id` is deliberately NOT used:
   it falls back to `get-slave-by-name` (an older row of a reused name) and then
   to a keyword-overlap match of >= 50 % of the identifier's words, so a
   timed-out spawn reported an unrelated or previous agent as its success."
  [agent-name]
  (when-let [get-slave (try (requiring-resolve
                             'hive-mcp.swarm.datascript.queries/get-slave)
                            (catch Throwable _ nil))]
    (get-slave (str agent-name))))

(defn- row-spawn-ms
  "Epoch ms of the spawn time ROW records: `:slave/spawned-at` (the immutable
   stamp a spawn writes) first, else `:slave/created-at` (a Date or epoch ms).
   nil when the row carries neither."
  [row]
  (let [t (and (map? row) (or (:slave/spawned-at row) (:slave/created-at row)))]
    (cond
      (instance? java.util.Date t) (.getTime ^java.util.Date t)
      (number? t) (long t)
      :else nil)))

(defn- spawn-row-of?
  "True when ROW is the registry row the spawn op for AGENT-NAME created: the
   exact `:slave/id` AGENT-NAME, spawned at or after STARTED-MS (the ms the op
   started running; a nil STARTED-MS skips the time bound).

   The exact id keeps a fuzzy-matched row out; the spawn time keeps a PREVIOUS
   run's row under the same, reused name out. Either one alone let a timed-out
   spawn answer `success: true` naming an agent it never started."
  [agent-name row started-ms]
  (and (map? row)
       (= agent-name (:slave/id row))
       (or (nil? started-ms)
           (some-> (row-spawn-ms row) (>= (long started-ms))))))

(def ^:dynamic *spawn-agent-lookup*
  "Port for `lookup-spawned-agent`: (fn [agent-name started-ms] -> the
   registry row of the agent, or nil). nil means use the swarm registry. The
   row is filtered by `spawn-row-of?` either way, so a port cannot answer an
   unrelated or previous agent either."
  nil)

(defn- lookup-spawned-agent
  "Boundary: the registry state of the agent a spawn op named, or nil when the
   registry holds no row for THIS spawn (or the swarm addon is absent).

   `started-ms` is when the op started running: only a row spawned at or after
   it belongs to this op, so a previous run under the same name is not
   reported."
  [agent-name started-ms]
  (let [lookup (or *spawn-agent-lookup*
                   (fn [nm _started-ms] (swarm-slave-row nm)))]
    (try
      (when-not (str/blank? (str agent-name))
        (let [row (lookup agent-name started-ms)]
          (when (spawn-row-of? agent-name row started-ms)
            {:id     (:slave/id row)
             :name   (:slave/name row)
             :status (:slave/status row)})))
      (catch Exception _ nil))))

(defn- normalize-exec-result
  "Pair each input op with its executor result; when the executor
   returned `nil` (worker timeout), synthesise a result carrying the op's id.

   For an agent spawn op whose OWN agent the registry now holds — the exact
   `:slave/id`, spawned at or after the op's `:started-at-ms` — answer that
   agent's state with a note and keep the op a success (the spawn did run);
   otherwise it is a failure that names `agent status` so the caller can check
   whether the agent is up. Back-fills `:id` from the op when a result lacks
   one."
  [op exec-result]
  (cond
    (nil? exec-result)
    (let [base {:id        (:id op)
                :tool      (:tool op)
                :command   (:command op)
                :timed-out true}
          agent (when (spawn-op? op)
                  (lookup-spawned-agent (:name op) (:started-at-ms op)))]
      (if agent
        (assoc base
               :success true
               :agent agent
               :note (str "batch worker returned nil but agent " (or (:name op) (:id op))
                          " is registered (" (name (or (:status agent) :unknown))
                          "); check agent status for it before spawning again"))
        (assoc base
               :success false
               :error-type :timeout
               :error (if (spawn-op? op)
                        (str "executor returned nil \u2014 likely worker timeout (op may still have run server-side; "
                             "check agent status for " (or (:name op) (:id op))
                             " before retrying)")
                        "executor returned nil \u2014 likely worker timeout (op may still have run server-side; retry only if idempotent)"))))

    (nil? (:id exec-result))
    (assoc exec-result :id (:id op))

    :else exec-result))

(defn- execute-and-collect-wave
  "Execute one wave, skipping ops with failed deps OR broken refs.
   Resolves $ref strings before execution and enriches results with
   `:data` for downstream refs.

   Skip semantics:
   - Failed dep (depends_on entry's :success false) → skip with
     'dependencies failed' error.
   - Broken ref (a $ref that resolved to nil or ref-not-found) → skip
     with 'broken-ref' error. This is the fix for dangling KG edges
     when a source op produced :id nil under a degraded backend.

   Defensive: a nil result from execute-wave (worker-pool timeout)
   is normalized into a failed op-result keyed by the input op's id so
   the wave summary count stays exact."
  [resolve-handler wave-ops all-results]
  (let [{deps-ok true deps-failed false}
        (group-by #(:ok (check-deps-satisfied % all-results)) wave-ops)

        dep-skip-results
        (mapv (fn [op]
                (let [{:keys [failed-deps]} (check-deps-satisfied op all-results)]
                  (enrich-op-result
                    {:id      (:id op)
                     :tool    (:tool op)
                     :command (:command op)
                     :success false
                     :error   (str "Skipped: dependencies failed — "
                                   (str/join ", " failed-deps))})))
              (or deps-failed []))

        ;; For each dep-ok op, classify against the current results:
        ;; broken-ref ops skip immediately; the rest go to the executor
        ;; with refs resolved.
        ref-classified
        (mapv (fn [op]
                (if-let [broken (classify-op-refs op all-results)]
                  [:broken op broken]
                  [:ok op]))
              (or deps-ok []))

        broken-ref-results
        (->> ref-classified
             (filter #(= :broken (first %)))
             (mapv (fn [[_ op broken]] (broken-ref-skip op broken))))

        executable-ops
        (->> ref-classified
             (filter #(= :ok (first %)))
             (mapv (fn [[_ op]] op)))

        resolved-ops (mapv #(resolve-op-refs % all-results) executable-ops)
        ;; :started-at-ms is the moment this wave starts: the registry row a
        ;; timed-out spawn looks up must be at or after it, so a row of a
        ;; previous run under the same (reused) name is never reported.
        started-ms   (System/currentTimeMillis)
        launched-ops (mapv #(assoc % :started-at-ms started-ms) resolved-ops)
        raw-results  (execute-wave resolve-handler launched-ops)
        ;; Pair input ops with executor outputs by index so a nil result
        ;; (worker timeout) is synthesized into a failed entry carrying
        ;; the input op's id — preserves :total invariant.
        exec-results (mapv (fn [op raw]
                             (enrich-op-result (normalize-exec-result op raw)))
                           launched-ops raw-results)]
    (into (into dep-skip-results broken-ref-results) exec-results)))

;; =============================================================================
;; Pipeline
;; =============================================================================

(defn- op-plan-errors
  "Per-op plan errors from the injected VALIDATE-OP, each naming the op's id
   and index. VALIDATE-OP takes one normalized op and answers a seq of message
   strings, empty when the op is acceptable. A validator that throws rejects
   that op instead of letting it run unchecked."
  [validate-op ops]
  (if-not (ifn? validate-op)
    []
    (into []
          (comp (map-indexed
                 (fn [i op]
                   (let [msgs (try (seq (validate-op op))
                                   (catch Exception e
                                     [(str "param validation crashed: " (ex-message e))]))]
                     (map #(str "Operation '" (:id op) "' (index " i "): " %) msgs))))
                cat)
          ops)))

(defn- compile-node-refs
  "Resolve node-id params that name a sibling op, leaving entity-shaped op ids
   out of the bare-op vocabulary. An op whose :id is a timestamp-hash entry id
   names an entity (see `normalize-op`), so a sibling param holding the same
   string is a literal node id. The ids are shielded behind placeholders for
   the extension call and restored after; a canonical `$ref:<id>...` to such an
   op still resolves, since the real id is back before refs are resolved."
  [normalized]
  (let [shielded (into {}
                       (keep-indexed (fn [i op]
                                       (when (pd/entity-id-shaped? (:id op))
                                         [i (:id op)])))
                       normalized)
        masked   (into []
                       (map-indexed (fn [i op]
                                      (cond-> op
                                        (contains? shielded i)
                                        (assoc :id (str "op-shielded-" i)))))
                       normalized)
        resolved (delegate-or-noop :dv/compile-ops masked [masked])]
    (into []
          (map-indexed (fn [i op]
                         (cond-> op
                           (contains? shielded i) (assoc :id (get shielded i)))))
          resolved)))

(defn- compile-batch
  "Normalize → resolve node refs → validate → per-op param check →
   assign-waves. Returns Result.
   Ok:  {:waved-ops [...] :wave-groups {1 [...] 2 [...]}}
   Err: :multi/validation-failed with :errors and :total.

   VALIDATE-OP (optional) is applied to EVERY op before any op runs, so one op
   with a bad param rejects the whole plan and nothing executes."
  ([ops] (compile-batch ops nil))
  ([ops validate-op]
   (let [normalized (mapv normalize-op ops)
         ;; A node-id param (:from/:to/...) naming a sibling op is sugar for a
         ;; cross-op ref. Resolved HERE rather than in the DSL compiler so both
         ;; the `:dsl` and `:operations` surfaces get it. Idempotent: an already
         ;; canonical `$ref:` renders unchanged, so DSL-compiled ops pass through.
         resolved   (compile-node-refs normalized)
         dangling   (filterv :dangling resolved)]
     (if (seq dangling)
       ;; A `$`-prefixed value naming no declared op cannot resolve. Refuse the
       ;; batch instead of letting the placeholder be stored as a literal node id.
       (result/err :multi/validation-failed
                   {:errors (mapv (fn [op]
                                    (str "Operation " (:id op)
                                         " references undeclared op ids: "
                                         (pr-str (:dangling op))))
                                  dangling)
                    :total  (count ops)})
       (let [validation  (validate-ops resolved)
             plan-errors (when (:valid validation)
                           (op-plan-errors validate-op resolved))]
         (cond
           (not (:valid validation))
           (result/err :multi/validation-failed
                       {:errors (:errors validation) :total (count ops)})

           (seq plan-errors)
           (result/err :multi/validation-failed
                       {:errors plan-errors :total (count ops)})

           :else
           (let [waved (assign-waves resolved)]
             (result/ok {:waved-ops   waved
                         :wave-groups (group-by :wave waved)}))))))))

(defn- build-dry-run-response
  "Build dry-run plan response from wave groups."
  [wave-groups total-count]
  {:success true
   :dry-run true
   :waves   (into (sorted-map)
                  (map (fn [[w ops]]
                         [w {:ops (mapv #(dissoc % :wave) ops)}])
                       wave-groups))
   :summary {:total total-count :success 0 :failed 0 :waves (count wave-groups)}})

(defn- noop-emit-fx
  "Default FX emitter: discard. Callers override via :emit-fx option."
  [_fx-id _fx-data])

(defn- execute-all-waves
  "Execute all waves sequentially, collect results, emit FX via injected fn.

   The run states which ops committed and which did not: `:committed` lists
   the ids of ops that succeeded (their side effects persist), `:failed` the
   ids of ops that failed or were skipped, both in plan order. `:partial?` is
   true when both are non-empty, i.e. the batch was half-applied."
  [resolve-handler emit-fx wave-groups total-count]
  (let [wave-count  (count wave-groups)
        all-results (atom {})
        wave-log    (atom (sorted-map))]
    (doseq [wave-num (sort (keys wave-groups))]
      (let [wave-ops (get wave-groups wave-num)
            wave-all (execute-and-collect-wave resolve-handler wave-ops @all-results)]
        (doseq [r wave-all]
          (swap! all-results assoc (:id r) r))
        (swap! wave-log assoc wave-num
               {:ops     (mapv #(select-keys % [:id :tool :command]) wave-ops)
                :results wave-all})
        ;; Emit observability FX via injected callback
        (let [op-count (count wave-all)
              success-count (count (filter :success wave-all))
              failed-count (- op-count success-count)]
          (emit-fx :multi/wave-complete
                   {:wave-num      wave-num
                    :op-count      op-count
                    :success-count success-count
                    :failed-count  failed-count
                    :total-waves   wave-count}))
        (doseq [{:keys [id error] :as r} wave-all
                :when (and (not (:success r)) error)]
          (emit-fx :multi/op-error
                   {:op-id    id
                    :tool     (:tool r)
                    :command  (:command r)
                    :error    error
                    :wave-num wave-num}))))

    (let [results       (vals @all-results)
          ordered       (mapcat (comp :results val) @wave-log)
          committed     (into [] (comp (filter :success) (map :id)) ordered)
          failed        (into [] (comp (remove :success) (map :id)) ordered)
          success-cnt   (count (filter :success results))
          failed-cnt    (count (remove :success results))
          timed-out-cnt (count (filter :timed-out results))]
      {:success   (zero? failed-cnt)
       :waves     @wave-log
       :committed committed
       :failed    failed
       :partial?  (boolean (and (seq committed) (seq failed)))
       :summary   (cond-> {:total   total-count
                           :success success-cnt
                           :failed  failed-cnt
                           :waves   wave-count}
                    ;; timeouts surfaced distinctly
                    (pos? timed-out-cnt) (assoc :timed-out timed-out-cnt))})))

(defn run-operations
  "Execute a vector of operations with dependency ordering.

   Pipeline: normalize → validate → param check → assign-waves → execute-per-wave

   Required options:
     :resolve-handler  (fn [tool-name] handler-fn-or-nil)

   Optional options:
     :dry-run?     bool — validate and plan only, don't execute
     :emit-fx      (fn [fx-id fx-data]) — observability hook (default: noop)
     :validate-op  (fn [normalized-op] [error-string ...]) — per-op param
                   check run on EVERY op before ANY op executes; a non-empty
                   answer for one op rejects the whole plan

   Returns:
     {:success bool
      :waves   {1 {:ops [...] :results [...]} ...}
      :summary {:total N :success M :failed F :waves W}
      :committed [op-id ...] :failed [op-id ...] :partial? bool  (executed runs)
      :errors  [...] :plan-rejected? true  (validation errors; nothing ran)}"
  [ops {:keys [resolve-handler dry-run? emit-fx validate-op]
        :or   {emit-fx noop-emit-fx}}]
  (assert (ifn? resolve-handler) "run-operations requires :resolve-handler fn")
  (let [compiled (compile-batch ops validate-op)]
    (if (result/err? compiled)
      {:success        false
       :plan-rejected? true
       :errors         (:errors compiled)
       :summary        {:total (or (:total compiled) (count ops)) :success 0 :failed 0 :waves 0}}
      (let [{:keys [wave-groups]} (:ok compiled)]
        (if dry-run?
          (build-dry-run-response wave-groups (count ops))
          (execute-all-waves resolve-handler emit-fx wave-groups (count ops)))))))

;; =============================================================================
;; Default Batchable reference implementation (T13 Phase 2)
;; =============================================================================

(def ^:private default-batch-schema
  "JSONSchema `:properties` map exposed by the default batch runner.
   Consolidated tools that opt into Batchable via `make-default-runner`
   inherit this schema; custom runners may override `batch-schema`."
  {:operations {:type        "array"
                :description "Vector of operation maps; each requires :tool and :command."
                :items       {:type "object"}}
   :dry_run    {:type        "boolean"
                :description "Validate + plan waves without executing handlers."
                :default     false}})

(defn- coerce-batch-opts
  "Merge caller opts onto the runner's configured defaults. Opts keys
   `:resolve-handler` / `:emit-fx` passed at call-time win; falling back
   to whatever was baked into the runner record."
  [{:keys [resolve-handler emit-fx]} opts]
  (cond-> (or opts {})
    (and resolve-handler (not (contains? opts :resolve-handler)))
    (assoc :resolve-handler resolve-handler)
    (and emit-fx (not (contains? opts :emit-fx)))
    (assoc :emit-fx emit-fx)))

(defn- safe-run-operations
  "`run-operations` guarded so the Batchable never-throws contract holds even
   when a caller omits `:resolve-handler`. A missing handler or any thrown
   exception becomes an `{:success false :errors [...]}` payload."
  [ops opts]
  (try
    (if (ifn? (:resolve-handler opts))
      (run-operations ops opts)
      {:success false
       :errors  ["Batchable requires :resolve-handler fn in opts or runner"]
       :summary {:total (count ops) :success 0 :failed 0 :waves 0}
       :waves   {}})
    (catch Throwable t
      (log/error t {:event :batch-execute-crash :op-count (count (or ops []))})
      {:success false
       :errors  [(str "batch-execute crashed: " (ex-message t))]
       :summary {:total (count (or ops [])) :success 0 :failed 0 :waves 0}
       :waves   {}})))

(defrecord DefaultBatchRunner [resolve-handler emit-fx]
  proto/Batchable
  (batch-execute [this ops opts]
    (safe-run-operations ops (coerce-batch-opts this opts)))
  (batch-schema [_this]
    default-batch-schema)

  proto/DAGBatchable
  (batch-with-deps [this ops opts]
    (safe-run-operations ops (coerce-batch-opts this opts)))

  proto/StreamingBatchable
  (batch-stream [this ops opts on-event]
    (let [merged (coerce-batch-opts this opts)
          wrapped (fn [fx-id fx-data]
                    (result/rescue-log "batch-stream/on-event" nil
                      (when on-event (on-event fx-id fx-data)))
                    (when-let [prior (:emit-fx opts)]
                      (result/rescue-log "batch-stream/prior-emit-fx" nil
                        (prior fx-id fx-data))))]
      (safe-run-operations ops (assoc merged :emit-fx wrapped)))))

(defn make-default-runner
  "Construct a `DefaultBatchRunner` satisfying `Batchable` / `DAGBatchable`
   / `StreamingBatchable`. Both keys are optional; callers can also pass
   `:resolve-handler` / `:emit-fx` inside opts at each `batch-execute`
   call, and per-call values win over baked-in ones.

   Example:
     (def runner (make-default-runner
                    {:resolve-handler resolve-tool-handler
                     :emit-fx         fire-fx!}))
     (proto/batch-execute runner ops {:dry-run? true})"
  [{:keys [resolve-handler emit-fx] :as _cfg}]
  (->DefaultBatchRunner resolve-handler emit-fx))

;; =============================================================================
;; Contracts
;; =============================================================================
;;
;; The value objects of the batch runner. They are defined HERE, beside the
;; runner, and not in hive-mcp.batch.* (that directory holds the Batchable
;; protocol and its adapters, not the runner's values).

(def Op
  "An operation map with KEYWORD keys (the DSL). `:depends_on` is a vector, or
   a single id string (`normalize-op` coerces it). Open: handlers read
   arbitrary params."
  [:map
   [:id {:optional true} [:maybe :string]]
   [:tool {:optional true} [:maybe :string]]
   [:command {:optional true} :any]
   [:depends_on {:optional true} [:maybe [:or :string [:sequential :string]]]]
   [:wave {:optional true} [:maybe :int]]])

(def RawOp
  "An operation as it arrives: keyword keys (the DSL) or string keys (MCP
   JSON). `normalize-op` makes the keys keywords."
  [:or Op [:map-of {:min 1} :string :any]])

(def NormalizedOp
  "An op after `normalize-op`: keyword keys, a non-blank :id, deps a vector."
  [:map
   [:id [:string {:min 1}]]
   [:depends_on {:optional true} [:maybe [:vector :any]]]])

(def ResolveHandler
  "`(fn [tool-name] handler-fn-or-nil)`; callable, so `ifn?`, never `fn?`."
  [:fn {:gen/elements [(constantly nil)
                       (constantly (fn [_op] {:ok true}))
                       (constantly (fn [_op] (throw (ex-info "boom" {}))))]}
   ifn?])

(def EmitFx
  "`(fn [fx-id fx-data])`: the observability hook."
  [:fn {:gen/elements [(fn [_id _data] nil)]} ifn?])

(def OpResult
  "What `execute-op` answers. :result on success, :error on failure."
  [:map
   [:id :any]
   [:tool :any]
   [:command :any]
   [:success :boolean]
   [:result {:optional true} :any]
   [:error {:optional true} [:maybe :string]]])

(def EnrichableResult
  "An op result as `enrich-op-result` reads it."
  [:map
   [:tool {:optional true} :any]
   [:success {:optional true} :any]
   [:result {:optional true} :any]
   [:error {:optional true} :any]])

(def Validation
  "`validate-ops`: valid, or invalid with the reasons."
  [:or
   [:map [:valid [:= true]]]
   [:map [:valid [:= false]] [:errors [:sequential :string]]]])

(def RunOpts
  "Options of `run-operations`."
  [:map
   [:resolve-handler ResolveHandler]
   [:dry-run? {:optional true} [:maybe :boolean]]
   [:emit-fx {:optional true} [:maybe EmitFx]]
   [:validate-op {:optional true}
    [:maybe [:fn {:gen/elements [(constantly [])]} ifn?]]]])

(def Summary
  "The counters of a run."
  [:map
   [:total :int]
   [:success :int]
   [:failed :int]
   [:waves :int]
   [:timed-out {:optional true} :int]])

(def RunResult
  "What `run-operations` answers: a validation refusal, a dry-run plan, or an
   executed run. `:success`, `:summary` always; the rest by arm."
  [:map
   [:success :boolean]
   [:summary Summary]
   [:waves {:optional true} :map]
   [:errors {:optional true} [:sequential :string]]
   [:plan-rejected? {:optional true} :boolean]
   [:committed {:optional true} [:vector :any]]
   [:failed {:optional true} [:vector :any]]
   [:partial? {:optional true} :boolean]
   [:dry-run {:optional true} :boolean]])

(def RunnerConfig
  "Baked-in defaults of a `DefaultBatchRunner`."
  [:map
   [:resolve-handler {:optional true} [:maybe ResolveHandler]]
   [:emit-fx {:optional true} [:maybe EmitFx]]])

(def DefaultRunner
  "A `DefaultBatchRunner` record."
  [:fn {:gen/elements [(->DefaultBatchRunner nil nil)]
        :error/message "must be a hive-mcp.batch.DefaultBatchRunner"}
   #(instance? DefaultBatchRunner %)])

(m/=> normalize-op [:=> [:cat RawOp] NormalizedOp])

(m/=> ref? [:=> [:cat :any] :boolean])

;; Permissive in: the ref walkers are fed whatever a param holds (a nil, or the
;; meta keys of an op with non-string values), so the input is :any / :map.
(m/=> parse-ref [:=> [:cat :any] [:maybe :map]])

(m/=> collect-ref-op-ids [:=> [:cat :map] [:set :any]])

(m/=> resolve-ref [:=> [:cat [:maybe :map] :map] :any])

(m/=> resolve-refs-in-value [:=> [:cat :any :map] :any])

(m/=> resolve-op-refs [:=> [:cat :map :map] :map])


(m/=> enrich-op-result [:=> [:cat EnrichableResult] [:map [:data :any] [:success :any]]])

(m/=> validate-ops [:=> [:cat [:sequential Op]] Validation])

(m/=> assign-waves [:=> [:cat [:sequential Op]] [:sequential [:map [:wave :int]]]])

(m/=> execute-op [:=> [:cat ResolveHandler Op] OpResult])

(m/=> run-operations [:=> [:cat [:sequential Op] RunOpts] RunResult])

(m/=> make-default-runner [:=> [:cat [:maybe RunnerConfig]] DefaultRunner])