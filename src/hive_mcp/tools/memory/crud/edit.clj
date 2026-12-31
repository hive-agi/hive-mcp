(ns hive-mcp.tools.memory.crud.edit
  "Edit handler for memory entries.

   In-place mutation preserves entry ID, which preserves all KG edges
   (edges are keyed by entry ID, never content). Content changes trigger
   re-embedding via IMemoryStore/update-entry! — the Chroma backend's
   index-memory-entry! path re-embeds transparently on content change.

   Kanban move-to-status! already relies on the same primitive (see
   tools/memory_kanban.clj:292), so this handler just surfaces it to
   callers as a first-class MCP command.

   Batch edit runs sequentially for now. Addendum 20260423133956-0aa648bc
   tracks the single-Chroma-upsert + single-Datalevin-tx optimization as
   follow-up work; correctness ships first."
  (:require [hive-mcp.tools.memory.core :refer [with-store]]
            [hive-mcp.tools.memory.duration :as duration]
            [hive-mcp.tools.core :as core :refer [mcp-json mcp-error]]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.plan.plans :as plans]
            [hive-mcp.memory.type-registry :as type-registry]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-mcp.memory.write-events :as write-events]
            [malli.core :as m]
            [hive-mcp.resilience.swallow :as swallow]
            [hive-mcp.tools.memory.card-boundary :as card]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- normalize-type
  "Canonicalize a type parameter into its safe token form, auto-registering
   unknown-but-safe types with sane defaults (symmetric with the add path).
   Nil (no type change) passes through as nil."
  [t]
  (when t (type-registry/ensure-type! t)))

(defn- validate-type!
  "Throw ex-info with :invalid-type marker when the incoming type is unsafe
   (bad charset / oversized — see type-registry/safe-type?). Unknown-but-safe
   types are accepted (and auto-registered by normalize-type). Nil is allowed
   (means 'no type change')."
  [t]
  (when (and t (not (type-registry/valid-type? t)))
    (throw (ex-info (str "Invalid memory type: " (pr-str t)
                         ". Type must be a safe token — letters, digits, '_' or '-', "
                         "starting with a letter, max " type-registry/max-type-length
                         " chars.")
                    {:type :invalid-type :value t}))))

(def edit-params
  "Params an edit acts on."
  #{:id :type :content :find :replace :tags :duration :abstraction_level :reason})

(def envelope-params
  "Routing/transport params a call may carry that the edit itself ignores.
   Keys whose name starts with `_` (e.g. :_caller_id, :_caller_cwd) are
   transport-injected and are accepted as well."
  #{:command :tool :directory :agent_id :project_id :project-id
    :async :async-timeout-ms :timeout_ms :compact :depends_on})

(defn- injected-param?
  [k]
  (str/starts-with? (if (keyword? k) (name k) (str k)) "_"))

(defn unrecognised-params
  "Sorted vector of the param names in `params` that are neither edit params,
   envelope params, nor transport-injected. Empty when every key is known."
  [params]
  (->> (keys params)
       (remove #(or (edit-params %) (envelope-params %) (injected-param? %)))
       (map #(if (keyword? %) (name %) (str %)))
       sort
       vec))

(defn- unrecognised-params-message
  [unknown]
  (str "Unrecognised edit param(s): " (str/join ", " unknown)
       ". memory edit accepts: "
       (str/join ", " (sort (map name edit-params)))
       "."))

(defn- invalid-edit!
  [msg data]
  (throw (ex-info msg (assoc data :type :invalid-edit))))

(defn- find-replace
  "Replace the single occurrence of `find` in `text` with `replace`.
   Throws ex-info {:type :invalid-edit} when `find` occurs zero or more than
   one time (overlapping occurrences count)."
  [text find replace]
  (let [i (.indexOf ^String text ^String find)]
    (cond
      (neg? i)
      (invalid-edit! "find text not found in entry content" {:find find})

      (not (neg? (.indexOf ^String text ^String find (int (inc i)))))
      (invalid-edit! (str "find text matches more than once in entry content;"
                          " extend it until it is unique")
                     {:find find})

      :else
      (str (subs text 0 i) replace (subs text (+ i (count find)))))))

(defn- resolve-content
  "Effective new content of an edit: `:content` verbatim, or `:find`/`:replace`
   applied to the existing content (exact substring, unique match). Nil when
   the edit does not touch content. Throws ex-info {:type :invalid-edit} when
   :find/:replace are incomplete, non-string, blank :find, combined with
   :content, or :find is not a unique match.

   Also throws {:type :invalid-edit} when the existing content is not a
   string: a kanban card's content is a map ({:title :status :description
   ...}), and casting it to String surfaced as a bare ClassCastException that
   read like a backend fault. The error names `kanban update` instead."
  [existing {:keys [content find replace] :as params}]
  (let [find?    (contains? params :find)
        replace? (contains? params :replace)
        current  (:content existing)]
    (cond
      (not (or find? replace?))
      content

      (some? content)
      (invalid-edit! "content and find/replace are mutually exclusive" {})

      (not (and find? replace?))
      (invalid-edit! "find and replace must be given together" {})

      (not (and (string? find) (not (str/blank? find))))
      (invalid-edit! "find must be a non-blank string" {:find find})

      (not (string? replace))
      (invalid-edit! "replace must be a string" {:replace replace})

      (not (or (nil? current) (string? current)))
      (invalid-edit! (str "find/replace needs string content, but this entry's"
                          " content is a " (if (map? current) "map" (str (type current)))
                          (when (map? current)
                            "; a kanban card is edited with `kanban update`"
                            )
                          ".")
                     {:content-type (str (type current))})

      :else
      (find-replace (or current "") find replace))))

(defn- requested-duration
  "The duration an edit EXPLICITLY asks for, as a duration-name string, or nil
   when it asks for none. Absent, nil and blank all mean 'not passed', so
   the stored duration is preserved. A blank value used to be written through
   as an empty duration with no expiry (card 20261102185846-041d31e2). A
   value that is not a duration name throws {:type :invalid-edit}, and
   nothing is written."
  [params]
  (let [d (get params :duration)
        s (some-> d (#(if (keyword? %) (name %) (str %))) str/trim not-empty)]
    (when s
      (when-not (duration/valid-duration? s)
        (invalid-edit! (str "duration must be one of "
                            (str/join ", " duration/duration-order)
                            "; got " (pr-str d))
                       {:duration d}))
      s)))

(defn- build-updates
  "Compute the partial-update map from the incoming edit params against the
   existing entry. Returns [updates content-changed?] or [{} false refusal].

   :duration and :expires are written ONLY when the caller passed a duration
   (`requested-duration`). Every other edit (content, find/replace, tags,
   type, including a review landing an axiom) leaves the stored duration
   exactly as it is."
  [existing {:keys [type tags abstraction_level] :as params}]
  (let [content (resolve-content existing params)
        refusal (card/refusal existing {:type type :content content :tags tags})
        duration (requested-duration params)
        ;; Same write gate as the add path: an edit may not launder an entry
        ;; into a human-gated type either. Parking rewrites BOTH the type and
        ;; the tags, merging onto the entry's existing tags when the edit did
        ;; not supply its own.
        {eff-type :type :keys [queued? gate requested]}
        (when type (type-registry/resolve-write-type type))

        new-type         (normalize-type (or eff-type type))
        gated-tags       (when queued?
                           (type-registry/queued-tags
                            (if (some? tags) tags (:tags existing))
                            gate requested))
        content-changed? (and (some? content) (not= content (:content existing)))
        requested-updates
        (cond-> {}
          new-type          (assoc :type new-type)
          content-changed?  (assoc :content content
                                   :content-hash (mem-proto/content-hash content))
          (some? tags)      (assoc :tags tags)
          ;; after the caller's tags, so parking always wins
          gated-tags        (assoc :tags gated-tags)
          duration          (assoc :duration duration
                                   :expires (or (duration/calculate-expires duration) ""))
          abstraction_level (assoc :abstraction-level abstraction_level))
        updates (cond-> requested-updates
                  (seq requested-updates)
                  (assoc :updated (mem-proto/iso-timestamp)))]
    (if refusal [{} false refusal] [updates content-changed?])))

(defn- store-holding
  "Resolve the registered store that actually holds `id`, plus the entry it
   holds. The :default slot is probed first, then every other registered slot
   (:kanban, :carto, …), so an edit reaches an entry wherever it lives —
   matching the unified READ that `kanban get` already performs.

   Returns [store existing], or nil when no registered store has the id."
  [id]
  (let [default (mem-proto/get-store)
        others  (->> (mem-proto/registered-stores)
                     (remove (fn [[k _]] (= k :default)))
                     (map val))]
    (or (when-let [e (mem-proto/get-entry default id)]
          [default e])
        (some (fn [s]
                (when-let [e (swallow/attempt (mem-proto/get-entry s id))]
                  [s e]))
              others))))

(defn- write-visible?
  "True when `entry` (a fresh read) already carries every field `updates`
   asked for. :updated is a timestamp the store may restamp, so it is not
   compared; tags are compared as sets because stores do not keep order."
  [entry updates]
  (boolean
   (and (map? entry)
        (not (:error entry))
        (every? (fn [[k v]]
                  (case k
                    :updated true
                    :tags    (= (set v) (set (:tags entry)))
                    (= v (get entry k))))
                updates))))

(defn- readback-verified
  "Fresh read of `id`, marked `:readback :verified`, when it already shows
   `updates`; nil otherwise or when the read itself fails."
  [store id updates]
  (let [e (swallow/attempt (mem-proto/get-entry store id))]
    (when (write-visible? e updates)
      (assoc e :readback :verified))))

(defn- updated-entry
  "Normalize the store-dependent return of `IMemoryStore/update-entry!`.

   Milvus/Chroma answer with the updated entry MAP; the qdrant store backing
   the :kanban slot answers with the entry ID STRING. Both are successes.
   Returns the updated entry map, or nil when the write did not land.

   An id answer whose read-back is not visible yet (eventual store) is a
   success marked `:readback :pending`.

   ANY OTHER ANSWER (an `{:error ..}` failure map, nil, a thrown call) does
   not mean the write was lost. Under contention the milvus store answers a
   failure when an RPC deref or the embedding gate times out, while the
   upsert it already sent can still land (seen on async `memory review`: 3 of
   7 'failed' reviews were saved). So the verdict is read from the store:
   a fresh read showing every requested field is a success. When it does not
   show them, the update is sent ONCE more (it carries absolute values, so a
   repeat is idempotent) and judged the same way. `retry!` performs that
   repeat; it is the store call itself in production."
  ([store id updated updates]
   (updated-entry store id updated updates
                  #(mem-proto/update-entry! store id updates)))
  ([store id updated updates retry!]
   (cond
     (and (map? updated) (not (:error updated))) updated
     (and (string? updated) (= updated id))      (or (mem-proto/get-entry store id)
                                                     {:id id :readback :pending})
     :else
     (or (readback-verified store id updates)
         (let [again (try (retry!) (catch Throwable t
                                     (log/warn "Memory edit retry threw for" id ":" (ex-message t))
                                     nil))]
           (cond
             (and (map? again) (not (:error again))) again
             (and (string? again) (= again id))      (or (mem-proto/get-entry store id)
                                                         {:id id :readback :pending})
             :else (readback-verified store id updates)))))))

(def ^:private edit-locks
  (vec (repeatedly 256 #(Object.))))

(defn- plan-entry?
  "True when `entry` is a plan record — the only type mirrored into the
   dedicated plans collection."
  [entry]
  (= "plan" (some-> (:type entry) name)))

(defn- reindex-plan!
  "Re-mirror an edited plan into the `hive-mcp-plans` index.

   The main store is authoritative and already holds the edit; the index is
   derived state keyed by the same id, so index-plan!'s upsert simply replaces
   the stale document. It is re-run on ANY plan edit, not just a content
   change: tags, project, duration and status live in the indexed metadata
   too, and leaving those stale makes `plan query` filter on a lie.

   `plan-status` is carried over from the stored entry rather than hardcoded,
   so an edit can never silently reset an `active` plan to `draft`.

   A failed index must not fail an edit that already landed: it is logged and
   swallowed."
  [entry]
  (try
    (let [steps (plans/count-plan-steps (:content entry))]
      (plans/index-plan!
       (cond-> {:id              (:id entry)
                :type            "plan"
                :content         (:content entry)
                :tags            (:tags entry)
                :project-id      (:project-id entry)
                :duration        (:duration entry)
                :expires         (:expires entry)
                :content-hash    (:content-hash entry)
                :plan-status     (or (:plan-status entry) "draft")
                :abstraction-level (:abstraction-level entry)
                :knowledge-gaps  (:knowledge-gaps entry)
                :agent-id        (:agent-id entry)}
         steps (assoc :steps-count steps))))
    (catch Throwable t
      (log/warn "Plan re-index failed for" (:id entry) "(edit kept, index stale):"
                (or (ex-message t) (str (class t)))))))


(defn- store-failure-text
  "What the store said about a refused update, from its answer `raw`: the error
   key, its own message when it gave one, and for content over the size limit
   what to do about it. nil when the store named no error."
  [raw]
  (when-let [err (and (map? raw) (:error raw))]
    (let [{:keys [message oversize]} (:detail raw)]
      (str "; store said " (pr-str err)
           (when-not (str/blank? (str message)) (str ": " message))
           (when (some #(= :content (:field %)) oversize)
             (str ". Shorten the content or split the entry; sealed content is"
                  " about a third larger than its text"))))))

(defn- apply-edit!
  "Apply a single edit to whichever registered store holds the entry. Returns a
   result map describing the outcome, or nil when no store has the id. Does not
   build MCP-shaped responses — leaves that to the caller so batch ops can
   aggregate cleanly. Announces a successful write through write-events, and
   re-mirrors a plan edit into the plans index (`reindex-plan!`)."
  [{:keys [id reason] :as params}]
  (locking (nth edit-locks (mod (hash id) (count edit-locks)))
    (when-let [[store existing] (store-holding id)]
      (let [[updates content-changed? refusal] (build-updates existing params)]
        (when refusal (invalid-edit! refusal {:id id}))
        (if (empty? updates)
          {:id id :noop true :existing existing}
          (do
            (let [raw     (try (mem-proto/update-entry! store id updates)
                               ;; A timed-out call can still land its write:
                               ;; the verdict comes from updated-entry's read-back.
                               (catch Exception e
                                 (log/warn "Memory edit store call threw for" id ":" (ex-message e))
                                 {:error (or (ex-message e) (str (class e)))}))
                  updated (updated-entry store id raw updates)]
              (when-not updated
                (throw (ex-info (str "Memory store update failed for " id
                                     " (not visible on read-back after one retry"
                                     (store-failure-text raw)
                                     ")")
                                {:type :memory-update-failed
                                 :id id
                                 :store-error (when (map? raw) (:error raw))
                                 :result-type (some-> raw class str)})))
              (log/info "Memory edit:" id
                        "fields:" (vec (keys updates))
                        (when content-changed? "[re-embed]")
                        (when reason (str "reason:" reason)))
              (write-events/notify! :updated {:id          id
                                              :memory-type (:type updated)
                                              :tags        (:tags updated)
                                              :project-id  (:project-id updated)
                                              :fields      (vec (keys updates))})
              (when (plan-entry? updated)
                (reindex-plan! updated))
              {:id               id
               :updated          updated
               :fields-changed   (vec (keys updates))
               :content-changed? content-changed?})))))))

(defn handle-edit
  "Edit a memory entry in place. Entry ID is preserved, so all KG edges —
   keyed by entry ID — survive the edit untouched.

   Params:
     :id                 — required, entry to edit
     :type               — optional, new memory type (validated against registry)
     :content            — optional, new content (triggers re-embed)
     :find / :replace    — optional pair, exclusive with :content: replace the
                           one exact occurrence of :find in the content; zero
                           or multiple occurrences is an error
     :tags               — optional, replaces existing tags
     :duration           — optional, new TTL category
     :abstraction_level  — optional, new abstraction level 1-4
     :reason             — optional, logged for audit; stored later as KG
                           edit-event node once audit-trail slice lands

   Any other param (outside envelope-params and `_`-prefixed transport keys)
   is rejected with an error naming it; nothing is written."
  [{:keys [id type] :as params}]
  (cond
    (or (nil? id) (str/blank? id))
    (mcp-error "id is required (non-blank string)")

    (seq (unrecognised-params params))
    (mcp-error (unrecognised-params-message (unrecognised-params params)))

    :else
    (try
      (validate-type! type)
      (with-store
        (let [result (apply-edit! params)]
          (cond
            (nil? result)
            (mcp-json {:error "Entry not found" :id id})

            (:noop result)
            (mcp-json {:id id :noop true :edit_applied false})

            :else
            (mcp-json {:id id
                       :edit_applied true
                       :fields_changed (:fields-changed result)
                       :content_changed (boolean (:content-changed? result))
                       :content_hash (:content-hash (:updated result))}))))
      (catch clojure.lang.ExceptionInfo e
        (if (#{:invalid-type :edit-conflict} (:type (ex-data e)))
          (mcp-error (.getMessage e))
          (throw e))))))

(defn- batch-op-result
  [op]
  (try
    (when-let [unknown (seq (unrecognised-params op))]
      (invalid-edit! (unrecognised-params-message unknown) {}))
    (validate-type! (:type op))
    (if-let [r (apply-edit! op)]
      (cond
        (:noop r)
        {:id (:id op) :status :noop}

        :else
        {:id               (:id op)
         :status           :edited
         :fields-changed   (:fields-changed r)
         :content-changed? (boolean (:content-changed? r))})
      {:id (:id op) :status :not-found})
    (catch Throwable t
      (log/warn "Batch-edit op failed for" (:id op) ":" (.getMessage t))
      {:id (:id op) :status :error :error (.getMessage t)})))

(defn- tally-statuses
  [results]
  (let [status->count (frequencies (map :status results))]
    {:total     (count results)
     :edited    (get status->count :edited 0)
     :noop      (get status->count :noop 0)
     :not-found (get status->count :not-found 0)
     :errors    (get status->count :error 0)}))

(defn dry-run-op
  "Validate one batch-edit op as apply-edit! would, without writing: known
   params, non-blank id, safe type, entry present, and :content or a :find that
   occurs exactly once. `lookup` maps an id to its stored entry or nil.
   Returns {:id :ok true} or {:id :ok false :error msg}."
  [lookup {:keys [id type] :as op}]
  (try
    (when-let [unknown (seq (unrecognised-params op))]
      (invalid-edit! (unrecognised-params-message unknown) {}))
    (when-not (and (string? id) (not (str/blank? id)))
      (invalid-edit! "id is required (non-blank string)" {}))
    (validate-type! type)
    (let [existing (lookup id)]
      (when-not existing
        (invalid-edit! (str "Entry not found: " id) {:id id}))
      (when-let [refusal (nth (build-updates existing op) 2 nil)]
        (invalid-edit! refusal {:id id})))
    {:id id :ok true}
    (catch Exception e
      {:id id :ok false :error (.getMessage e)})))

(defn handle-batch-edit
  "Apply a batch of edits sequentially. Each operation has the same shape
   as handle-edit params. Returns a summary + per-op result vector.

   Params:
     :operations  — required, seq of {:id ... :type? ... :content? ... :tags? ...}
     :dry-run     — optional, validate every op against the stored entries
                    without writing; returns {:dry_run :op_count :valid
                    :invalid :results [{:id :ok :error?}]}
     :atomic      — accepted but not enforced yet — follow-up ships the single-tx
                    path per addendum 20260423133956-0aa648bc"
  [{:keys [operations dry-run]
    :or   {dry-run false}}]
  (let [duplicate (->> operations (map :id) (remove nil?) frequencies
                       (some (fn [[id n]] (when (> n 1) id))))]
    (cond
      (empty? operations)
      (mcp-error "operations is required (non-empty array of edit ops)")

      duplicate
      (mcp-error (str "Duplicate edit id in batch: " duplicate))

      dry-run
      (with-store
        (let [lookup  (fn [id] (second (store-holding id)))
              results (mapv #(dry-run-op lookup %) operations)
              valid   (count (filter :ok results))]
          (mcp-json {:dry_run  true
                     :op_count (count operations)
                     :valid    valid
                     :invalid  (- (count operations) valid)
                     :results  results})))

      :else
      (with-store
        (let [results (mapv batch-op-result operations)
              summary (tally-statuses results)]
          (mcp-json (assoc summary :results results)))))))

;;; =============================================================================
;;; Contracts
;;; =============================================================================

(def DryRunResult
  "One dry-run verdict: {:id :ok true} or {:id :ok false :error msg}. The id
   is echoed as given (it may be absent or blank on a refused op)."
  [:or
   [:map [:id :any] [:ok [:= true]]]
   [:map [:id :any] [:ok [:= false]] [:error [:maybe :string]]]])

(m/=> unrecognised-params [:=> [:cat [:maybe :map]] [:vector :string]])

(m/=> dry-run-op [:=> [:cat ifn? [:maybe :map]] DryRunResult])

;; Both handlers answer one MCP text response (mcp-json or mcp-error); a
;; with-store boundary turns a store failure into mcp-error.
(m/=> handle-edit [:=> [:cat [:maybe :map]] core/McpResponse])

(m/=> handle-batch-edit [:=> [:cat [:maybe :map]] core/McpResponse])
