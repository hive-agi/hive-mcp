(ns hive-mcp.tools.memory.lifecycle
  "Lifecycle handlers for memory entry duration management.

   Focused modules:
   - This ns: duration, promote, demote, cleanup, expire, expiring-soon
   - decay.clj: staleness decay (handle-decay, run-decay-cycle!)
   - promotion.clj: xpoll auto-promotion (handle-xpoll-promote, run-xpoll-cycle!)

   Re-exports handle-decay and handle-xpoll-promote for backward compatibility
   with tools/memory.clj facade."
  (:require [hive-mcp.tools.memory.core :refer [announce-update! settled-write with-entry with-entry-lock with-store write-refusal]]
            [hive-mcp.tools.memory.scope :as scope]
            [hive-mcp.tools.memory.format :as fmt]
            [hive-mcp.tools.memory.duration :as dur]
            [hive-mcp.tools.memory.decay :as decay]
            [hive-mcp.tools.memory.promotion :as promo]
            [hive-mcp.tools.core :as tcore :refer [mcp-error coerce-int!]]
            [hive-mcp.tools.result-bridge :as rb]
            [hive-mcp.dns.result :as result]
            [hive-mcp.memory.types :as mt]
            [hive-mcp.memory.temporal :as temporal]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.knowledge-graph.edges :as kg-edges]
            [hive-mcp.context.request :as ctx]
            [clojure.data.json :as json]
            [taoensso.timbre :as log]
            [hive-mcp.vectordb.resilience :refer [with-resilience]]
            [hive-mcp.memory.write-events :as write-events]
            [hive-mcp.addons.boot-health :as boot-health]
            [malli.core :as m]
            [hive-mcp.tools.memory.schema :as ms]
            [hive-mcp.tools.memory.read-outcome :as read-outcome]
            [hive-mcp.memory.domain :as domain]
            [hive-spi.memory.contract :as contract]
            [clojure.string :as str]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Duration Management
;; =============================================================================

(defn- write-lifespan!
  "Store DURATION and its expiry on ENTRY, which has the id ID, and announce
   the change; answers the MCP response. The text is untouched, so a store that
   can keep the stored vector (IMemoryStoreMetadataWrite) is asked to, and no
   embedding runs. A write the store refused is an error, never a changed
   duration, and is not announced. The caller read ENTRY under its lock and
   still holds it."
  [id entry duration]
  (let [store   (mem-proto/get-store)
        updates {:duration duration
                 :expires  (or (dur/calculate-expires duration) "")}
        updated (settled-write
                 store id updates
                 (with-resilience
                   (if (mem-proto/metadata-write-store? store)
                     (mem-proto/update-metadata! store id updates)
                     (mem-proto/update-entry! store id updates))))]
    (if-let [refused (write-refusal "Duration" id updated)]
      (mcp-error refused)
      (do
        (announce-update! id entry (merge entry updates) (keys updates))
        {:type "text" :text (json/write-str (fmt/entry->json-alist updated))}))))

(defn handle-set-duration
  "Set duration category for a memory entry."
  [{:keys [id duration]}]
  (log/info "mcp-memory-set-duration:" id duration)
  (with-store
    (with-entry-lock id
      (let [entry (with-resilience (mem-proto/get-entry (mem-proto/get-store) id))
            cause (read-outcome/entry-read-failure entry)]
        (cond
          cause        (mcp-error (read-outcome/read-failure-message id cause))
          (nil? entry) (mcp-error "Entry not found")
          :else        (write-lifespan! id entry duration))))))

(defn- shift-entry-duration
  "Shift entry duration by delta steps."
  [id delta boundary-msg]
  (with-entry-lock id
    (with-entry [entry id]
      (let [{:keys [new-duration changed?]} (dur/shift-duration (:duration entry) delta)]
        (if changed?
          (write-lifespan! id entry new-duration)
          {:type "text" :text (json/write-str {:message boundary-msg
                                               :duration new-duration})})))))

(defn handle-promote
  "Promote memory entry to longer duration."
  [{:keys [id]}]
  (log/info "mcp-memory-promote:" id)
  (shift-entry-duration id +1 "Already at maximum duration"))

(defn handle-demote
  "Demote memory entry to shorter duration."
  [{:keys [id]}]
  (log/info "mcp-memory-demote:" id)
  (shift-entry-duration id -1 "Already at minimum duration"))

;; =============================================================================
;; Cleanup & Expiry
;; =============================================================================

(defn normalize-cleanup-result
  "Coerce a store's cleanup-expired! return into {:count :deleted-ids :repaired}.

   hive-spi.memory.ports/cleanup-expired! does not fix the return shape: the
   Chroma store and the stub answer a map, while hive-milvus answers a bare
   integer total. Destructuring the integer as a map read every key as nil, so
   the tool reported {\"deleted\": null}. A bare count carries no ids, so
   :deleted-ids is empty for it and KG edges for those rows are left to the
   store. Anything else (nil from a failed call) reads as zero."
  [r]
  (cond
    (map? r)     {:count       (or (:count r) (count (:deleted-ids r)))
                  :deleted-ids (vec (:deleted-ids r))
                  :repaired    (or (:repaired r) 0)}
    (integer? r) {:count r :deleted-ids [] :repaired 0}
    :else        {:count 0 :deleted-ids [] :repaired 0}))

(defn handle-cleanup-expired
  "Remove all expired memory entries and clean up their KG edges."
  [_]
  (log/info "mcp-memory-cleanup-expired")
  (with-store
    (let [{:keys [count deleted-ids repaired]} (normalize-cleanup-result
                                                (with-resilience
                                                  (mem-proto/cleanup-expired! (mem-proto/get-store))))
          edges-removed (when (seq deleted-ids)
                          (reduce (fn [total id]
                                    (+ total (kg-edges/remove-edges-for-node! id)))
                                  0 deleted-ids))]
      ;; Temporal dual-write: batch record all deletions from cleanup
      (when (seq deleted-ids)
        (temporal/record-mutations-batch!
         (mapv (fn [did]
                 {:entry-id   did
                  :op         :cleanup
                  :data       {:reason "expired"}})
               deleted-ids)))
      (doseq [did deleted-ids]
        (write-events/notify! :deleted {:id did}))
      (when (pos? (or edges-removed 0))
        (log/info "Cleaned up" edges-removed "KG edges for" count "deleted entries"))
      {:type "text" :text (json/write-str {:deleted count
                                           :kg_edges_removed (or edges-removed 0)
                                           :repaired (or repaired 0)})})))

(defn- remove-edges!
  "Remove the KG edges of the deleted entry ID. {:removed n}, with :error, the
   reason as text, when the graph did not take it. The entry is gone by then,
   so a graph that fails must not turn the deletion into an error."
  [id]
  (try
    {:removed (kg-edges/remove-edges-for-node! id)}
    (catch Exception e
      (log/warn e "KG edges of the deleted entry" id "were not removed")
      {:removed 0 :error (or (ex-message e) (str (class e)))})))

(defn- delete-answer
  "What STORE said to the deletion of the entry ID. A throw is answered as a
   failure: a store that throws on a timeout can still have deleted it."
  [store id]
  (try
    (with-resilience (mem-proto/delete-entry! store id))
    (catch Exception e
      {:success? false :errors [(or (ex-message e) (str (class e)))]})))

(defn- gone?
  "True when STORE, asked again, holds no entry ID. A read that failed is no
   evidence, so it answers false."
  [store id]
  (try (nil? (mem-proto/get-entry store id))
       (catch Exception _ false)))

(defn- expired!
  "Clean up after the deletion of ENTRY, which had the id ID: its KG edges go,
   the deletion is recorded with the full previous state and announced.
   Answers the MCP response, with :kg_edges_error when the edges stayed."
  [id entry]
  (let [{edges-removed :removed edges-error :error} (remove-edges! id)]
    (temporal/record-mutation-silent!
     {:entry-id       id
      :op             :expire
      :data           {:edges-removed edges-removed}
      :previous-value (select-keys entry [:type :content :tags :duration
                                          :helpful-count :unhelpful-count
                                          :access-count :project-id])
      :project-id     (:project-id entry)})
    (write-events/notify! :deleted {:id          id
                                    :memory-type (:type entry)
                                    :tags        (:tags entry)
                                    :project-id  (:project-id entry)})
    (when (pos? edges-removed)
      (log/info "Cleaned up" edges-removed "KG edges for expired entry" id))
    {:type "text" :text (json/write-str (cond-> {:expired id
                                                 :kg_edges_removed edges-removed}
                                          edges-error (assoc :kg_edges_error edges-error)))}))

(defn handle-expire
  "Force-expire (delete) a memory entry by ID and clean up its KG edges. A
   deletion the store did not confirm is an error, unless the entry is gone
   when read again: the edges stay, and nothing is recorded or announced."
  [{:keys [id]}]
  (log/info "mcp-memory-expire:" id)
  (with-entry-lock id
    (with-entry [entry id]
      (let [store   (mem-proto/get-store)
            deleted (delete-answer store id)]
        (if (and (contract/failure? deleted) (not (gone? store id)))
          (mcp-error (write-refusal "Deletion" id deleted))
          (expired! id entry))))))

;; =============================================================================
;; Expiring-Soon Query
;; =============================================================================

(defn- worth-promoting?
  "Filter for entries worth alerting about expiration.
   Uses MemoryType promotion-worthy-types for type-safe dispatch."
  [entry]
  (or (contains? mt/promotion-worthy-types (keyword (or (:type entry) "note")))
      (contains? #{"medium" "long" "permanent"} (:duration entry))))

(defn- entry->expiring-meta
  "Convert entry to expiring-alert format with duration/expires info."
  [entry]
  (assoc (fmt/entry->metadata entry 150)
         :duration (:duration entry)
         :expires (:expires entry)))

(def expiring-params
  "Params `memory expiring` acts on, plus the routing keys a call carries.
   Keys starting with `_` are transport-injected and accepted too."
  #{:days :limit :directory :include-short :include_short :type :scope
    :command :tool :agent_id :project_id :async :async-timeout-ms :timeout_ms})

(defn- unknown-expiring-params [params]
  (->> (keys params)
       (remove #(or (expiring-params %)
                    (str/starts-with? (name %) "_")))
       (map name)
       sort
       vec))

(defn- expiring-visible?
  "True when ENTRY is visible from scope filter SF (ScopeFilter ADT): by a
   visible scope tag, or by its :project-id among the visible projects."
  [sf entry]
  (let [pids (domain/scope->project-ids sf true)]
    (or (nil? pids)
        (scope/matches-scope? entry sf)
        (contains? (set pids) (:project-id entry)))))

(defn- expiring-soon*
  "Pure logic for expiring-soon query. Returns Result.

   Rows are filtered by scope (`:scope` as in memory query, default the
   directory's project and its hierarchy), by `:type` when given, and by
   `worth-promoting?` unless include-short; then sorted soonest-first and
   cut to :limit. A failed store read, or rows dropped for a missing id,
   answer {:results :count :warnings} instead of a bare vector."
  [{:keys [days directory limit include-short include_short type scope] :as params}]
  (let [unknown (unknown-expiring-params params)]
    (if (seq unknown)
      (result/err :memory/unknown-params
                  {:message (str "memory expiring does not accept: " (str/join ", " unknown)
                                 ". Accepted: days, limit, directory, type, scope, include_short.")})
      (let [days-val  (coerce-int! days :days 3)
            limit-val (coerce-int! limit :limit 20)
            short?    (boolean (or include-short include_short))
            directory (or directory (ctx/current-directory))]
        (log/info "mcp-memory-expiring-soon:" days-val "limit:" limit-val "directory:" directory)
        (if-not (mem-proto/store-set?)
          (result/err :memory/store-not-configured
                      {:message (boot-health/with-notice "Memory store not configured")})
          (let [project-id (scope/get-current-project-id directory)
                sf         (domain/parse-scope scope project-id)
                outcome    (read-outcome/classify
                            (with-resilience
                              (mem-proto/entries-expiring-soon (mem-proto/get-store) days-val {})))
                {kept :rows dropped :dropped-null-ids} (read-outcome/kept-rows (:rows outcome))
                rows       (->> kept
                                (filter #(expiring-visible? sf %))
                                (filter #(or (nil? type) (= (name type) (some-> (:type %) name))))
                                (filter #(or short? (worth-promoting? %)))
                                (sort-by (comp str :expires))
                                (take limit-val)
                                (mapv entry->expiring-meta))
                warnings   (read-outcome/warnings outcome {:dropped-null-ids dropped})]
            (when (seq warnings)
              (log/warn "mcp-memory-expiring-soon answered with warnings:" warnings))
            (result/ok (if (seq warnings)
                         {:results rows :count (count rows) :warnings warnings}
                         rows))))))))

(defn handle-expiring-soon
  "List memory entries expiring within N days, filtered by project scope."
  [params]
  (rb/result->mcp (rb/try-result :memory/expiring-soon #(expiring-soon* params))))

;; =============================================================================
;; Re-exports (backward compatibility for tools/memory.clj facade)
;; =============================================================================

(def handle-decay
  "Run scheduled staleness decay on memory entries.
   Delegated to hive-mcp.tools.memory.decay."
  #'decay/handle-decay)

(def handle-xpoll-promote
  "Scan and auto-promote entries accessed across multiple projects.
   Delegated to hive-mcp.tools.memory.promotion."
  #'promo/handle-xpoll-promote)

(def run-decay-cycle!
  "Bounded, idempotent decay cycle for crystallize-session hooks.
   Delegated to hive-mcp.tools.memory.decay."
  #'decay/run-decay-cycle!)

(def run-xpoll-cycle!
  "Run bounded xpoll auto-promotion cycle for crystallize-session hooks.
   Delegated to hive-mcp.tools.memory.promotion."
  #'promo/run-xpoll-cycle!)

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> handle-set-duration
      [:=> [:cat (ms/params [:map [:duration {:optional true} [:maybe ms/DurationName]]])]

       tcore/McpResponse])

(m/=> handle-promote [:=> [:cat ms/McpParams] tcore/McpResponse])
(m/=> handle-demote [:=> [:cat ms/McpParams] tcore/McpResponse])

(m/=> normalize-cleanup-result
      [:=> [:cat [:any {:gen/schema [:or :nil nat-int?
                                     [:map [:count {:optional true} nat-int?]
                                      [:deleted-ids {:optional true} [:vector :string]]
                                      [:repaired {:optional true} nat-int?]]]}]]
       ms/CleanupResult])

(m/=> handle-cleanup-expired [:=> [:cat :any] tcore/McpResponse])
(m/=> handle-expire [:=> [:cat ms/McpParams] tcore/McpResponse])

(m/=> handle-expiring-soon
      [:=> [:cat (ms/params
                  [:map [:days {:optional true} [:maybe [:int {:min 0 :gen/max 30}]]]
                   [:include-short {:optional true} [:maybe :boolean]]])]

       tcore/McpResponse])

;; Facade aliases capture the VALUE of the delegate var, so each carries its
;; own contract (the delegate's contract does not reach callers of these).
(m/=> handle-decay [:=> [:cat ms/McpParams] tcore/McpResponse])
(m/=> handle-xpoll-promote [:=> [:cat ms/McpParams] tcore/McpResponse])
(m/=> run-decay-cycle! [:=> [:cat ms/McpParams] ms/DecayCycle])
(m/=> run-xpoll-cycle! [:=> [:cat ms/McpParams] ms/XpollCycle])
