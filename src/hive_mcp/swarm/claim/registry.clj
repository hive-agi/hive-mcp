(ns hive-mcp.swarm.claim.registry
  "Span-granular claims on top of the existing claim rows.

   NO SCHEMA MIGRATION, AND WHY THAT IS SOUND
   ==========================================
   `:claim/file` carries `:db/unique :db.unique/identity` and holds a plain
   string. `span/key-of` produces a string too: the bare path for a whole-file
   claim, `path#qn` for a form claim. Writing the span key into that same
   attribute reuses the uniqueness that is already there, so the registry now
   enforces one claim per SPAN with no change to the schema and no rebuild.

   A legacy row keyed on the bare path keeps colliding exactly as it did, which
   is what makes the rollout safe in both directions: an old agent claiming a
   file still blocks every span inside it, because `overlap` treats a :file
   span as a blanket.

   THE KEY DELIBERATELY IGNORES MODE
   =================================
   `path#qn` is the key for BOTH a :body and a :signature claim on that qn.
   That looks lossy and is load-bearing: if the mode were in the key, a :body
   and a :signature claim on the same form would hash to different keys and
   both could be held at once, which is precisely the collision the registry
   exists to stop. Mode travels beside the key in `:claim/mode` and is read
   back for conflict reasoning, never for identity.

   WHAT THIS IS NOT
   ================
   It is not a mutex. Nothing here stops a write. Carto's structural address
   refuses a stale fingerprint on its own, so a lost update is already
   impossible; these rows exist so two agents find out they are aimed at the
   same form before they spend the tokens, and so a refusal can name the form
   and the holder instead of the file."
  (:require [hive-mcp.swarm.claim.graph :as graph]
            [hive-mcp.swarm.claim.span :as span]
            [hive-mcp.swarm.datascript.lings :as lings]
            [taoensso.timbre :as log]
            [clojure.string :as str]
            [hive-mcp.swarm.logic :as logic]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Reading held claims back as spans
;; =============================================================================

;; =============================================================================
;; Schemas
;; =============================================================================

(def ClaimRow
  "A stored claim row, in either shape `held-spans` accepts: raw :claim/*
   attributes or get-all-claims' projected keys. Every key is optional; an
   empty row reads back as a file claim on \"\"."
  [:map
   [:claim/file {:optional true} [:maybe :string]]
   [:claim/qn {:optional true} [:maybe :string]]
   [:claim/mode {:optional true} [:maybe span/Mode]]
   [:claim/slave {:optional true} [:maybe :string]]])

(def HeldSpan
  "A span read back from a claim row, carrying its holder and stored key."
  [:map
   [:span/file :string]
   [:span/mode span/Mode]
   [:span/qn {:optional true} [:maybe :string]]
   [:claim/slave [:maybe :string]]
   [:claim/key :string]])

(def Wanted
  "What a claimant asks for: spans or bare paths, any collection."
  [:or [:sequential span/SpanLike] [:set span/SpanLike]])

(def RenderedConflict
  "A conflict or warning with its rendered :message."
  [:map [:message :string]])

(def AcquireResult
  "`acquire!`: all or nothing, with the refusal's rendered collisions."
  [:map
   [:acquired? :boolean]
   [:conflicts [:vector span/Conflict]]
   [:warnings [:vector [:map]]]
   [:spans-claimed [:int {:min 0}]]
   [:spans-refreshed {:optional true} [:int {:min 0}]]])

(def TxReport
  "A DataScript transaction report, as lings/claim-file! answers it (a record,
   so a map)."
  [:map [:db-after :any] [:tx-data [:sequential :any]]])

(defn row->span
  "Recover a span from a stored claim row.

   `:claim/qn` and `:claim/mode` are read when present. When they are not, the
   row predates spans (or was written by a file-granular caller) and the key is
   parsed instead: everything after the last # is the qn. Parsing is the
   fallback, not the contract, so a row that carries its own fields is always
   believed over the shape of its key."
  [row]
  (let [k     (or (:claim/file row) "")
        qn    (:claim/qn row)
        mode  (:claim/mode row)
        [file parsed-qn] (if-let [i (str/last-index-of k "#")]
                           [(subs k 0 i) (subs k (inc i))]
                           [k nil])
        qn'   (or qn parsed-qn)]
    (assoc (if qn'
             (span/form-span file qn' (or mode :body))
             (span/file-span file))
           :claim/slave (:claim/slave row)
           :claim/key   k)))

(m/=> row->span [:=> [:cat ClaimRow] HeldSpan])

(defn- created-ms
  "Epoch millis of a claim row's creation, or nil when it has none.

   `:claim/created-at` is written as an inst by `conn/now`, but rows arrive
   from tests and from older writers as a bare long. Reading only one of the
   two would make every row of the other shape look ageless, which fails OPEN:
   an ageless claim is never stale and blocks its form forever."
  [row]
  (let [v (or (:created-at row) (:claim/created-at row))]
    (cond
      (nil? v)     nil
      (number? v)  (long v)
      (inst? v)    (inst-ms v)
      :else        nil)))

(defn- epoch-ms
  "Epoch millis of an inst or a bare long, else nil."
  [v]
  (cond
    (number? v) (long v)
    (inst? v)   (inst-ms v)
    :else       nil))

(defn- touched-ms
  "Epoch millis of a claim row's last refresh, or nil when it was never touched.

   `refresh-claim!` stamps `:claim/heartbeat-at`; `held-spans` copies it onto
   the projected row as :touched-at. Every spelling is read so a projection
   that grows the field later is honoured without a change here."
  [row]
  (some (comp epoch-ms row)
        [:touched-at :claim/touched-at :heartbeat-at :claim/heartbeat-at]))

(defn last-active-ms
  "Epoch millis of a claim row's LAST ACTIVITY: the later of its creation and
   its last refresh. nil when it carries neither.

   This is what makes the claim a lease rather than a timer: an agent that keeps
   writing its form keeps its claim, however long ago it first took it. A legacy
   row, never refreshed, falls back to its creation time exactly as before."
  [row]
  (let [ts (keep identity [(created-ms row) (touched-ms row)])]
    (when (seq ts) (reduce max ts))))

(m/=> last-active-ms [:=> [:cat [:map-of :keyword :any]] [:maybe :int]])

(defn- stale-row?
  "True when a claim has had no activity for longer than `threshold-ms`.

   Activity is `last-active-ms`, so a refreshed claim stays live however old its
   creation. A row with no readable timestamp is NOT stale. That is the
   conservative direction: keeping a claim whose age is unknown costs one agent
   a wait, while dropping it hands the form to a second editor while the first
   may still be in it."
  [row now-ms threshold-ms]
  (if-let [active (last-active-ms row)]
    (> (- now-ms active) threshold-ms)
    false))

(defn heartbeats
  "{claim-key heartbeat-inst} for every claim that was ever refreshed.

   `get-all-claims` projects a closed field list that does not include the
   heartbeat, so it is read here with one query. A store that cannot answer
   (no swarm addon, no connection) yields {} and every claim falls back to its
   creation time, which is the pre-lease behaviour, never a looser one."
  []
  (try
    (let [q-db       (requiring-resolve 'hive-mcp.swarm.datascript/q-db)
          current-db (requiring-resolve 'hive-mcp.swarm.datascript/current-db)]
      (into {}
            (q-db (current-db)
                  '[:find ?k ?h
                    :where
                    [?e :claim/file ?k]
                    [?e :claim/heartbeat-at ?h]])))
    (catch Throwable no-store-means-creation-age
      (log/debug "claim heartbeats unavailable:" (ex-message no-store-means-creation-age))
      {})))

;; boundary: one query over the swarm claim store, {} when it cannot answer
(m/=> heartbeats [:=> [:cat] [:map-of :string inst?]])

(defn key-stale?
  "True when the claim keyed `k` exists and has had no activity for
   `threshold-ms` (default the store's stale threshold). The lease-aware
   replacement for the store's creation-age `claim-stale?`."
  ([k] (key-stale? k lings/default-stale-threshold-ms))
  ([k threshold-ms]
   (if-let [info (lings/get-claim-info k)]
     (stale-row? (assoc info :touched-at (get (heartbeats) k))
                 (System/currentTimeMillis)
                 threshold-ms)
     false)))

;; boundary: reads the claim row and its heartbeat from the swarm store
(m/=> key-stale? [:function
                  [:=> [:cat :string] :boolean]
                  [:=> [:cat :string [:int {:min 0}]] :boolean]])

(defn held-spans
  "Live claims as spans, each carrying its holder.

   Stale claims are DROPPED by default. A ling that died holding a span would
   otherwise fence that form off forever, and since a claim is advisory (carto
   refuses a stale fingerprint regardless) honouring a dead one buys no safety
   and costs every later agent. `:include-stale?` keeps them, for the claim
   listing tools that exist to show exactly that.

   Staleness is measured from LAST ACTIVITY (`last-active-ms`: the later of
   creation and the last `refresh-claim!` heartbeat), so a claim is a lease its
   holder keeps by working, not a timer that runs out under it.

   `:drop-dead?` also drops claims whose holder fails `lings/holder-live?`
   (unregistered, or in a dead status), the rule `claim-file!` already uses to
   take such a key over. Off by default so listings still show them."
  ([] (held-spans nil))
  ([{:keys [include-stale? threshold-ms now-ms drop-dead?]
     :or   {include-stale? false drop-dead? false}}]
   (let [threshold (or threshold-ms lings/default-stale-threshold-ms)
         now       (or now-ms (System/currentTimeMillis))
         beats     (heartbeats)
         live?     (memoize lings/holder-live?)]
     (into []
           (comp
            (map (fn [row]
                   ;; get-all-claims projects :file/:slave-id/:qn/:mode rather
                   ;; than raw attributes, so accept both shapes.
                   (let [row (cond-> row
                               (and (:file row) (not (:claim/file row)))
                               (assoc :claim/file (:file row))

                               (and (:slave-id row) (not (:claim/slave row)))
                               (assoc :claim/slave (:slave-id row))

                               (and (:qn row) (not (:claim/qn row)))
                               (assoc :claim/qn (:qn row))

                               (and (:mode row) (not (:claim/mode row)))
                               (assoc :claim/mode (:mode row)))
                         beat (get beats (:claim/file row))]
                     (cond-> row
                       (and beat (not (:touched-at row))) (assoc :touched-at beat)))))
            (remove (fn [row]
                      (and (not include-stale?)
                           (stale-row? row now threshold))))
            (remove (fn [row]
                      (and drop-dead? (not (live? (:claim/slave row))))))
            (map row->span))
           (lings/get-all-claims)))))

;; boundary: reads the swarm claim store
(m/=> held-spans [:function
                  [:=> [:cat] [:vector HeldSpan]]
                  [:=> [:cat [:maybe [:map
                                      [:include-stale? {:optional true} :boolean]
                                      [:threshold-ms {:optional true} [:maybe [:int {:min 0}]]]
                                      [:now-ms {:optional true} [:maybe :int]]
                                      [:drop-dead? {:optional true} [:maybe :boolean]]]]]
                   [:vector HeldSpan]]])

;; =============================================================================
;; Conflict check
;; =============================================================================

(defn conflicts-for
  "Held claims that block `wanted` for `slave-id`, each with a reason.

   `scope` selects the carto index used for the signature-versus-caller rule.
   nil, or a host without carto, drops that rule and keeps the local ones."
  ([wanted slave-id] (conflicts-for wanted slave-id nil))
  ([wanted slave-id scope]
   (span/conflicts (graph/callers-fn scope) (held-spans) wanted slave-id)))


(m/=> conflicts-for [:function
                     [:=> [:cat span/SpanLike [:maybe :string]] [:vector span/Conflict]]
                     [:=> [:cat span/SpanLike [:maybe :string] [:maybe :string]] [:vector span/Conflict]]])

(defn available?
  "True when nothing blocks `wanted` for `slave-id`."
  ([wanted slave-id] (available? wanted slave-id nil))
  ([wanted slave-id scope]
   (empty? (conflicts-for wanted slave-id scope))))

(m/=> available? [:function
                  [:=> [:cat span/SpanLike [:maybe :string]] :boolean]
                  [:=> [:cat span/SpanLike [:maybe :string] [:maybe :string]] :boolean]])

;; =============================================================================
;; Acquire and release
;; =============================================================================

(defn claim-span!
  "Record a claim on `s` for `slave-id`, unconditionally.

   Persists `:claim/qn` and `:claim/mode` beside the key. The key alone cannot
   carry mode (a :body and a :signature claim on one form must share a key so
   they collide on :db/unique), so a claim that stored only its key read back
   as :body and the signature-versus-caller rule never fired on real data.

   The caller is responsible for having checked conflicts; `acquire!` is the
   version that does both under one lock."
  [s slave-id & [{:keys [task-id prior-hash]}]]
  (let [sp (span/span s)
        k  (span/key-of sp)]
    (log/debug "claiming span" k "mode" (:span/mode sp) "for" slave-id)
    (lings/claim-file! k slave-id {:task-id    task-id
                                   :prior-hash prior-hash
                                   :qn         (:span/qn sp)
                                   :mode       (:span/mode sp)})))

;; boundary: one claim row upserted; the slave must already be registered
(m/=> claim-span! [:function
                   [:=> [:cat span/SpanLike :string] TxReport]
                   [:=> [:cat span/SpanLike :string [:maybe [:map
                                                           [:task-id {:optional true} [:maybe :string]]
                                                           [:prior-hash {:optional true} [:maybe :string]]]]]
                    TxReport]])

(defn release-span!
  "Release the claim on `s`."
  [s]
  (lings/release-claim! (span/key-of s)))

;; boundary: the tx-report, or nil when nothing held that key
(m/=> release-span! [:=> [:cat span/SpanLike] [:maybe TxReport]])

(defn- claim-lock
  "THE claim lock, resolved per call and shared.

   This is deliberately the very atom `coordinator/atomic-claim-files!` locks,
   not a second one. Two mutexes guarding one invariant is not mutual
   exclusion: while both the file-granular and the span-granular path are live,
   a claim taken through either has to serialize against the other, and they
   only do if they contend on one object. Held identical across calls, which
   `registry-test` asserts rather than assumes.

   A fn, not a def: resolving it at load would require the swarm addon for
   this namespace to load at all, so public hive-mcp without hive-agent could
   not start."
  []
  (logic/get-logic-db-atom))

(defn- own-hold?
  "True when `held` already records `slave-id` holding `s` in the same mode, so
   claiming it again is a refresh, not a new claim."
  [held s slave-id]
  (let [k (span/key-of s)]
    (boolean (some #(and (= k (:claim/key %))
                         (= slave-id (:claim/slave %))
                         (= (:span/mode s) (:span/mode %)))
                   held))))

(defn acquire!
  "Check every span in `wanted` and claim them all, or claim none.

   All-or-nothing on purpose: a partial acquisition leaves an agent holding
   half a refactor and blocking somebody else with it.

   `ctx` (optional, from `span/context-for`) anchors the comparison at the
   claimant's working directory. With a hive-agent that understands it, a hold
   on the same file through ANOTHER worktree is reported under :warnings and
   does not refuse; without one, :warnings is always empty.

   A span `slave-id` already holds in the same mode is REFRESHED
   (`lings/refresh-claim!`: its heartbeat moves to now, its creation time is
   kept) rather than claimed again, so re-acquiring renews the lease.
   `:drop-dead?` makes claims of dead or unregistered holders not block (see
   `held-spans`).

   Returns {:acquired? bool :conflicts [...] :warnings [...] :spans-claimed n
            :spans-refreshed n}.
   Each conflict and warning carries :file :qn :mode :held-by :reason plus a
   rendered :message, so the refusal tells an agent which form to wait on
   rather than which file."
  [wanted slave-id & [{:keys [task-id scope ctx drop-dead?]}]]
  (let [spans  (mapv span/span wanted)
        render (fn [xs] (mapv #(assoc % :message (span/explain %)) xs))]
    (if (empty? spans)
      {:acquired? true :conflicts [] :warnings [] :spans-claimed 0 :spans-refreshed 0}
      (locking (claim-lock)
        (let [callers  (graph/callers-fn scope)
              held     (held-spans {:drop-dead? drop-dead?})
              assessed (mapv #(span/assess callers held % slave-id ctx) spans)
              found    (vec (mapcat :conflicts assessed))
              warned   (render (distinct (mapcat :warnings assessed)))]
          (if (seq found)
            (do (log/info "claim refused for" slave-id "on" (count spans)
                          "spans:" (count found) "conflicts")
                {:acquired?       false
                 :spans-claimed   0
                 :spans-refreshed 0
                 :conflicts       (render found)
                 :warnings        warned})
            (let [{renew true fresh false} (group-by #(own-hold? held % slave-id) spans)]
              (doseq [s renew]
                (lings/refresh-claim! (span/key-of s)))
              (doseq [s fresh]
                (claim-span! s slave-id {:task-id task-id}))
              {:acquired?       true
               :conflicts       []
               :warnings        warned
               :spans-claimed   (count spans)
               :spans-refreshed (count renew)})))))))

(m/=> acquire! [:function
                [:=> [:cat Wanted :string] AcquireResult]
                [:=> [:cat Wanted :string [:maybe [:map
                                                   [:task-id {:optional true} [:maybe :string]]
                                                   [:scope {:optional true} [:maybe :string]]
                                                   [:ctx {:optional true} [:maybe span/Ctx]]
                                                   [:drop-dead? {:optional true} [:maybe :boolean]]]]]
                 AcquireResult]])
