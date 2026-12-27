(ns hive-mcp.crystal.persist
  "Per-scope wrap persistence — Step 8 of the per-scope wrap plan
   (memory `20260504173159-46dc47f1`).

   Takes the output of `hive-mcp.crystal.fanout/synthesize-wraps` (a
   vector of `{:pid :entry}` maps) and writes one IMemoryStore entry per
   element. The `:project-id` is resolved from the `:pid` field at the
   boundary — the IMemoryStore add-entry! contract honors `:project-id`
   when present in the entry map (see hive-milvus/record.clj +
   store/schema.clj), so this layer can declare scope **explicitly**
   without going through the pwd-derivation in `tools/memory/crud/write/do-add!`.

   ## Why a separate persist layer (vs. routing through `crud/write/handle-add`)

   `crud/write/do-add!` derives project-id from a single `directory`
   argument; there is no caller-supplied override. Wraps are also
   single-shot inserts — no dedup needed, no KG edges threaded from
   here, no plan-gate validation. The wrap is already a synthesised
   note. Routing through handle-add would either (a) require a new
   `:project-id` opt across the whole crud/write surface (out of
   scope) or (b) trick the resolver via per-pid directories (fragile).

   This namespace cuts the seam by going direct-to-protocol with an
   explicit `:project-id` per entry. Other write characteristics
   (resilience, content-hash, expires) are duplicated minimally so the
   wrap-write path stays self-contained.

   Pure orchestration over `mem-proto/add-entry!` — the only IO seam.
   Tests can stub the protocol via `with-redefs` to assert per-pid
   write-counts and explicit-pid honoring."
  (:require [hive-mcp.crystal.harvest.by-scope :as bs]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.tools.memory.duration :as dur]
            [taoensso.timbre :as log]
            [clojure.string :as str]
            [hive-mcp.memory.write-events :as write-events]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Pid → :project-id resolution
;; =============================================================================

(def ^:const umbrella-project-id
  "The project-id stamped on the umbrella wrap. NOT a real pid — it's a
   sentinel scope that the catchup reader's `scope:multi-project` tag
   surfaces independent of any project hierarchy. Distinct from the
   :umbrella keyword used inside HarvestByScope for routing."
  "multi-project")

(def Wrap
  "One fan-out element: `{:pid <pid-or-:umbrella> :entry <synth entry>}`.

   `:consolidate-into <id>` is set by `crystal.consolidate/apply-folds` on a
   same-day re-wrap: the wrap is then merged into that already-persisted entry
   (id and KG edges preserved) instead of added. It lives at the WRAP level, not
   inside `:entry`, so it can never reach `add-entry!`."
  [:map [:pid [:or [:= :umbrella] [:maybe :string]]]
   [:entry [:map [:type {:optional true} [:or :keyword :string]]
            [:duration {:optional true} [:or :keyword :string]]
            [:content {:optional true} :any]
            [:tags {:optional true} [:maybe [:sequential :string]]]]]
   [:consolidate-into {:optional true} [:maybe :string]]])

(def PersistReport
  [:map [:total [:int {:min 0}]] [:persisted [:int {:min 0}]] [:failed [:int {:min 0}]]
   [:results [:vector [:map [:pid :any] [:project-id [:maybe :string]] [:id [:maybe :string]]
                       [:success? :boolean] [:error [:maybe :string]]]]]
   [:error {:optional true} :string]])

(defn pid->project-id
  "Resolve fan-out pid → IMemoryStore :project-id field value.
   - Real pid string → unchanged
   - umbrella sentinel keyword → `umbrella-project-id` string"
  [pid]
  (if (= pid bs/umbrella-sentinel)
    umbrella-project-id
    (str pid)))

(m/=> pid->project-id [:=> [:cat :any] :string])

;; =============================================================================
;; Single-entry persist
;; =============================================================================

(defn- normalize-entry
  "Project the synth entry into an IMemoryStore-add-entry! ready map.

   - Resolves :project-id from `pid` (no pwd-derivation). A blank pid is
     left unstamped so the store's own resolution applies.
   - Stamps :duration (default :short for wraps).
   - Stamps :expires from the duration (legacy contract).
   - Coerces :type to string (mem-proto contract).
   - Preserves :tags exactly — the scope tag was already prepended in
     step 6 by `fanout/with-scope-tag`."
  [pid entry]
  (let [duration-str (name (or (:duration entry) :short))
        type-str     (name (or (:type entry) :note))
        project-id   (pid->project-id pid)]
    (cond-> (-> entry
                (assoc :type type-str
                       :duration duration-str
                       :expires (dur/calculate-expires duration-str))
                (update :tags #(vec (or % []))))
      (not (str/blank? project-id)) (assoc :project-id project-id))))

(defn- persist-one!
  "Write a single normalised entry through `mem-proto/add-entry!` and announce
   it through write-events. Returns `{:pid :id :success?}` (id may be nil on
   failure)."
  [store {:keys [pid entry] :as _wrap}]
  (try
    (let [normalized (normalize-entry pid entry)
          raw-id     (mem-proto/add-entry! store normalized)
          id?        (and (string? raw-id) (not (str/blank? raw-id)))]
      (log/info "wrap-persist:" {:pid pid :project-id (:project-id normalized)
                                  :id raw-id :ok? id?})
      (when id?
        (write-events/notify! :added {:id          raw-id
                                      :memory-type (:type normalized)
                                      :tags        (:tags normalized)
                                      :project-id  (:project-id normalized)}))
      {:pid pid
       :project-id (:project-id normalized)
       :id (when id? raw-id)
       :success? id?
       :error (when-not id?
                (str "add-entry! returned non-id: " (pr-str raw-id)))})
    (catch Throwable t
      (log/warn "wrap-persist failed for pid" pid ":" (ex-message t))
      {:pid pid :project-id (pid->project-id pid)
       :id nil :success? false :error (ex-message t)})))

;; =============================================================================
;; Public API: persist-wraps!
;; =============================================================================

;; `upgrade-one!` is defined below `persist-wraps!` but a same-day re-wrap needs
;; it here: the fold decision (which wrap merges into which stored entry) is made
;; by `crystal.consolidate` before the write, and `persist-wraps!` is the
;; boundary that honours it.
(declare upgrade-one!)

(defn persist-wraps!
  "Iterate `wraps` (output of `fanout/synthesize-wraps`) and write each
   to the IMemoryStore. Returns a result map:

   ```
   {:total      <count>
    :persisted  <count of success?>
    :failed     <count of !success?>
    :results    [{:pid :project-id :id :success? :error?} ...]}
   ```

   A wrap carrying `:consolidate-into <id>` (stamped by
   `crystal.consolidate/apply-folds` on a same-day re-wrap) is MERGED into that
   stored entry through `upgrade-one!` instead of added, so the day keeps one
   summary and that summary keeps its id and every KG edge. A wrap without the
   marker is added, exactly as before.

   Optional `store-key` (default `:default`) selects the multi-store
   slot — wraps land in the same backend that holds session-summary
   notes today.

   Boundary contract (step 8): `:project-id` is set explicitly from the
   wrap's `:pid` — the IMemoryStore add path will not derive it from
   pwd. Combined with the explicit scope tag from step 6, this fully
   eliminates the bleed at the write layer."
  ([wraps] (persist-wraps! wraps :default))
  ([wraps store-key]
   (if-not (mem-proto/store-set?)
     {:total (count wraps) :persisted 0 :failed (count wraps)
      :results []
      :error "IMemoryStore not registered"}
     (let [store (mem-proto/get-store store-key)
           results (mapv (fn [{:keys [consolidate-into] :as wrap}]
                           (if consolidate-into
                             (upgrade-one! store consolidate-into wrap)
                             (persist-one! store wrap)))
                         wraps)]
       {:total     (count results)
        :persisted (count (filter :success? results))
        :failed    (count (remove :success? results))
        :results   results}))))

(defn- upgrade-one!
  "Rewrite the already-persisted entry `id` with the synthesised `entry`
   (id, and so every KG edge, preserved). Falls back to a fresh add when the
   store refuses the update: a nil/false/`:error` answer OR a throw. A throw
   means nothing was written, so reporting `id` as success would lose the wrap."
  [store id {:keys [pid entry] :as wrap}]
  (let [attempt (try
                  (let [normalized (normalize-entry pid entry)
                        updates    (cond-> (select-keys normalized [:content :tags :type :duration :expires])
                                     (string? (:content normalized))
                                     (assoc :content-hash (mem-proto/content-hash (:content normalized))))]
                    {:normalized normalized
                     :updates    updates
                     :raw        (mem-proto/update-entry! store id updates)})
                  (catch Throwable t
                    (log/warn "wrap-upgrade: update of" id "threw:" (ex-message t))
                    {:raw {:error (or (ex-message t) (str (class t)))}}))
        {:keys [normalized updates raw]} attempt]
    (if (or (nil? raw) (false? raw) (and (map? raw) (:error raw)))
      (do (log/warn "wrap-upgrade: update refused for" id "- adding instead")
          (assoc (persist-one! store wrap) :upgraded-from id))
      (do (log/info "wrap-upgrade:" {:pid pid :id id})
          (try
            (write-events/notify! :updated {:id id :memory-type (:type normalized)
                                            :tags (:tags normalized)
                                            :project-id (:project-id normalized)
                                            :fields (vec (keys updates))})
            (catch Throwable t
              (log/warn "wrap-upgrade: update of" id "landed, announce failed:" (ex-message t))))
          {:pid pid :project-id (:project-id normalized) :id id
           :success? true :error nil :upgraded? true}))))

(defn upgrade-wraps!
  "Upgrade the mechanical wraps already persisted (`persisted`, the
   `persist-wraps!` report) with the synthesised `wraps`. A synthesised wrap
   whose pid already has a persisted entry rewrites that entry in place; one
   without is added. A persisted entry the synthesis did not answer for stays
   as written. Returns a PersistReport over the union."
  ([persisted wraps] (upgrade-wraps! persisted wraps :default))
  ([persisted wraps store-key]
   (if-not (mem-proto/store-set?)
     persisted
     (let [store    (mem-proto/get-store store-key)
           by-pid   (into {} (keep (fn [r] (when (and (:success? r) (:id r)) [(:pid r) (:id r)])))
                          (:results persisted))
           upgraded (mapv (fn [{:keys [pid] :as w}]
                            (if-let [id (get by-pid pid)]
                              (upgrade-one! store id w)
                              (persist-one! store w)))
                          wraps)
           answered (set (map :pid wraps))
           kept     (remove #(contains? answered (:pid %)) (:results persisted))
           results  (vec (concat upgraded kept))]
       {:total     (count results)
        :persisted (count (filter :success? results))
        :failed    (count (remove :success? results))
        :results   (mapv #(select-keys % [:pid :project-id :id :success? :error]) results)}))))

(m/=> upgrade-wraps! [:function
                      [:=> [:cat PersistReport [:sequential Wrap]] PersistReport]
                      [:=> [:cat PersistReport [:sequential Wrap] :keyword] PersistReport]])

(m/=> persist-wraps! [:function [:=> [:cat [:sequential Wrap]] PersistReport] [:=> [:cat [:sequential Wrap] :keyword] PersistReport]])