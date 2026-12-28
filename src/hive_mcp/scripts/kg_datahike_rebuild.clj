;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-mcp.scripts.kg-datahike-rebuild
  "One-off rebuild of the KG datahike store, keeping only durable edges.

   Carto structural edges (both endpoints a UUID) live in the :carto datalevin
   slot and are regenerable by `carto scan`; carto reads already come
   from :carto. They are dropped here. Retraction is infeasible in-heap
   (see memory 20260521153840-1e8a1b05), so we export the keep-set and
   import it into a fresh store.

   Run order (deliberate):
     1. (export-keep-edges! \"/tmp/kg-keep.edn\")   ; against the current store
     2. stop hive-mcp
     3. mv ~/.local/share/hive-mcp/datahike ~/.local/share/hive-mcp/datahike.bloated-bak
     4. start hive-mcp                              ; fresh empty datahike auto-created
     5. (import-keep-edges! \"/tmp/kg-keep.edn\")
     6. (verify)                                    ; snapshot count + carto smoke"
  (:require [hive-mcp.knowledge-graph.connection :as conn]
            [hive-mcp.knowledge-graph.protocol :as proto]
            [hive-mcp.events.core :as events]
            [clojure.java.io :as io]
            [clojure.edn :as edn]
            [taoensso.timbre :as log]
            [malli.core :as m]))

(def ^:private uuid-re
  #"[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}")

(defn- uuid-id? [s]
  (and (string? s) (boolean (re-matches uuid-re s))))

(defn structural-edge?
  "True when both endpoints are UUIDs (carto-derived, regenerable)."
  [e]
  (and (uuid-id? (:kg-edge/from e)) (uuid-id? (:kg-edge/to e))))

(def Entity
  "One pulled entity, or anything else the export may meet: the classifier
   answers :unknown for a non-map, so the domain is every value. The named
   arms come first so generation favours the entities the export reads."
  [:or
   [:map [:kg-edge/id :string]
    [:kg-edge/from {:optional true} [:maybe :string]]
    [:kg-edge/to {:optional true} [:maybe :string]]]
   [:map [:mem-mutation/id :string]]
   [:map-of :keyword :any]
   :any])

(m/=> structural-edge? [:=> [:cat [:maybe :map]] :boolean])

(def ^:private edge-pull
  '[:kg-edge/id :kg-edge/from :kg-edge/to :kg-edge/relation
    :kg-edge/confidence :kg-edge/scope :kg-edge/source-type
    :kg-edge/created-at :kg-edge/last-verified :kg-edge/weight
    :kg-edge/verified])

(def ^:private mutation-pull
  '[:mem-mutation/id :mem-mutation/entry-id :mem-mutation/op
    :mem-mutation/timestamp :mem-mutation/agent-id :mem-mutation/project-id
    :mem-mutation/agent-verified :mem-mutation/data :mem-mutation/previous-value])

(defn entity-kind
  "Classify one pulled entity for the rebuild export. Pure.
     :mutation          :mem-mutation/* audit row (durable, always kept)
     :edge-durable      KG edge with at least one non-UUID endpoint (kept)
     :edge-structural   carto edge, both endpoints UUIDs (dropped, regenerable)
     :unknown           anything else (not exported)

   The 2026-07-01 rebuild exported edges only, so the fresh store started with
   an empty :mem-mutation trail (first row 2026-07-02T14:00Z). Mutation rows
   are the audit trail and are not regenerable, so they are always kept."
  [e]
  (cond
    (not (map? e))        :unknown
    (:mem-mutation/id e)  :mutation
    (not (:kg-edge/id e)) :unknown
    (structural-edge? e)  :edge-structural
    :else                 :edge-durable))

(def EntityKind
  "entity-kind's verdict."
  [:enum :mutation :edge-durable :edge-structural :unknown])

(m/=> entity-kind [:=> [:cat Entity] EntityKind])

(defn keep-entity?
  "True when the rebuild export must carry `e` into the fresh store. Pure."
  [e]
  (contains? #{:mutation :edge-durable} (entity-kind e)))

(m/=> keep-entity? [:=> [:cat Entity] :boolean])

(defn- heap-pct []
  (let [h (.getHeapMemoryUsage (java.lang.management.ManagementFactory/getMemoryMXBean))]
    (int (* 100.0 (/ (.getUsed h) (double (.getMax h)))))))

(defn export-keep-edges!
  "Stream durable (non-structural) edges to `out-path`, one EDN map per line.
   Application heap stays bounded: lazy scan + line-by-line write, holding one
   edge at a time. Returns {:scanned :kept :dropped :max-heap-pct}.

   Also streams every :mem-mutation/* audit row (see `entity-kind`), counted
   under :mutations. Without them a rebuild resets the temporal trail."
  [out-path]
  (with-open [w (io/writer out-path)]
    (let [kept (atom 0) dropped (atom 0) n (atom 0) maxh (atom 0) muts (atom 0)
          write! (fn [e]
                   (.write w (pr-str (dissoc e :db/id)))
                   (.write w "\n"))]
      (doseq [eid (conn/eids-by-attr :kg-edge/id)]
        (let [e (conn/pull-entity edge-pull eid)]
          (swap! n inc)
          (if (keep-entity? e)
            (do (write! e)
                (swap! kept inc))
            (swap! dropped inc)))
        (when (zero? (mod @n 100000))
          (.flush w)
          (swap! maxh max (heap-pct))
          (log/info "kg-rebuild export progress"
                    {:scanned @n :kept @kept :dropped @dropped :heap-pct (heap-pct)})))
      (doseq [eid (conn/eids-by-attr :mem-mutation/id)]
        (let [e (conn/pull-entity mutation-pull eid)]
          (when (keep-entity? e)
            (write! e)
            (swap! muts inc))))
      {:scanned @n :kept @kept :dropped @dropped :mutations @muts :max-heap-pct @maxh})))

(def ExportReport
  "export-keep-edges!' counts."
  [:map
   [:scanned [:int {:min 0}]]
   [:kept [:int {:min 0}]]
   [:dropped [:int {:min 0}]]
   [:mutations [:int {:min 0}]]
   [:max-heap-pct [:int {:min 0 :max 100}]]])

(def OutPath
  "Anything clojure.java.io coerces to a file: a path string or a File."
  [:or [:string {:min 1}]
   [:fn {:gen/schema [:string {:min 1}] :gen/fmap #(java.io.File. (str "/tmp/" %))}
    #(instance? java.io.File %)]])

(m/=> export-keep-edges! [:=> [:cat OutPath] ExportReport])

(defn import-keep-edges!
  "Chunked import of EDN edges (one map per line) into the CURRENT KG store.
   Run only against a FRESH store. Returns {:imported}."
  [in-path & {:keys [chunk] :or {chunk 2000}}]
  (let [imported (atom 0)]
    (with-open [r (io/reader in-path)]
      (doseq [batch (partition-all chunk (line-seq r))]
        (conn/transact-sync! (mapv edn/read-string batch))
        (swap! imported + (count batch))
        (when (zero? (mod @imported 50000))
          (log/info "kg-rebuild import progress" {:imported @imported}))))
    {:imported @imported}))

(m/=> import-keep-edges! [:function
                          [:=> [:cat OutPath] [:map [:imported [:int {:min 0}]]]]
                          [:=> [:cat OutPath [:= :chunk] [:int {:min 1}]]
                           [:map [:imported [:int {:min 0}]]]]])

(defn verify
  "Post-import sanity: total edge count + structural leakage check."
  []
  (let [total (count (conn/eids-by-attr :kg-edge/id))
        leaked (->> (conn/eids-by-attr :kg-edge/id)
                    (map #(conn/pull-entity '[:kg-edge/from :kg-edge/to] %))
                    (filter structural-edge?)
                    (take 1)
                    count)]
    {:total-edges total :structural-leaked? (pos? leaked)}))

(m/=> verify [:=> [:cat] [:map [:total-edges [:int {:min 0}]] [:structural-leaked? :boolean]]])

(defn- actual-store-path
  "Ground-truth on-disk path of the currently-open datahike store, read from
   its own resolved cfg (not a separate config lookup, which can disagree)."
  []
  (get-in (:cfg (proto/get-store)) [:store :path]))

(defn- silence-kg-events!
  "Register no-op handlers for KG lifecycle events. The server wires these via
   edges.stats-events at startup; this standalone JVM does not, and dispatch
   throws on an unregistered event. No-ops also skip the on-store-ready stats
   warm-up (a redundant full-table scan of the store we are about to replace)."
  []
  (let [noop (fn [_ _] {})]
    (doseq [e [:kg.store/ready :kg.edges/added :kg.edges/removed :kg.edges/scope-migrated]]
      (events/reg-event e [] noop))))

(defn rebuild!
  "exec-fn for `clj -X:kg-rebuild`. Run STANDALONE with hive-mcp STOPPED and a
   large heap. exec-args:
     :edn-path  scratch EDN file (default /tmp/kg-keep.edn)
     :confirm?  false (default) = export-only (inspect first);
                true = also move the bloated dir to a timestamped backup,
                recreate a fresh store, import the keep-set, verify.
   The original store is moved (never deleted) to <path>.bloated-bak-<ts>."
  [{:keys [edn-path confirm?] :or {edn-path "/tmp/kg-keep.edn"}}]
  (silence-kg-events!)
  (log/info "kg-rebuild: exporting keep-set" {:edn edn-path})
  (let [exp  (export-keep-edges! edn-path)   ; opens the store as a side effect
        path (actual-store-path)]
    (log/info "kg-rebuild: export done" (assoc exp :store-path path))
    (println "EXPORT:" exp "STORE-PATH:" path)
    (cond
      (not confirm?)
      (do (println "Dry-run (export only). Inspect" edn-path
                   "then re-run with :confirm? true to swap + import.")
          (assoc exp :phase :export-only :store-path path))

      (or (nil? path) (= "" path))
      (throw (ex-info "could not resolve open store path — refusing destructive swap"
                      {:store (some-> (proto/get-store) class .getName)}))

      :else
      (let [bak (str path ".bloated-bak-" (System/currentTimeMillis))]
        (log/info "kg-rebuild: closing store + moving dir" {:path path :bak bak})
        (conn/close!)
        (when-not (.renameTo (io/file path) (io/file bak))
          (throw (ex-info "datahike dir move failed" {:path path :bak bak})))
        (proto/clear-store!)
        (conn/set-backend! :datahike)
        (log/info "kg-rebuild: importing keep-set")
        (let [imp (import-keep-edges! edn-path)
              v   (verify)]
          (conn/close!)
          (shutdown-agents)
          (println "IMPORT:" imp "VERIFY:" v "BACKUP:" bak)
          {:phase :complete :export exp :import imp :verify v :backup bak})))))

(def RebuildArgs
  "rebuild!'s exec-args."
  [:map
   [:edn-path {:optional true} [:string {:min 1}]]
   [:confirm? {:optional true} [:maybe :boolean]]])

(def ImportReport
  "import-keep-edges!' count."
  [:map [:imported [:int {:min 0}]]])

(def VerifyReport
  "verify's sanity report."
  [:map [:total-edges [:int {:min 0}]] [:structural-leaked? :boolean]])

(m/=> rebuild! [:=> [:cat RebuildArgs]
                [:or
                 [:map
                  [:phase [:= :export-only]] [:store-path [:maybe :string]]
                  [:scanned [:int {:min 0}]] [:kept [:int {:min 0}]]
                  [:dropped [:int {:min 0}]] [:mutations [:int {:min 0}]]
                  [:max-heap-pct [:int {:min 0 :max 100}]]]
                 [:map [:phase [:= :complete]] [:export ExportReport]
                  [:import ImportReport] [:verify VerifyReport] [:backup :string]]]])
