(ns hive-mcp.hot.core
  "Hot-reload of hive-mcp's OWN namespaces through hive-hot, scoped the way
   the `hot` tool scopes an addon reload.

   Collect: the classpath root core's source resolves to, the loaded
   namespaces that define a protocol (hive-mcp.hot.self) and the loaded
   namespaces that hold live state (hive-mcp.hot.keep). Promote: the
   interlock those sets imply and the projection of a hive-hot plan.
   Boundary: `plan` (what a reload would do) and `reload!` (do it, then the
   repairs a namespace reload cannot make by itself: refresh the tool table
   and the advertised surface, remount the addons whose constructor
   namespace the pass loaded).

   A protocol definer is pinned :no-reload (reloading it orphans every
   instance built against the old protocol object). State is carried across
   the pass as clj-reload keeps derived by hive-mcp.hot.keep: the namespace
   unloads and reloads normally, its defonce roots and resource-holding defs
   keep their identity. Memory 20260628171812-74607e8c names the failure
   modes this exists for.

   Every effect goes through a port in `default-ports`, resolved through the
   var at call time; a caller may inject its own."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-mcp.hot.keep :as keep]
            [hive-mcp.hot.self :as self]
            [taoensso.timbre :as log]
            [hive-mcp.hot.reseat :as reseat]
            [hive-mcp.hot.registrations :as registrations]
            [malli.core :as m]
            [hive-mcp.hot.restore :as restore])
  (:import [java.io File]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Collect
;; =============================================================================

(def anchor-ns
  "The namespace whose classpath location names core's source root."
  'hive-mcp.server.core)

;; =============================================================================
;; Value schemas
;; =============================================================================

(def NsSym
  [:symbol {:gen/elements '[hive-mcp.server.core hive-mcp.hot.core malli.core no.such.namespace]}])

(def Prefix
  [:string {:gen/elements ["hive-mcp.hot." "hive-mcp.protocols" "no.such.prefix"]}])

(def Classes
  "The three classes of loaded namespaces the interlock and report read."
  [:map
   [:protocol {:optional true} [:maybe [:set :symbol]]]
   [:state {:optional true} [:maybe [:set :symbol]]]
   [:record {:optional true} [:maybe [:set :symbol]]]])

(def Interlock
  [:map {:closed true} [:no-reload [:set :any]]])

(def Roots
  [:sequential [:string {:gen/elements ["/r/src" "/o/src"]}]])

(def FileLike
  "A path string or java.io.File."
  [:or [:string {:gen/elements ["/r/src/hive_mcp/a_b/c.clj" "/o/src/o/b.cljc" "/elsewhere/x.clj"]}]
   [:fn {:error/message "a java.io.File"
         :gen/schema [:enum "/r/src/hive_mcp/x.clj" "/o/src/o/b.clj"] :gen/fmap io/file}
    #(instance? File %)]])

(def ScopePlan
  "The slice of a hive-hot scope-plan this namespace reads."
  [:map
   [:want {:optional true} [:maybe [:sequential FileLike]]]
   [:dragged {:optional true} [:maybe [:sequential FileLike]]]
   [:skipped {:optional true} [:maybe [:sequential FileLike]]]
   [:cascade {:optional true} [:maybe [:sequential [:symbol {:gen/elements '[hive-mcp.a hive-mcp.p hive-mcp.s]}]]]]])

(def PlanReport
  "What `plan-report` answers."
  [:map {:closed true}
   [:roots [:vector :any]]
   [:pending [:vector :string]]
   [:dragged [:vector :string]]
   [:skipped [:vector :string]]
   [:cascade [:vector :string]]
   [:pinned [:vector :string]]
   [:kept-state [:vector :string]]
   [:records-redefined [:vector :string]]
   [:interlock [:map {:closed true} [:no-reload nat-int?]]]
   [:unchanged? :boolean]])

(def PortFn
  [:maybe [:fn {:error/message "an invocable port" :gen/elements [(fn [& _] nil)]} ifn?]])

(def Ports
  "The effects a reload drives. Every port may be absent (nil)."
  [:map-of {:gen/elements [{}]} :keyword PortFn])

(def Refusal
  "What plan and reload! answer when the pass cannot start."
  [:map [:error :keyword] [:message :string]])

(def Opts
  "plan / reload! options; every key optional. Generates the jar-root refusal
   and an empty port map, so a sampled call never reaches hive-hot."
  [:map {:gen/elements [{:roots []} {:ports {} :roots ["/r/src"]}]}
   [:prefix {:optional true} [:maybe :string]]
   [:ports {:optional true} [:maybe Ports]]
   [:roots {:optional true} [:maybe [:sequential :string]]]])

(def ReloadReport
  "What `reload!` answers on a pass that started. Values pass through from the
   reloader and the host ports, so most are open."
  [:map
   [:ok? :boolean]
   [:pass [:enum :scoped :pending :none]]
   [:roots [:sequential :any]]
   [:loaded [:vector :string]]
   [:unloaded [:vector :string]]
   [:failed [:maybe :string]]
   [:skipped [:vector :any]]
   [:dragged [:vector :any]]
   [:unchanged? :boolean]
   [:interlock [:map [:no-reload nat-int?]]]
   [:forced-unload [:vector :string]]
   [:orphans [:vector :string]]
   [:kept-state [:vector :string]]
   [:records-redefined [:vector :string]]])

(defn ns-root
  "Classpath ROOT directory `ns-sym`'s source is loaded from, or nil when the
   namespace resolves to a jar or to nothing."
  [ns-sym]
  (let [rel (str (str/replace (munge (str ns-sym)) "." "/") ".clj")
        url (io/resource rel)]
    (when (and url (= "file" (.getProtocol url)))
      (let [path   (.getPath (io/file (.toURI url)))
            suffix (str File/separator (str/replace rel "/" File/separator))]
        (when (str/ends-with? path suffix)
          (subs path 0 (- (count path) (count suffix))))))))

(m/=> ns-root [:=> [:cat NsSym] [:maybe :string]])

(defn core-roots
  "Directory roots core is loaded from: [root], or [] when core runs from a jar."
  ([] (core-roots anchor-ns))
  ([ns-sym] (if-let [root (ns-root ns-sym)] [root] [])))

(m/=> core-roots
      [:function [:=> [:cat] [:vector :string]] [:=> [:cat NsSym] [:vector :string]]])

(defn defines-record?
  "Does `ns-sym` define a record? `defrecord` interns map->Name."
  [ns-sym]
  (boolean (some #(str/starts-with? (name %) "map->") (keys (ns-publics ns-sym)))))

(m/=> defines-record?
      [:=> [:cat [:symbol {:gen/elements '[hive-mcp.hot.core hive-mcp.hot.reseat clojure.string]}]] :boolean])

(defn- loaded-under
  [prefix]
  (into [] (comp (map ns-name) (filter #(str/starts-with? (str %) prefix))) (all-ns)))

(defn classify
  "The loaded namespaces under `prefix`, in the three classes the interlock
   and the report read: {:protocol #{..} :state #{..} :record #{..}}."
  ([] (classify self/default-prefix))
  ([prefix]
   (let [nses (loaded-under prefix)]
     {:protocol (into #{} (filter self/defines-protocol?) nses)
      :state    (into #{} (filter keep/holds-state?) nses)
      :record   (into #{} (filter defines-record?) nses)})))

(m/=> classify
      [:function
       [:=> [:cat] [:map {:closed true} [:protocol [:set :symbol]] [:state [:set :symbol]] [:record [:set :symbol]]]]
       [:=> [:cat Prefix] [:map {:closed true} [:protocol [:set :symbol]] [:state [:set :symbol]] [:record [:set :symbol]]]]])

;; =============================================================================
;; Promote
;; =============================================================================

(defn interlock
  "hive-hot options a core reload runs under: {:no-reload #{..}}. State is
   not pinned; it is kept (hive-mcp.hot.keep)."
  [{:keys [protocol]}]
  {:no-reload (set protocol)})

(m/=> interlock [:=> [:cat Classes] Interlock])

(defn file->ns
  "Namespace a source file under one of `roots` conventionally defines, or nil."
  [roots f]
  (let [p (.getPath (io/file f))]
    (some (fn [root]
            (let [root (str root)]
              (when (str/starts-with? p (str root File/separator))
                (-> (subs p (inc (count root)))
                    (str/replace #"\.clj[cs]?$" "")
                    (str/replace File/separator ".")
                    (str/replace "_" "-")))))
          roots)))

(m/=> file->ns [:=> [:cat Roots FileLike] [:maybe :string]])

(defn affected
  "The namespaces a pass over `scope-plan` may unload: the cascade minus what
   the interlock pins."
  [{:keys [cascade]} classes]
  (vec (remove (:no-reload (interlock classes)) cascade)))

(m/=> affected [:=> [:cat ScopePlan Classes] [:vector :any]])

(defn plan-report
  "Project a hive-hot scope-plan onto the reload it describes. `ns-of` maps a
   file to the namespace it defines (nil keeps the path)."
  [{:keys [want dragged skipped cascade] :as sp} roots classes ns-of]
  (let [{:keys [no-reload]} (interlock classes)
        cascade (set cascade)
        nses    (fn [files]
                  (into [] (comp (map #(or (ns-of %) (str %))) (distinct)) files))
        names   (fn [s] (mapv str (sort s)))]
    {:roots             (vec roots)
     :pending           (nses want)
     :dragged           (nses dragged)
     :skipped           (nses skipped)
     :cascade           (names cascade)
     :pinned            (names (set/intersection cascade no-reload))
     :kept-state        (names (set/intersection (set (affected sp classes)) (set (:state classes))))
     :records-redefined (names (set/intersection cascade (set (:record classes))))
     :interlock         {:no-reload (count no-reload)}
     :unchanged?        (empty? want)}))

(m/=> plan-report
      [:=> [:cat ScopePlan Roots Classes [:fn {:gen/elements [(constantly nil) (partial file->ns ["/r/src"])]} ifn?]]
       PlanReport])

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- soft [sym] (try (requiring-resolve sym) (catch Throwable _ nil)))

(m/=> soft [:=> [:cat :qualified-symbol]
            [:maybe [:fn {:gen/elements [#'clojure.core/inc]} var?]]])

(defn- jvm-start-ms []
  (try (.getStartTime (java.lang.management.ManagementFactory/getRuntimeMXBean))
       (catch Throwable _ nil)))

(defn default-ports
  "The effects a reload drives, each resolved through its var now.
   :hot/reload-pending! is hive-hot's reload-scoped! too: handed core's roots
   with nothing changed under them, it runs the work clj-reload holds queued
   (:pending? true) and withholds queued work outside the roots.
   :host/remount! is nil here: only the `hot` tool knows the mounted specs.
   :host/reseat! runs the open registry of hive-mcp.hot.reseat: every loaded
   namespace that holds live record instances rebuilds them itself.
   :host/rebind-registrations! re-points every fx / cofx / event registration
   owned by a loaded namespace at the var's fresh value
   (hive-mcp.hot.registrations): the registrars run from init, several behind
   a defonce gate, so no reload re-runs them.

   There is no :host/refresh-tools! port by default: :host/refresh-surface!
   refreshes every registered tool surface (the server context included) and
   the agent registry from ONE table build, so a reload builds it once. A
   caller may still inject :host/refresh-tools!; `reload!` then runs it."
  []
  {:hot/ensure-init!      (soft 'hive-hot.core/ensure-init!)
   :hot/status            (soft 'hive-hot.core/status)
   :hot/scope-plan        (soft 'hive-hot.core/scope-plan)
   :hot/repair-preview    keep/repair-preview
   :hot/prepare-pass!     keep/prepare-pass!
   :hot/reload-scoped!    (soft 'hive-hot.core/reload-scoped!)
   :hot/reload-pending!   (soft 'hive-hot.core/reload-scoped!)
   :host/refresh-surface! (when-let [refresh (soft 'hive-mcp.extensions.reactive/refresh-surface!)]
                            (fn [] (refresh nil)))
   :host/remount!         nil
   :host/reseat!          (reseat/via-var `reseat/reseat!)
   :host/rebind-registrations! (reseat/via-var `registrations/rebind-stale!)
   :host/restore!         (reseat/via-var `restore/restore!)})

(m/=> default-ports [:=> [:cat] Ports])

(defn- prepare!
  "Extend hive-hot with core's roots and the interlock. Returns
   {:roots :classes :interlock :hot-init} or {:error kw :message str}."
  [{:keys [prefix ports roots]}]
  (let [classes (classify prefix)
        lock    (interlock classes)]
    (cond
      (empty? roots)
      {:error :restart-required
       :message "hive-mcp core is loaded from a jar; its bytes cannot change without a restart"}

      (nil? (:hot/ensure-init! ports))
      {:error :hive-hot-absent :message "hive-hot is not on the classpath"}

      :else
      (let [opts (cond-> (assoc lock :dirs (vec roots))
                   (jvm-start-ms) (assoc :since (jvm-start-ms)))
            res  (r/try-effect ((:hot/ensure-init! ports) opts))]
        (if (r/err? res)
          {:error :hot-init-failed :message (:message res)}
          {:roots (vec roots) :classes classes :interlock lock :hot-init (:ok res)})))))

(defn- options
  [{:keys [prefix ports roots] :as opts}]
  (assoc opts
         :prefix (or prefix self/default-prefix)
         :ports  (or ports (default-ports))
         :roots  (or roots (core-roots))))

(defn- repair!
  "Run one host port, folding a throw into the report."
  [ports k & args]
  (when-let [f (get ports k)]
    (let [res (r/try-effect (apply f args))]
      (if (r/err? res) {:error (:message res)} (:ok res)))))

(defn plan
  "What a core reload WOULD do: the changes under core's root, and the repairs
   the image needs regardless of any change. Effect-free apart from extending
   hive-hot with core's root and the interlock."
  ([] (plan {}))
  ([opts]
   (let [{:keys [ports prefix] :as opts} (options opts)
         {:keys [roots classes error] :as prep} (prepare! opts)]
     (if error
       (select-keys prep [:error :message])
       (let [dirs (mapv str (:dirs ((:hot/status ports))))
             sp   ((:hot/scope-plan ports) roots)]
         (assoc (plan-report sp roots classes (partial file->ns dirs))
                :repair (repair! ports :hot/repair-preview prefix)))))))

(m/=> plan
      [:function
       [:=> [:cat] [:or Refusal [:map [:repair :any]]]]
       [:=> [:cat Opts]
        [:or Refusal [:map [:repair :any]]]]])

(defn tools-refreshed
  "What the report's :tools-refreshed says. PORTS with a :host/refresh-tools!
   port answer what it returned (TOOLS); otherwise the table refresh is the
   :server-tools leg of the surface refresh (SURFACE). Pure."
  [ports tools surface]
  (if (contains? ports :host/refresh-tools!)
    tools
    (when (map? surface) (:server-tools surface))))

(m/=> tools-refreshed [:=> [:cat Ports :any :any] :any])

(defn stale-registrations
  "What the report's :stale-registrations says. hive-hot scans the registries
   at the end of its pass (RES), BEFORE the host repairs run; once
   :host/rebind-registrations! has run, its rescan (REBIND :remaining) is the
   truth about what is still stale. A port that failed or is absent leaves
   hive-hot's answer standing. Pure."
  [res rebind]
  (if (and (map? rebind) (contains? rebind :remaining))
    (not-empty (vec (:remaining rebind)))
    (:stale-registrations res)))

(m/=> stale-registrations
      [:=> [:cat [:map [:stale-registrations {:optional true} :any]]
            [:maybe [:or [:map [:remaining {:optional true} [:maybe [:sequential :any]]]] :string]]]
       :any])

(defn reload!
  "Reload the changes under core's roots, plus whatever repair the image
   needs, and repair what a namespace reload leaves behind. Never throws;
   answers a report:
     :ok? :pass :roots :loaded :unloaded :failed :error :ms :skipped :dragged
     :unchanged? :multi-file :stale-registrations :rebound-registrations
     :interlock :kept-vars :forced-unload :orphans :dead-links :kept-state
     :records-redefined :remount :reseated :tools-refreshed :surface :hive-hot
     :pinned-refreshed :restored

   The repairs run in order: remount the addons, re-seat the live record
   instances of every loaded namespace that registered a re-seater
   (hive-mcp.hot.reseat), re-point every fx/cofx/event registration owned by
   a loaded namespace at its var's fresh value (hive-mcp.hot.registrations),
   then refresh the surface (tool table included), so the table is rebuilt
   over re-seated holders, once. :stale-registrations is what is still stale
   AFTER the rebind, :rebound-registrations what the rebind repaired.

   :pinned-refreshed is hive-hot's report of the pinned namespaces (protocol
   definers) refreshed in place. On a FAILED pass, :restored is
   hive-mcp.hot.restore's report: the namespaces the pass unloaded and left
   absent, required again, so the server's own namespaces keep answering.

   :pass is :scoped when a change under the roots drove hive-hot, :pending
   when nothing changed but the image had repairs queued, :none otherwise."
  ([] (reload! {}))
  ([opts]
   (let [{:keys [ports prefix] :as opts} (options opts)
         {:keys [roots classes interlock hot-init error] :as prep} (prepare! opts)]
     (if error
       (assoc (select-keys prep [:error :message]) :ok? false)
       (let [sp       ((:hot/scope-plan ports) roots)
             pass     (repair! ports :hot/prepare-pass! prefix (affected sp classes))
             changed? (seq (:want sp))
             queued?  (or (seq (:forced pass)) (seq (:orphans pass)))
             kind     (cond changed? :scoped queued? :pending :else :none)
             res      (let [r (case kind
                                :scoped  ((:hot/reload-scoped! ports) roots)
                                :pending ((:hot/reload-pending! ports) roots)
                                :none    {:success true :loaded [] :unloaded [] :unchanged? true})]
                        (if (map? r) r {:success false :error (str "reloader answered " (pr-str r))}))
             ok?      (boolean (:success res))
             loaded   (mapv str (:loaded res))
             loaded*  (set (map symbol loaded))
             names    (fn [s] (mapv str (sort (set/intersection loaded* (set s)))))
             repair?  (and ok? (seq loaded))
             remount  (when repair? (repair! ports :host/remount! loaded))
             reseated (when repair? (repair! ports :host/reseat! loaded))
             rebound  (when repair? (repair! ports :host/rebind-registrations! loaded))
             tools    (when repair? (repair! ports :host/refresh-tools!))
             surface  (when repair? (repair! ports :host/refresh-surface!))
             restored (when-not ok? (repair! ports :host/restore! (:unloaded res)))]
         (log/info "core hot-reload" {:ok? ok? :pass kind :loaded (count loaded)
                                      :failed (:failed res) :ms (:ms res)})
         {:ok?                   ok?
          :pass                  kind
          :roots                 roots
          :loaded                loaded
          :unloaded              (mapv str (:unloaded res))
          :failed                (some-> (:failed res) str)
          :error                 (:error res)
          :ms                    (:ms res)
          :skipped               (vec (:skipped res))
          :dragged               (vec (:dragged res))
          :unchanged?            (boolean (:unchanged? res))
          :multi-file            (:multi-file res)
          :pinned-refreshed      (:pinned-refreshed res)
          :restored              restored
          :stale-registrations   (stale-registrations res rebound)
          :rebound-registrations (when (map? rebound) (or (:rebound rebound) (:error rebound)))
          :interlock             {:no-reload (count (:no-reload interlock))}
          :kept-vars             (:kept pass)
          :forced-unload         (mapv str (:forced pass))
          :orphans               (mapv str (:orphans pass))
          :dead-links            (:dead-links pass)
          :kept-state            (names (:state classes))
          :records-redefined     (names (:record classes))
          :remount               remount
          :reseated              reseated
          :tools-refreshed       (tools-refreshed ports tools surface)
          :surface               surface
          :hive-hot              hot-init})))))

(m/=> reload!
      [:function
       [:=> [:cat] [:or [:map [:error :keyword] [:message :string] [:ok? [:= false]]] ReloadReport]]
       [:=> [:cat Opts]
        [:or [:map [:error :keyword] [:message :string] [:ok? [:= false]]] ReloadReport]]])
