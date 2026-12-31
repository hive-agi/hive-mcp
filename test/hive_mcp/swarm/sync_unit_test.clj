(ns hive-mcp.swarm.sync-unit-test
  "Facets for hive-mcp.swarm.sync on the unit classpath.

     trifecta  classify-row from its contract, over rows and evidence drawn
               from small id / pid / mode alphabets so every arm (live id,
               live pid, Emacs-tracked membership, unknown Emacs, zombie) is
               reached; the oracle restates the docstring's rule
     golden    full-sync-from-bootstrap! with every port injected (a reified
               bootstrap, a probe fn, recording reset!/register! ports), and
               missing-from-emacs? over named cases
     property  set/get of the injected hooks registry round-trips

   The event handlers and start-sync! need the swarm store (hive-datascript)
   and run in test-swarm/hive_mcp/swarm/sync_test.clj."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.agent.grant :as grant]
            [hive-mcp.channel.lineage :as lineage]
            [hive-mcp.hooks.core :as hooks]
            [hive-mcp.spi.emacs :as daemon-store]
            [hive-mcp.swarm.sync :as sync]
            [hive-schemas.test :as hst]
            [hive-spi.swarm.bootstrap :as bootstrap]
            [hive-test.golden :refer [deftest-golden]]
            [hive-spi.swarm.protocol :as proto]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each
  (fn [f]
    (let [before (sync/get-hooks-registry)]
      (try
        (with-redefs [lineage/spawn-journal (atom [])] (f))
        (finally (sync/set-hooks-registry! before))))))

(def ^:private Row
  [:map
   [:slave-id [:enum "s1" "s2" "s3"]]
   [:status {:optional true} [:enum :working :idle]]
   [:spawn-mode {:optional true} [:maybe [:enum :vterm :headless]]]
   [:process-pid {:optional true} [:maybe [:enum 41 42]]]])

(def ^:private Evidence
  [:map
   [:emacs [:or [:map [:state [:= :unknown]]]
            [:map [:state [:= :known]] [:ids [:set {:gen/max 3} [:enum "s1" "s2" "s3"]]]]]]
   [:live-pids [:set {:gen/max 2} [:enum 41 42]]]
   [:live-ids [:set {:gen/max 2} [:enum "s1" "s2" "s3"]]]
   [:terminal-modes [:set {:gen/max 1} [:enum :vterm]]]])

(defn- expected
  "The docstring's rule, restated: live backing verifies; Emacs membership
   verifies only terminal or mode-less rows; an unknown Emacs leaves those
   unverified; everything else is a zombie."
  [row {:keys [emacs live-pids live-ids terminal-modes]}]
  (let [tracked? (or (nil? (:spawn-mode row)) (contains? terminal-modes (:spawn-mode row)))]
    (cond
      (contains? live-ids (:slave-id row))                       (assoc row :liveness :verified)
      (and (:process-pid row) (live-pids (:process-pid row)))   (assoc row :liveness :verified)
      (and tracked? (contains? (:ids emacs) (:slave-id row)))    (assoc row :liveness :verified)
      (and tracked? (= :unknown (:state emacs)))                 (assoc row :liveness :unverified)
      :else                                                      (assoc row :status :zombie :alive? false))))

(defn- verdict [out] (or (:liveness out) :zombie))

(hst/deftrifecta-from-schema classify-row-follows-the-liveness-rule
  hive-mcp.swarm.sync/classify-row
  {:in  [:cat Row Evidence]
   :out [:or [:map [:liveness [:enum :verified :unverified]]]
         [:map [:status [:= :zombie]] [:alive? [:= false]]]]
   :rel (fn [[row ev] out] (= (expected row ev) out))
   :classify (fn [_ out] (verdict out))
   :classify-domain #{:verified :unverified :zombie}
   :num-tests 300
   :golden-path "test/golden/hive-mcp/swarm/sync-classify-row.edn"})

(defn- source-of
  "A reified ISwarmBootstrap port answering ROWS (or throwing when ROWS is :throws)."
  [rows]
  (reify bootstrap/ISwarmBootstrap
    (-load-slaves [_] (if (= :throws rows) (throw (ex-info "store down" {})) rows))
    (-snapshot-slave! [this _ _] this)
    (-forget-slave! [this _] this)
    (-close! [_] nil)))

(defn- run-full-sync
  "full-sync-from-bootstrap! over injected ports; what each port saw."
  [rows evidence]
  (let [calls (atom [])
        ret   (sync/full-sync-from-bootstrap!
               (source-of rows)
               (fn [rs] (swap! calls conj [:probe (mapv :slave-id rs)]) evidence)
               {:reset!    #(swap! calls conj [:reset])
                :register! #(swap! calls conj [:register (select-keys % [:slave-id :status :liveness :alive?])])})]
    {:returned ret :calls @calls}))

(deftest-golden full-sync-golden
  "test/golden/hive-mcp/swarm/sync-full-sync.edn"
  {:mixed (run-full-sync [{:slave-id "live" :status :working :process-pid 7}
                          {:slave-id "emacs" :status :idle :spawn-mode :vterm}
                          {:slave-id "dead" :status :working :spawn-mode :headless}]
                         {:emacs {:state :known :ids #{"emacs" "dead"}} :live-pids #{7}
                          :live-ids #{} :terminal-modes #{:vterm}})
   :unknown-emacs (run-full-sync [{:slave-id "vt" :status :working :spawn-mode :vterm}]
                                 {:emacs {:state :unknown} :live-pids #{} :live-ids #{}
                                  :terminal-modes #{:vterm}})
   :empty (run-full-sync [] {:emacs {:state :known :ids #{}} :live-pids #{} :live-ids #{}
                             :terminal-modes #{}})
   :load-throws (run-full-sync :throws {:emacs {:state :known :ids #{}} :live-pids #{}
                                        :live-ids #{} :terminal-modes #{}})
   :missing-from-emacs [(sync/missing-from-emacs? "a" #{"a"})
                        (sync/missing-from-emacs? "b" #{"a"})
                        (sync/missing-from-emacs? "a" nil)]})

(deftest hooks-registry-round-trips-test
  (let [r (hooks/create-registry)]
    (is (nil? (sync/set-hooks-registry! r)))
    (is (identical? r (sync/get-hooks-registry)))
    (sync/set-hooks-registry! nil)
    (is (nil? (sync/get-hooks-registry)))))

(defn- recording-registry
  "An ISwarmRegistry stub: PARENTS are the ids it already holds a row for;
   add-slave!/update-slave! calls are recorded into CALLS."
  [calls parents]
  (reify proto/ISwarmRegistry
    (add-slave! [_ id opts] (swap! calls conj [:add id opts]) {})
    (get-slave [_ id] (when (contains? parents id) {:slave/id id}))
    (update-slave! [_ id updates] (swap! calls conj [:update id updates]) {})))

(defn- restore-through-registry
  "full-sync-from-bootstrap! with the production register port over a stub
   registry and a fixed clock; the recorded registry writes."
  [rows parents now]
  (let [calls (atom [])
        slot @#'sync/swarm-registry-atom
        before @slot]
    (sync/set-swarm-registry! (recording-registry calls parents))
    (try
      (sync/full-sync-from-bootstrap!
       (source-of rows)
       (constantly {:emacs {:state :known :ids #{}} :live-pids #{} :live-ids #{}
                    :terminal-modes #{}})
       {:reset! (constantly nil)
        :register! @#'sync/register-slave-from-status!
        :now (constantly now)})
      @calls
      (finally (reset! slot before)))))

(deftest restored-rows-carry-the-host-restart-facts-test
  (let [now      #inst "2026-10-22T12:00:00Z"
        snap     #inst "2026-10-22T11:59:00Z"
        writes   (restore-through-registry
                  [{:slave-id "orphan" :status :working :spawn-mode :headless
                    :project-id "p" :cwd "/w" :parent-id "coord-1" :snapshot-at snap}
                   {:slave-id "stray" :status "idle" :spawn-mode :headless
                    :project-id "p" :parent-id "gone"}]
                  #{"coord-1"} now)
        updates  (into {} (keep (fn [[op id u]] (when (= :update op) [id u]))) writes)
        restore-keys [:slave/restored-at :slave/restored-status :slave/last-event-at
                      :slave/parent-id :slave/parent]]
    (is (= {:slave/restored-at now :slave/restored-status :working
            :slave/last-event-at snap :slave/parent-id "coord-1" :slave/parent "coord-1"}
           (select-keys (get updates "orphan") restore-keys))
        "the status before retirement, the last snapshot (not the restore time) and the parent survive")
    (is (= :zombie (some (fn [[op id o]] (when (and (= :add op) (= "orphan" id)) (:status o))) writes))
        "the row is still retired")
    (is (= {:slave/restored-at now :slave/restored-status :idle :slave/parent-id "gone"}
           (select-keys (get updates "stray") restore-keys))
        "an absent parent is kept as an id, never as a dangling lookup ref")))

(defn- journaled
  "The journal's [parent known-time?] of agent ID, nil when it holds none."
  [id]
  (some #(when (= id (:id %)) [(:parent %) (pos? (:at %))]) (lineage/spawns [])))

(deftest a-ling-this-server-did-not-spawn-is-journaled-too-test
  (testing "restored from the snapshot, a child before its parent"
    (restore-through-registry
     [{:slave-id "journal-child" :status :idle :spawn-mode :headless :project-id "p"
       :parent-id "journal-ling"}
      {:slave-id "journal-ling" :status :idle :spawn-mode :headless :project-id "p"
       :parent-id "coordinator:journal"}
      {:slave-id "journal-orphan" :status :idle :spawn-mode :headless :project-id "p"}]
     #{} #inst "2026-10-22T12:00:00Z")
    (is (= ["journal-ling" false] (journaled "journal-child")))
    (is (= ["coordinator:journal" false] (journaled "journal-ling")))
    (is (nil? (journaled "journal-orphan")))
    (is (= #{"coordinator:journal" "journal-ling" "journal-child"}
           (:lineage (lineage/descent "coordinator:journal" (lineage/spawns []))))))
  (testing "announced by the editor"
    (let [slot   @#'sync/swarm-registry-atom
          before @slot]
      (sync/set-swarm-registry! (recording-registry (atom []) #{"journal-known"}))
      (try
        (with-redefs [grant/registry-get-slave (constantly nil)
                      daemon-store/ensure-default-daemon! (constantly nil)
                      daemon-store/select-daemon-for-ling (constantly {:daemon-id "d"})
                      daemon-store/bind-ling! (constantly nil)]
          (doseq [id ["journal-emacs" "journal-known"]]
            (#'sync/handle-slave-spawned {:slave-id id :parent-id "coordinator:journal"})))
        (finally (reset! slot before))))
    (is (= ["coordinator:journal" true] (journaled "journal-emacs")))
    (is (= ["coordinator:journal" false] (journaled "journal-known"))
        "a row that is already there may have come without its parent: the event names it")))

(defn- announce!
  "Hand EVENT to the handler of the editor's slave-spawned event. ROWS, id -> row,
   is what the registry holds. Answers the registry writes."
  [rows event]
  (let [calls  (atom [])
        slot   @#'sync/swarm-registry-atom
        before @slot]
    (sync/set-swarm-registry!
     (reify proto/ISwarmRegistry
       (add-slave! [_ id opts] (swap! calls conj [:add id opts]) {})
       (get-slave [_ id] (get rows id))
       (update-slave! [_ id updates] (swap! calls conj [:update id updates]) {})))
    (try
      (with-redefs [grant/registry-get-slave (constantly nil)
                    daemon-store/ensure-default-daemon! (constantly nil)
                    daemon-store/select-daemon-for-ling (constantly {:daemon-id "d"})
                    daemon-store/bind-ling! (constantly nil)]
        (#'sync/handle-slave-spawned event))
      @calls
      (finally (reset! slot before)))))

(deftest an-announced-ling-is-journaled-below-the-parent-it-has-test
  (testing "a row that is there and names its parent wins over the event"
    (lineage/remember-spawn! "live" "coordinator:A")
    (announce! {"live" {:slave/id "live" :slave/parent {:slave/id "coordinator:A"}}}
               {:slave-id "live" :parent-id "coordinator:B"})
    (is (= ["coordinator:A" true] (journaled "live"))))
  (testing "an event without a parent, for a ling that is registered, ends nothing"
    (announce! {"live" {:slave/id "live"}} {:slave-id "live"})
    (is (= #{"coordinator:A" "live"} (:lineage (lineage/descent "coordinator:A" (lineage/spawns []))))))
  (testing "a parent without a row is never written as a lookup ref, which the store refuses"
    (let [writes (announce! {"coordinator:A" {:slave/id "coordinator:A"}}
                            {:slave-id "orphan" :parent-id "coordinator:gone"})
          below  (announce! {"coordinator:A" {:slave/id "coordinator:A"}}
                            {:slave-id "child" :parent-id "coordinator:A"})
          added  (fn [writes] (some (fn [[op _ opts]] (when (= :add op) (:parent opts))) writes))]
      (is (nil? (added writes)))
      (is (some #{[:update "orphan" {:slave/parent-id "coordinator:gone"}]} writes))
      (is (= "coordinator:A" (added below)))
      (is (= [["coordinator:gone" true] ["coordinator:A" true]] (map journaled ["orphan" "child"]))))))
