(ns hive-mcp.crystal.wrap-caller-scope-test
  "Kanban 20261002152638-34671747 (WRAP-SCOPE), measured 2026-10-02 from a
   ClojureWasm coordinator whose whoami answered coordinator:2914886.

   Defect 1: `workflow wrap` with no agent_id answered agent-id `coordinator`
   and crystallized as the bare shared role, because the wrap path resolved
   the caller with (or agent_id current-agent-id env \"coordinator\") and never
   read the transport's caller id, which is what whoami reads.

   Defect 2: the synthesis written under scope:project:ClojureWasm described
   other projects' work. The harvest read every author's hivemind shouts, the
   process-wide recall buffer and every unscoped created id, so whoever wrapped
   summarized the whole box.

   Every test here enters at a handler boundary with a request context for
   coordinator:AAA in project A while coordinator:BBB records activity in
   project B."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.data.json :as json]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.channel.piggyback :as piggyback]
            [hive-mcp.crystal.core :as crystal-core]
            [hive-mcp.crystal.hooks :as hooks]
            [hive-mcp.knowledge-graph.edges :as kg-edges]
            [hive-mcp.crystal.recall :as recall]
            [hive-mcp.crystal.synthesis :as synthesis]
            [hive-mcp.crystal.harvest.collect :as collect]
            [hive-mcp.crystal.harvest.ledger :as ledger]
            [hive-mcp.crystal.wrap-scope :as wrap-scope]
            [hive-mcp.swarm.datascript :as ds]
            [hive-mcp.tools.consolidated.session :as session]
            [hive-mcp.tools.crystal :as crystal]
            [hive-mcp.tools.memory.scope :as scope]
            [clojure.string :as str]
            [hive-mcp.swarm.datascript.lings :as lings]
            [hive-mcp.swarm.delegate :as delegate]
            [hive-mcp.channel.lineage :as lineage]
            [hive-mcp.presence.hooks :as presence-hooks]
            [hive-mcp.tools.consolidated.workflow :as workflow]
            [hive-mcp.tools.session-complete :as session-complete]
            [hive-mcp.vectordb.facade :as facade]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private dir-a (str (System/getProperty "java.io.tmpdir") "/wrap-scope-proj-a"))
(def ^:private dir-b (str (System/getProperty "java.io.tmpdir") "/wrap-scope-proj-b"))

(defn- project-of [d]
  (cond (= d dir-a) "proj-a"
        (= d dir-b) "proj-b"
        :else "global"))

(defn- reset-buffers! []
  (piggyback/clear-backbone-buffer!)
  (recall/flush-recall-buffer!)
  (recall/flush-created-ids!))

(use-fixtures :each
  (fn [t]
    (.mkdirs (java.io.File. ^String dir-a))
    (.mkdirs (java.io.File. ^String dir-b))
    (reset-buffers!)
    (try
      (with-redefs [lineage/spawn-journal (atom [])
                    ledger/counted (atom {})]
        (t))
      (finally (reset-buffers!)))))

(defn- as-caller
  "Run f inside the request context a transport-stamped call would bind."
  [caller-id directory f]
  (ctx/with-request-context {:agent-id nil
                             :caller-id caller-id
                             :project-id (project-of directory)
                             :directory directory}
    (f)))

(defn- shout! [agent-id project-id msg]
  (piggyback/buffer-backbone-event! {:agent-id agent-id
                                     :event-type :completed
                                     :message msg
                                     :timestamp (System/currentTimeMillis)
                                     :project-id project-id}))

(defn- parse [r] (json/read-str (:text r) :key-fn keyword))

;; =============================================================================
;; Defect 1: identity
;; =============================================================================

(deftest wrap-resolves-the-caller-the-way-whoami-does
  (with-redefs [scope/get-current-project-id (fn ([] "global") ([d] (project-of d)))]
    (testing "whoami answers the caller id: the reference the wrap must match"
      (is (= "coordinator:AAA"
             (:agent-id (parse (as-caller "coordinator:AAA" dir-a
                                          #(session/handle-whoami {:directory dir-a})))))))

    (testing "session wrap with no agent_id reports and crystallizes as the caller"
      (let [seen (promise)]
        (with-redefs [crystal/handle-wrap-crystallize
                      (fn [params] (deliver seen params) {:type "text" :text "{}"})]
          (let [r (parse (as-caller "coordinator:AAA" dir-a
                                    #(session/handle-wrap {:directory dir-a})))]
            (is (= "coordinator:AAA" (:agent-id r))
                "the response must name the session, not the shared role")
            (is (= "coordinator:AAA" (:agent_id (deref seen 2000 nil)))
                "the background crystallization must receive the resolved id")))))

    (testing "the bare coordinator role passed explicitly resolves to the caller"
      (let [seen (promise)]
        (with-redefs [crystal/handle-wrap-crystallize
                      (fn [params] (deliver seen params) {:type "text" :text "{}"})]
          (let [r (parse (as-caller "coordinator:AAA" dir-a
                                    #(session/handle-wrap {:directory dir-a
                                                           :agent_id "coordinator"})))]
            (is (= "coordinator:AAA" (:agent-id r)))
            (is (= "coordinator:AAA" (:agent_id (deref seen 2000 nil))))))))

    (testing "a specific agent id still wins"
      (let [done (promise)] (with-redefs [crystal/handle-wrap-crystallize (fn [p] (deliver done p) {:type "text", :text "{}"})] (is (= "ling-7"
               (:agent-id (parse (as-caller "coordinator:AAA" dir-a
                                            #(session/handle-wrap {:directory dir-a
                                                                   :agent_id "ling-7"})))))) (is (= "ling-7" (:agent_id (deref done 2000 nil))) "joined here so the background wrap cannot outlive this redef"))))

    (testing "handle-wrap-crystallize (session complete, :wrap-crystallize effect) harvests as the caller"
      (let [seen (atom nil)]
        (with-redefs [collect/harvest-all (fn [opts] (reset! seen opts) {:summary {}})]
          (as-caller "coordinator:AAA" dir-a
                     #(crystal/handle-wrap-crystallize {:directory dir-a}))
          (is (= "coordinator:AAA" (:agent-id @seen)))
          (as-caller "coordinator:AAA" dir-a
                     #(crystal/handle-wrap-crystallize {:directory dir-a
                                                        :agent_id "coordinator"}))
          (is (= "coordinator:AAA" (:agent-id @seen))))))))

;; =============================================================================
;; Defect 2: scope
;; =============================================================================

(defn- record-two-sessions!
  "coordinator:AAA works in project A with one ling; coordinator:BBB works in
   project B and also shouts into global and into A. Recorded through the real
   buffers, the way live requests record them."
  []
  (shout! "coordinator:AAA" "proj-a" "A: round-6 cljw work")
  (shout! "ling-a1" "proj-a" "A's ling: zig build green")
  (shout! "coordinator:BBB" "proj-b" "B: Ed25519 spawn identity")
  (shout! "coordinator:BBB" "global" "B: branding rollout")
  (shout! "coordinator:BBB" "proj-a" "B wandered into A")
  (as-caller "coordinator:AAA" dir-a
             #(hooks/on-memory-accessed {:entry-ids ["mem-read-by-a"] :source "query"}))
  (as-caller "coordinator:BBB" dir-b
             #(hooks/on-memory-accessed {:entry-ids ["mem-read-by-b"] :source "query"}))
  (as-caller "coordinator:BBB" dir-b
             #(recall/register-created-id! "mem-made-by-b" "proj-b" "note"))
  (as-caller "coordinator:BBB" dir-a
             #(recall/register-created-id! "mem-made-by-b-in-a" "proj-a" "decision"))
  (recall/register-created-id! "mem-unscoped" nil "note"))

(def ^:private slaves
  [{:slave/id "ling-a1" :slave/parent-id "coordinator:AAA"}
   {:slave/id "ling-b1" :slave/parent-id "coordinator:BBB"}])

(deftest wrap-harvest-holds-only-the-callers-project-and-lineage
  (let [captured (atom nil)]
    (with-redefs [scope/get-current-project-id (fn ([] "global") ([d] (project-of d)))
                  ds/get-all-slaves (fn [& _] slaves)
                  synthesis/synthesize (fn [h] (reset! captured h) {:summary-id "sum-1"})]
      (record-two-sessions!)
      (as-caller "coordinator:AAA" dir-a
                 #(recall/register-created-id! "mem-made-by-a" "proj-a" "note"))
      ;; A wrap leaves what is written in the millisecond it begins for the next.
      (Thread/sleep 2)
      (let [r (parse (as-caller "coordinator:AAA" dir-a
                                #(crystal/handle-wrap-crystallize {:directory dir-a})))
            h @captured
            authors (set (map :a (:hivemind-messages h)))]
        (is (= "sum-1" (:summary-id r)))
        (testing "hivemind: the caller and its own lings only"
          (is (= #{"coordinator:AAA" "ling-a1"} authors))
          (is (not-any? #(re-find #"Ed25519|branding|wandered" (str (:m %)))
                        (:hivemind-messages h))))
        (testing "memory reads: only those made in the caller's project by its lineage"
          (is (= #{"mem-read-by-a"} (set (keys (:recalls h)))))
          (is (= ["mem-read-by-a"] (vec (:memory-ids-accessed h)))))
        (testing "memory writes: only those the caller's lineage made in the caller's project"
          (is (= #{"mem-made-by-a"} (set (map :id (:memory-ids-created h))))))
        (testing "the harvest names its scope for the synthesizer's own filter"
          (is (= "proj-a" (:project-id h)))
          (is (= #{"coordinator:AAA" "ling-a1"} (set (:coordination-agent-ids h)))))))))

(def ^:private edges-in-a
  "KG edges written in project A during the session, oldest first: the
   neighbour's first, so a cap applied before the authors are known would hide
   the caller's own."
  (concat (for [i (range 250)]
            {:kg-edge/id (str "b-" i) :kg-edge/relation :refines :kg-edge/created-by "agent:coordinator:BBB"})
          [{:kg-edge/id "a-1" :kg-edge/relation :refines :kg-edge/created-by "agent:coordinator:AAA"}
           {:kg-edge/id "a-ling" :kg-edge/relation :implements :kg-edge/created-by "agent:ling-a1"}
           {:kg-edge/id "a-plan" :kg-edge/relation :depends-on :kg-edge/created-by "plan_to_kanban:coordinator:AAA"}
           {:kg-edge/id "system" :kg-edge/relation :refines :kg-edge/created-by "wrap-chain"}
           {:kg-edge/id "nobody" :kg-edge/relation :refines}]))

(defn- wrap!
  "Wrap project A as `caller-id`: {:harvest what its synthesis read, nil when it
   read nothing, :answer the MCP response}. ROWS answers the registry's rows,
   EDGES are the KG edges of project A, NOTES its notes, AGENT-ID is the
   agent_id the call names, when it names one, and SYNTHESIZE answers for the
   store. HANDLER is the wrap entry point, crystallize unless given."
  [caller-id {:keys [rows edges notes agent-id synthesize handler]
              :or   {rows       (constantly slaves)
                     edges      edges-in-a
                     synthesize (constantly {:summary-id "sum-1"})
                     handler    #'crystal/handle-wrap-crystallize}}]
  ;; A wrap leaves what is written in the millisecond it begins for the next.
  (Thread/sleep 2)
  (let [captured (atom nil)
        answer   (with-redefs [scope/get-current-project-id (fn ([] "global") ([d] (project-of d)))
                               ds/get-all-slaves (fn [& _] (rows))
                               crystal-core/get-session-start (constantly (java.time.Instant/parse "2026-12-23T09:00:00Z"))
                               kg-edges/get-edges-since (fn [_since & {:keys [limit]}] (take limit edges))
                               facade/query-entries (fn [& {:keys [tags]}] (if tags [] (vec notes)))
                               synthesis/synthesize (fn [h] (reset! captured h) (synthesize h))]
                   (as-caller caller-id dir-a
                              #(handler (cond-> {:directory dir-a}
                                          agent-id (assoc :agent_id agent-id)))))]
    {:harvest @captured :answer answer}))

(defn- wrap-as!
  "The harvest the synthesis of `wrap!` read."
  ([caller-id] (wrap-as! caller-id {}))
  ([caller-id opts] (:harvest (wrap! caller-id opts))))

(deftest two-sessions-of-one-project-each-wrap-their-own
  (record-two-sessions!)
  (as-caller "coordinator:AAA" dir-a
             #(recall/register-created-id! "mem-made-by-a" "proj-a" "note"))
  (let [a (wrap-as! "coordinator:AAA")
        b (wrap-as! "coordinator:BBB")]
    (testing "memories: the first wrap neither names nor swallows the neighbour's"
      (is (= ["mem-made-by-a"] (mapv :id (:memory-ids-created a))))
      (is (= {"note" 1} (get-in a [:summary :created-by-type])))
      (is (= ["mem-made-by-b-in-a"] (mapv :id (:memory-ids-created b)))
          "still there when its own session wraps later"))
    (testing "KG edges: by author, however many the neighbour wrote before"
      (is (= ["a-1" "a-ling" "a-plan"] (mapv :kg-edge/id (get-in a [:kg-edges-created :edges]))))
      (is (= {:refines 1 :implements 1 :depends-on 1} (get-in a [:kg-edges-created :by-relation])))
      (is (= 200 (get-in b [:kg-edges-created :count])) "the cap still holds")
      (is (every? #(= "agent:coordinator:BBB" (:kg-edge/created-by %))
                  (get-in b [:kg-edges-created :edges]))))))

(deftest a-ling-that-went-quiet-still-belongs-to-its-coordinator
  (let [asked (atom nil)]
    (with-redefs [ds/get-all-slaves (fn [& {:keys [include-stale?]}]
                                      (reset! asked include-stale?)
                                      (if include-stale? slaves []))]
      (is (= #{"coordinator:AAA" "ling-a1"}
             (:lineage (wrap-scope/caller-scope "coordinator:AAA" "coordinator:AAA"))))
      (is (true? @asked)))))

(defn- with-registry
  "Call F with a fn answering the rows of a stand-in for the registry addon.
   Lings are added and removed through the real `lings` shim. As in the addon,
   a row names its parent by id under :slave/parent, and removing a row cuts
   that link in the rows below it."
  [f]
  (let [rows  (atom {})
        cut   (fn [id row] (cond-> row (= id (:slave/parent row)) (dissoc :slave/parent)))
        store {'add-slave!    (fn [id {:keys [parent]}]
                                (swap! rows assoc id (cond-> {:slave/id id}
                                                       parent (assoc :slave/parent parent))))
               'remove-slave! (fn [id]
                                (swap! rows #(update-vals (dissoc % id) (partial cut id))))}]
    (with-redefs [delegate/ensure-adapters! (constantly nil)
                  delegate/resolve-var (fn [_ sym] (get store sym))]
      (f #(vec (vals @rows))))))

(defn- writes!
  "AGENT writes the memory `mem-<label>` in project A; answers the KG edge
   `edge-<label>` it writes beside it."
  [agent label]
  (recall/register-created-id! (str "mem-" label) "proj-a" "note" agent)
  {:kg-edge/id (str "edge-" label)
   :kg-edge/relation :refines
   :kg-edge/created-by (str "agent:" agent)
   :kg-edge/created-at (java.util.Date.)})

(defn- wrapped
  "The labels of the memories and of the KG edges in HARVEST."
  [harvest]
  {:mem  (mapv #(subs (:id %) (count "mem-")) (:memory-ids-created harvest))
   :edge (mapv #(subs (:kg-edge/id %) (count "edge-")) (get-in harvest [:kg-edges-created :edges]))})

(deftest a-killed-ling-still-belongs-to-the-session-that-spawned-it
  (with-registry
    (fn [rows]
      (lings/add-slave! "killed" {:parent "coordinator:AAA"})
      (lings/add-slave! "below" {:parent "killed"})
      (lings/add-slave! "deep" {:parent "below"})
      (lings/add-slave! "neighbour" {:parent "coordinator:BBB"})
      (let [before [(writes! "killed" "by-killed") (writes! "deep" "by-deep")]
            _      (run! lings/remove-slave! ["killed" "deep"])
            edges  (into before [(writes! "below" "by-below") (writes! "neighbour" "by-neighbour")])]
        (testing "another session of the project takes none of it"
          (is (= {:mem ["by-neighbour"] :edge ["by-neighbour"]}
                 (wrapped (wrap-as! "coordinator:BBB" {:rows rows :edges edges})))))
        (testing "a removed ling, and a live one below it, are still the coordinator's"
          (let [h (wrap-as! "coordinator:AAA" {:rows rows :edges edges})]
            (is (= {:mem ["by-killed" "by-deep" "by-below"] :edge ["by-killed" "by-deep" "by-below"]}
                   (wrapped h)))
            (is (= ["below" "coordinator:AAA" "deep" "killed"] (:coordination-agent-ids h)))))
        (testing "nothing stays buffered under an author that will never wrap"
          (is (= [] (recall/get-created-ids))))))))

(deftest a-name-two-sessions-used-is-split-by-who-spawned-it
  (doseq [[turn order] {"1" ["coordinator:AAA" "coordinator:BBB"]
                        "2" ["coordinator:BBB" "coordinator:AAA"]}
          :let [ling (str "reused-" turn)
                note (fn [label]
                       {:id label :duration "ephemeral" :tags [(str "agent:" ling)]
                        ;; the way the memory store writes a time
                        :created (str (java.time.ZonedDateTime/now (java.time.ZoneId/of "America/Sao_Paulo")))})]]
    (recall/flush-created-ids!)
    (reset! @#'lineage/spawn-journal [])
    (with-registry
      (fn [rows]
        (lings/add-slave! ling {:parent "coordinator:AAA"})
        (let [first-edge (writes! ling "under-a")
              first-note (note "note-under-a")]
          (shout! ling "proj-a" "shout-under-a")
          (lings/remove-slave! ling)
          (Thread/sleep 5)
          (lings/add-slave! ling {:parent "coordinator:BBB"})
          (shout! ling "proj-a" "shout-under-b")
          (let [edges    [first-edge (writes! ling "under-b")]
                notes    [first-note (note "note-under-b")]
                harvests (into {} (map (fn [c] [c (wrap-as! c {:rows rows :edges edges :notes notes})])) order)]
            (is (= {:mem ["under-a"] :edge ["under-a"]} (wrapped (harvests "coordinator:AAA")))
                (str "wrap order " order))
            (is (= {:mem ["under-b"] :edge ["under-b"]} (wrapped (harvests "coordinator:BBB")))
                (str "wrap order " order))
            (is (= [[["shout-under-a"] ["note-under-a"]] [["shout-under-b"] ["note-under-b"]]]
                   (map (fn [c] [(mapv :m (:hivemind-messages (harvests c)))
                                 (mapv :id (:progress-notes (harvests c)))])
                        ["coordinator:AAA" "coordinator:BBB"]))
                "what says when it was written goes to who had the name then, and to somebody")
            (is (= [["coordinator:AAA" ling] ["coordinator:BBB" ling]]
                   (map #(:coordination-agent-ids (harvests %)) ["coordinator:AAA" "coordinator:BBB"]))
                "both had a ling of this name")))))))

(deftest a-wrap-under-another-name-still-holds-what-its-caller-wrote
  (let [author (fn [caller agent-id]
                 (as-caller caller dir-a #(:id (ctx/current-attribution agent-id))))
        edges  [(writes! (author "coordinator:AAA" "foo") "by-caller")
                (writes! "ling-a1" "by-ling")
                (writes! "coordinator:BBB" "by-neighbour")]]
    (testing "an agent_id that names no agent: the writes made under it are its caller's"
      (is (= {:mem ["by-caller" "by-ling"] :edge ["by-caller" "by-ling"]}
             (wrapped (wrap-as! "coordinator:AAA" {:agent-id "foo" :edges edges})))))
    (testing "an agent_id that names a ling: that ling's writes are its own, the caller's stay"
      (let [edges [(writes! "coordinator:AAA" "by-caller-2") (writes! "ling-a1" "by-ling-2")]]
        (is (= {:mem ["by-ling-2"] :edge ["by-ling-2"]}
               (wrapped (wrap-as! "coordinator:AAA" {:agent-id "ling-a1" :edges edges}))))
        (is (= ["mem-by-neighbour" "mem-by-caller-2"] (mapv :id (recall/get-created-ids))))))
    (testing "the background wrap of `session wrap` still sees its caller"
      (let [seen (promise)]
        (with-redefs [scope/get-current-project-id (fn ([] "global") ([d] (project-of d)))
                      crystal/handle-wrap-crystallize
                      (fn [{:keys [agent_id]}]
                        (deliver seen [agent_id (:id (ctx/current-attribution agent_id))])
                        {:type "text" :text "{}"})]
          (as-caller "coordinator:AAA" dir-a #(session/handle-wrap {:directory dir-a :agent_id "foo"}))
          (is (= ["foo" "coordinator:AAA"] (deref seen 2000 nil))))))))

(deftest a-wrap-that-names-another-live-session-takes-nothing
  (let [edges [(writes! "coordinator:AAA" "by-a") (writes! "coordinator:BBB" "by-b") (writes! "ling-b1" "by-b1")]]
    (doseq [asked ["coordinator:BBB" "ling-b1"]
            :let [{:keys [harvest answer]} (wrap! "coordinator:AAA" {:agent-id asked :edges edges})]]
      (is (nil? harvest) asked)
      (is (:isError answer) asked)
      (is (every? #(str/includes? (:text answer) %) ["coordinator:AAA" asked])
          "the reason names the caller and the agent it asked for"))
    (is (= ["mem-by-a" "mem-by-b" "mem-by-b1"] (mapv :id (recall/get-created-ids)))
        "neither session lost anything")
    (testing "a ling does not wrap the session above it, but itself, under the name of its process too"
      (lineage/remember-spawn! "ling-a1:77" "ling-a1")
      (is (:isError (:answer (wrap! "ling-a1:77" {:agent-id "coordinator:AAA" :edges edges}))))
      (let [edges [(writes! "ling-a1:77" "by-process")]]
        (is (= {:mem ["by-process"] :edge ["by-process"]}
               (wrapped (wrap-as! "ling-a1:77" {:agent-id "ling-a1" :edges edges}))))))))

(deftest a-session-that-has-ended-can-be-closed-by-another
  (let [ended "coordinator:999999999"
        rows  (constantly [{:slave/id "ling-e" :slave/parent-id ended :slave/status :working}
                           {:slave/id "ling-dead" :slave/parent-id ended :slave/status :terminated}
                           {:slave/id "ling-gone" :slave/parent-id "coordinator:BBB" :slave/status :terminated}])
        edges [(writes! "coordinator:AAA" "by-a") (writes! ended "by-ended") (writes! "ling-e" "by-its-ling")
               (writes! "ling-dead" "by-dead") (writes! "ling-gone" "by-gone")]
        ask   (fn [asked] (wrap! "coordinator:AAA" {:agent-id asked :rows rows :edges edges}))
        wrap  (comp wrapped :harvest ask)]
    (testing "a ling that ended belongs to the session above it while that one runs"
      (let [{:keys [harvest answer]} (ask "ling-gone")]
        (is (nil? harvest))
        (is (every? #(str/includes? (:text answer) %) ["coordinator:AAA" "ling-gone" "coordinator:BBB"]))))
    (is (:isError (:answer (ask "ling-e"))) "a ling still running wraps itself")
    (is (= {:mem ["by-dead"] :edge ["by-dead"]} (wrap "ling-dead")))
    (is (= {:mem ["by-ended" "by-its-ling"] :edge ["by-ended" "by-its-ling"]} (wrap ended))
        "its work and that of its lings, and nothing of the caller's")
    (is (= ["mem-by-a" "mem-by-gone"] (mapv :id (recall/get-created-ids))))))

(deftest session-wrap-refuses-another-live-session-before-it-changes-anything
  (let [touched (atom [])
        call    (fn [handler agent-id]
                  (with-redefs [scope/get-current-project-id (fn ([] "global") ([d] (project-of d)))
                                ds/get-all-slaves (fn [& _] slaves)
                                presence-hooks/remove-for-agent! #(swap! touched conj [:presence %])
                                session-complete/handle-session-complete #(swap! touched conj [:complete %])
                                crystal/handle-wrap-crystallize #(swap! touched conj [:wrap %])]
                    (as-caller "coordinator:AAA" dir-a
                               #(handler {:directory dir-a :agent_id agent-id :commit_msg "feat: x"}))))]
    (doseq [handler [session/handle-wrap session/handle-complete]
            :let [answer (call handler "coordinator:BBB")]]
      (is (:isError answer))
      (is (every? #(str/includes? (:text answer) %) ["coordinator:AAA" "coordinator:BBB"])))
    (is (= [] @touched))
    (testing "the help says so"
      (is (every? #(str/includes? (get-in % [:inputSchema :properties "agent_id" :description]) "ended")
                  [session/tool-def workflow/tool-def])))))

(deftest what-one-wrap-counted-the-next-one-does-not
  (let [read! (fn [caller id] (as-caller caller dir-a #(hooks/on-memory-accessed {:entry-ids [id] :source "query"})))
        seen  (fn [h] (assoc (wrapped h)
                             :shout (mapv :m (:hivemind-messages h))
                             :read  (vec (:memory-ids-accessed h))))
        does! (fn [agent label]
                (shout! agent "proj-a" label)
                (with-redefs [scope/get-current-project-id (fn ([] "global") ([d] (project-of d)))]
                  (read! agent label))
                (writes! agent label))
        all   (fn [& labels] (zipmap [:mem :edge :shout :read] (repeat (vec labels))))]
    (testing "under a free name, then as itself"
      (let [edges [(does! "coordinator:AAA" "one")]]
        (is (= (all "one") (seen (wrap-as! "coordinator:AAA" {:agent-id "foo" :edges edges}))))
        (let [edges (conj edges (does! "coordinator:AAA" "two"))]
          (is (= (all "two") (seen (wrap-as! "coordinator:AAA" {:edges edges})))))))
    (testing "a ling that wrapped itself, then its coordinator"
      (let [edges [(does! "ling-a1" "three")]]
        (is (= (all "three") (seen (wrap-as! "ling-a1" {:edges edges}))))
        (let [edges (into edges [(does! "ling-a1" "four") (does! "coordinator:AAA" "five")])]
          (is (= (all "four" "five") (seen (wrap-as! "coordinator:AAA" {:edges edges})))
              "only what the ling did after its own wrap")
          (is (nil? (wrap-as! "ling-a1" {:edges edges})) "and that is not the ling's to count again"))))))

(deftest a-wrap-that-stored-nothing-gives-back-what-it-took
  (let [edges   [(writes! "coordinator:AAA" "kept")]
        waiting (fn [] (mapv :id (recall/get-created-ids)))
        fails   {"the synthesis throws"         {:synthesize (fn [_] (throw (ex-info "model down" {})))}
                 "the store refuses"            {:synthesize (constantly {:error "store down"})}
                 "the synthesis stores nothing" {:synthesize (constantly {:skipped true :reason "no-activity"})}}]
    (doseq [[why opts] fails]
      (is (= {:mem ["kept"] :edge ["kept"]} (wrapped (wrap-as! "coordinator:AAA" (assoc opts :edges edges)))) why)
      (is (= ["mem-kept"] (waiting)) why))
    (testing "the harvest itself breaks after it took the memories"
      (is (:isError (:answer (with-redefs [crystal-core/session-id #(throw (ex-info "no clock" {}))]
                               (wrap! "coordinator:AAA" {:edges edges})))))
      (is (= ["mem-kept"] (waiting))))
    (testing "wrap-gather only shows"
      (let [shown (parse (:answer (wrap! "coordinator:AAA" {:edges edges :handler #'crystal/handle-wrap-gather})))]
        (is (= ["mem-kept"] (mapv :id (get-in shown [:crystal :memory-ids-created]))))
        (is (= ["mem-kept"] (waiting)))))
    (testing "the wrap that stores it takes it, once"
      (is (= {:mem ["kept"] :edge ["kept"]} (wrapped (wrap-as! "coordinator:AAA" {:edges edges}))))
      (is (= [] (waiting)))
      (is (nil? (wrap-as! "coordinator:AAA" {:edges edges}))))))

(deftest a-wrap-during-a-gather-misses-nothing
  (let [edges    [(writes! "coordinator:AAA" "kept")]
        finish   @#'collect/finish-harvest
        overlaps (fn [then]
                   ;; THEN runs once the gather has read its sources, before it answers.
                   (fn [params]
                     (let [once (atom false)]
                       (with-redefs [collect/finish-harvest
                                     (fn [& args]
                                       (when (compare-and-set! once false true) (then params))
                                       (apply finish args))]
                         (crystal/handle-wrap-gather params)))))]
    (testing "a gather that breaks frees nothing a wrap has counted"
      (let [{:keys [harvest answer]}
            (wrap! "coordinator:AAA" {:edges   edges
                                      :handler (overlaps (fn [params]
                                                           (crystal/handle-wrap-crystallize params)
                                                           (throw (ex-info "gather down" {}))))})]
        (is (:isError answer))
        (is (= {:mem ["kept"] :edge ["kept"]} (wrapped harvest)))
        (is (= [] (recall/get-created-ids)))
        (is (nil? (wrap-as! "coordinator:AAA" {:edges edges})))))
    (testing "both see what was waiting, and only the wrap takes it"
      (let [edges (conj edges (writes! "coordinator:AAA" "new"))
            {:keys [harvest answer]}
            (wrap! "coordinator:AAA" {:edges edges :handler (overlaps crystal/handle-wrap-crystallize)})]
        (is (= {:mem ["new"] :edge ["new"]} (wrapped harvest)))
        (is (= ["mem-new"] (mapv :id (get-in (parse answer) [:crystal :memory-ids-created]))))
        (is (= [] (recall/get-created-ids)))
        (is (nil? (wrap-as! "coordinator:AAA" {:edges edges})))))))

(deftest wrap-writes-nothing-when-only-someone-elses-activity-exists
  (let [called (atom false)]
    (with-redefs [scope/get-current-project-id (fn ([] "global") ([d] (project-of d)))
                  ds/get-all-slaves (fn [& _] slaves)
                  synthesis/synthesize (fn [_] (reset! called true) {:summary-id "leak"})]
      (record-two-sessions!)
      (let [r (parse (as-caller "coordinator:CCC" dir-a
                                #(crystal/handle-wrap-crystallize {:directory dir-a})))]
        (is (false? @called)
            "a wrap with no activity of its own must not summarize another session")
        (is (true? (:skipped r)))
        (is (= "no-activity" (:reason r)))
        (is (= {:project-id "proj-a" :agent-id "coordinator:CCC"} (:scope r))
            "the skip says whose activity it looked for")))))

(deftest a-skipped-wrap-names-the-session-start-it-used
  (let [skip (fn [timing]
               (with-redefs [scope/get-current-project-id (fn ([] "global") ([d] (project-of d)))
                             collect/harvest-all (fn [_] {:summary {} :session-timing timing})]
                 (parse (as-caller "coordinator:CCC" dir-a
                                   #(crystal/handle-wrap-crystallize {:directory dir-a})))))]
    (testing "the window is in the answer"
      (let [r (skip {:session-start "2026-12-26T00:05:00Z"
                     :session-end "2026-12-26T00:06:00Z" :duration-minutes 1})]
        (is (= "no-activity" (:reason r)))
        (is (= "2026-12-26T00:05:00Z" (:session-start r)))
        (is (str/includes? (:message r) "2026-12-26T00:05:00Z"))))
    (testing "a start that was never recorded is said, not left out"
      (let [r (skip {:session-start nil :session-end "2026-12-26T00:06:00Z" :duration-minutes 0})]
        (is (nil? (:session-start r)))
        (is (str/includes? (:message r) "no session start is recorded"))))))

(deftest caller-scope-reads-every-shape-of-parent-and-refuses-the-bare-role
  (let [lineage-of (fn [id rows]
                     (with-redefs [ds/get-all-slaves (fn [& _] rows)]
                       (:lineage (wrap-scope/caller-scope id id))))]
    (is (= #{"c:1" "l-1" "l-2" "l-3"}
           (lineage-of "c:1" [{:slave/id "l-1" :slave/parent-id "c:1"}
                              {:slave/id "l-2" :slave/parent {:slave/id "l-1"}}
                              {:slave/id "l-3" :slave/parent "l-2"}
                              {:slave/id "l-x" :slave/parent-id "c:2"}])))
    (is (= #{"c:1"} (lineage-of "c:1" [{:slave/id "c:1" :slave/parent-id "c:1"}]))
        "a self-parent does not loop")
    (is (= #{} (lineage-of "coordinator" []))
        "the shared role names no single session, so it owns no shouts")
    (is (= #{} (lineage-of nil nil)))))
