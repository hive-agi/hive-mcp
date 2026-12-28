(ns hive-mcp.agent.grant-test
  "Grant wiring: lineage resolution, the spawn decision, the dispatch gate
   and the spawn handler. The grant domain is the real hive-agent one when
   it is on the classpath, else a faithful stub of its contract."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-mcp.agent.grant :as grant]
            [hive-mcp.server.routes.middleware :as mw]
            [hive-mcp.tools.agent.spawn :as spawn]
            [hive-mcp.agent.protocol :as proto]
            [hive-mcp.agent.executor :as executor]
            [hive-mcp.agent.registry]
            [hive-mcp.context.request :as proto-ctx]
            [hive-mcp.agent.openrouter :as llm-registry]))

;; =============================================================================
;; Domain: real when available, else a stub of the same contract
;; =============================================================================

(defn- set-sub? [held wanted]
  (or (= held :all) (and (not= wanted :all) (every? (fn [w] (some #(or (= % w) (str/starts-with? w (str % ":"))) held)) wanted))))

(def ^:private stub-domain
  {:from-wire (fn [m] (when m (into {} (map (fn [[k v]] [(keyword (str/replace (name k) "_" "-")) (if (= v "all") :all (if (coll? v) (set v) v))])) m)))
   :->wire    (fn [g] (into {} (map (fn [[k v]] [k (if (set? v) (vec (sort v)) (if (keyword? v) (name v) v))])) g))
   :attenuate (fn [p q] (let [c (merge {:tools :all} p q)]
                          (if (set-sub? (get p :tools :all) (:tools c))
                            {:ok c}
                            {:error :grant/widening :message "wider on tools"})))
   :refusal   (fn [g {:keys [capability tool command depth]}]
                (case capability
                  :spawn (cond
                           (false? (:may-spawn g)) {:message "no spawn" :grant/missing {:capability :may-spawn}}
                           (and (:max-depth g) (some? depth) (> depth (:max-depth g)))
                           {:message (str "Grant does not permit depth " depth " (max-depth held: " (:max-depth g) ").")
                            :grant/missing {:capability :depth :dimension :max-depth :wanted depth :held (:max-depth g)}})
                  :tool  (let [e (if command (str tool ":" (name command)) tool)]
                           (when-not (set-sub? (get g :tools :all) #{e})
                             {:message (str "Grant does not permit tool " e) :grant/missing {:capability :tool :wanted e}}))))})

(defn- domain [] (or (grant/domain) stub-domain))

(defn- registry [rows] (fn [id] (get rows id)))

;; =============================================================================
;; Lineage
;; =============================================================================

(deftest lineage-resolution
  (let [rows {"coordinator:s1" {:slave/id "coordinator:s1" :slave/depth 0}
              "ling-a" {:slave/id "ling-a" :slave/depth 1 :slave/parent {:slave/id "coordinator:s1"}
                        :slave/grant {:tools ["memory"]}}
              "ling-b" {:slave/id "ling-b" :slave/depth 2 :slave/parent {:slave/id "ling-a"}}
              "loop-x" {:slave/id "loop-x" :slave/parent "loop-y"}
              "loop-y" {:slave/id "loop-y" :slave/parent "loop-x" :slave/grant {:tools ["kanban"]}}}
        get-slave (registry rows)]
    (testing "a session with no grant anywhere is unrestricted (nil)"
      (is (nil? (grant/recorded-grant get-slave "coordinator:s1")))
      (is (nil? (grant/recorded-grant get-slave "unknown")))
      (is (nil? (grant/recorded-grant get-slave nil))))
    (testing "a grant is inherited down the lineage, instance suffix stripped"
      (is (= {:tools ["memory"]} (grant/recorded-grant get-slave "ling-a")))
      (is (= {:tools ["memory"]} (grant/recorded-grant get-slave "ling-b:bb-123"))))
    (testing "cycles terminate"
      (is (= {:tools ["kanban"]} (grant/recorded-grant get-slave "loop-x"))))
    (testing "depth"
      (is (= 2 (grant/depth-of get-slave "ling-b")))
      (is (= 0 (grant/depth-of get-slave "coordinator:s1")))
      (is (= 0 (grant/depth-of get-slave "nobody"))))))

(deftest ling-depth-predicates
  (testing "every depth of 1 or more is a ling; 0, nil and non-integers are not"
    (is (false? (grant/ling-depth? 0)))
    (is (true? (grant/ling-depth? 1)))
    (is (true? (grant/ling-depth? 2)))
    (is (false? (grant/ling-depth? nil)))
    (is (false? (grant/ling-depth? "1"))))
  (testing "ling-row? reads :slave/depth"
    (is (true? (grant/ling-row? {:slave/depth 2})))
    (is (false? (grant/ling-row? {:slave/depth 0})))
    (is (false? (grant/ling-row? {})))
    (is (false? (grant/ling-row? nil)))))

(deftest depth-from-the-parent-chain
  (let [rows {"coordinator:s1" {:slave/id "coordinator:s1" :slave/depth 0}
              "ling-a" {:slave/id "ling-a" :slave/depth 1 :slave/parent {:slave/id "coordinator:s1"}}
              ;; rehydrated rows: no :slave/depth recorded
              "ling-b" {:slave/id "ling-b" :slave/parent {:slave/id "ling-a"}}
              "ling-c" {:slave/id "ling-c" :slave/parent "ling-b"}
              "orphan" {:slave/id "orphan"}
              "loop-x" {:slave/id "loop-x" :slave/parent "loop-y"}
              "loop-y" {:slave/id "loop-y" :slave/parent "loop-x"}}
        get-slave (registry rows)]
    (testing "a recorded depth answers as is"
      (is (= 1 (grant/depth-of-known get-slave "ling-a"))))
    (testing "a row without depth is derived from its parent chain"
      (is (= 2 (grant/depth-of-known get-slave "ling-b")))
      (is (= 3 (grant/depth-of-known get-slave "ling-c:bb-1")))
      (is (= 3 (grant/depth-of get-slave "ling-c"))))
    (testing "a coordinator is 0 with or without a row; an unknown id is 0"
      (is (= 0 (grant/depth-of-known get-slave "coordinator:s1")))
      (is (= 0 (grant/depth-of-known get-slave "coordinator:zz")))
      (is (= 0 (grant/depth-of-known get-slave "nobody"))))
    (testing "an underivable chain is nil, and depth-of never answers 0 for a registered row"
      (is (nil? (grant/depth-of-known get-slave "orphan")))
      (is (nil? (grant/depth-of-known get-slave "loop-x")))
      (is (= 1 (grant/depth-of get-slave "orphan")))
      (is (= 1 (grant/depth-of get-slave "loop-x"))))))

;; =============================================================================
;; Spawn decision
;; =============================================================================

(deftest child-grant-decisions
  (let [dom (domain)]
    (testing "no grant anywhere and none asked: nothing recorded (behaviour unchanged)"
      (is (= {:grant nil} (grant/child-grant nil nil nil 1)))
      (is (= {:grant nil} (grant/child-grant dom nil nil 1))))
    (testing "share: no request inherits the parent's grant"
      (let [{g :grant} (grant/child-grant dom {:tools ["memory"]} nil 2)]
        (is (= ["memory"] (:tools g)))))
    (testing "limit: a narrower request is recorded"
      (let [{g :grant} (grant/child-grant dom nil {"tools" ["memory:search"]} 1)]
        (is (= ["memory:search"] (:tools g)))))
    (testing "widen: refused, naming the dimension"
      (let [{:keys [refused]} (grant/child-grant dom {:tools ["memory"]} {"tools" ["agent"]} 2)]
        (is (string? refused))
        (is (str/includes? refused "tools"))))
    (testing "no domain loaded but a grant is involved: fail closed"
      (is (string? (:refused (grant/child-grant nil {:tools ["memory"]} nil 2))))
      (is (string? (:refused (grant/child-grant nil nil {"tools" ["memory"]} 1)))))))

;; =============================================================================
;; Dispatch gate
;; =============================================================================

(deftest call-refusal-gate
  (let [dom (domain)
        get-slave (registry {"ling-a" {:slave/id "ling-a" :slave/depth 1
                                       :slave/grant {:tools ["memory:search" "kanban"]}}})]
    (is (nil? (grant/call-refusal dom get-slave "coordinator:s1" "agent" "spawn"))
        "no recorded grant: unrestricted")
    (is (nil? (grant/call-refusal dom get-slave "ling-a" "memory" "search")))
    (is (nil? (grant/call-refusal dom get-slave "ling-a" "kanban" "list")))
    (is (nil? (grant/call-refusal dom get-slave "ling-a" "hivemind" "ask"))
        "the ask path is never gated")
    (let [no (grant/call-refusal dom get-slave "ling-a:inst" "memory" "add")]
      (is (str/includes? no "memory:add"))
      (is (str/includes? no "hivemind ask")))
    (is (string? (grant/call-refusal nil get-slave "ling-a" "memory" "search"))
        "grant recorded but no domain: fail closed")))

(deftest ask-path-through-swarm-tool
  ;; Measured live 2026-10-03: a ling holding {:tools ["memory:search"]} was
  ;; refused `swarm` + `hivemind ask`, because the table only spelled the
  ;; consolidated `hivemind:ask`, which no ling holds.
  (let [get-slave (registry {"ling-a" {:slave/id "ling-a" :slave/depth 1
                                       :slave/grant {:tools ["memory:search"]}}})
        refusal   (fn [tool command] (grant/call-refusal stub-domain get-slave "ling-a:inst" tool command))]
    (testing "the ask path is permitted on every route a caller reaches it by"
      (doseq [command ["hivemind ask" "hivemind messages" "hivemind respond"]]
        (is (nil? (refusal "swarm" command)) (str "swarm:" command)))
      (doseq [command ["ask" "messages" "respond"]]
        (is (nil? (refusal "hivemind" command)) (str "hivemind:" command))))
    (testing "the table is derived, one entry per route x command"
      (is (= #{"hivemind:ask" "hivemind:messages" "hivemind:respond"
               "swarm:hivemind ask" "swarm:hivemind messages" "swarm:hivemind respond"}
             grant/always-permitted)))
    (testing "the rest of the grant still binds"
      (is (str/includes? (refusal "swarm" "agent spawn") "swarm:agent spawn"))
      (is (str/includes? (refusal "swarm" "hivemind shout") "swarm:hivemind shout"))
      (is (str/includes? (refusal "memory" "add") "memory:add")))
    (testing "no grant recorded: unrestricted, as before"
      (is (nil? (grant/call-refusal stub-domain get-slave "coordinator:s1" "swarm" "agent spawn"))))))

(deftest middleware-gate
  (let [called (atom 0)
        h (mw/wrap-handler-grant (fn [_] (swap! called inc) [{:type "text" :text "ran"}]) "memory")]
    (binding [mw/*grant-get-slave* (registry {"ling-a" {:slave/id "ling-a" :slave/grant {:tools ["kanban"]}}})
              mw/*grant-domain* domain]
      (testing "unrestricted caller passes"
        (is (= "ran" (:text (first (h {:_caller_id "coordinator:s1" :command "add"}))))))
      (testing "limited caller refused before the handler runs"
        (let [[c] (h {:_caller_id "ling-a:bb" :command "add"})]
          (is (:isError c))
          (is (str/includes? (:text c) "memory:add"))
          (is (str/includes? (:text c) "hivemind ask"))))
      (testing "the model-written agent_id is never the identity the gate keys on"
        (let [[c] (h {:_caller_id "ling-a:bb" :agent_id "coordinator:s1" :command "add"})]
          (is (:isError c) "naming another agent does not lift the caller's grant"))
        (let [[c] (h {:agent_id "ling-a" :command "add"})]
          (is (= "ran" (:text c)) "agent_id alone does not make a call gated as that agent")))
      (is (= 2 @called)))))

(deftest executor-gate
  (let [called (atom 0)
        rows {"ling-a" {:slave/id "ling-a" :slave/grant {:tools ["kanban"]}}}
        dom (domain)]
    (with-redefs [hive-mcp.agent.registry/get-tool
                  (fn [_] {:handler (fn [_] (swap! called inc) "ran")})
                  grant/registry-get-slave (registry rows)
                  grant/domain (constantly dom)]
      (testing "no bound caller: ungated"
        (is (:success (executor/execute-tool "memory" {:command "add"}))))
      (testing "the bound caller's grant gates a delegated call"
        (let [res (proto-ctx/with-request-context {:caller-id "ling-a"}
                    (executor/execute-tool "memory" {:command "add" :agent_id "coordinator:s1"}))]
          (is (false? (:success res)))
          (is (str/includes? (:error res) "hivemind ask")))
        (is (:success (proto-ctx/with-request-context {:caller-id "ling-a"}
                        (executor/execute-tool "kanban" {:command "list"})))))
      (is (= 2 @called)))))

;; =============================================================================
;; Spawn handler
;; =============================================================================

(defn- spawn-with [rows params]
  (let [captured (atom nil)]
    (with-redefs [proto/spawn! (fn [_ling opts] (reset! captured opts) "ling-new")
                  llm-registry/resolve-provider-model (fn [_] {:provider :openrouter :model "test/model"})
                  spawn/provider-preflight-refusal (constantly nil)]
      (binding [spawn/*get-slave* (registry rows)
                spawn/*grant-domain* domain
                spawn/*editor-reachable?* (constantly true)]
        (let [res (spawn/handle-spawn (merge {:type "ling" :cwd "/tmp" :spawn_mode "headless" :project_id "grant-test"} params))]
          {:res res :opts @captured})))))

(defn- body [res]
  (let [t (:text res)]
    (is (not (:isError res)) (str "spawn failed: " t))
    (when-not (:isError res) (json/read-str t :key-fn keyword))))

(deftest spawn-handler-grant
  (testing "no grant: the spawn opts and response carry none (unchanged behaviour)"
    (let [{:keys [res opts]} (spawn-with {} {:_caller_id "coordinator:s1"})]
      (is (nil? (:grant opts)))
      (is (nil? (:grant (body res))))))
  (testing "a requested grant is passed to the registry write and returned"
    (let [{:keys [res opts]} (spawn-with {} {:_caller_id "coordinator:s1" :grant {"tools" ["memory"]}})]
      (is (= ["memory"] (get-in opts [:grant :tools])))
      (is (= ["memory"] (get-in (body res) [:grant :tools])))))
  (testing "a widening request is refused and nothing is spawned"
    (let [rows {"ling-a" {:slave/id "ling-a" :slave/depth 1 :slave/grant {:tools ["memory"]}}}
          {:keys [res opts]} (spawn-with rows {:_caller_id "ling-a:bb" :grant {"tools" ["agent"]}})]
      (is (nil? opts))
      (is (:isError res))
      (is (str/includes? (:text res) "tools")))))

(deftest spawn-handler-grant-as-string
  ;; Measured live 2026-10-02: a client whose cached schema predates `grant`
  ;; sends it as text, and the spawn died on "java.lang.Character cannot be
  ;; cast to java.util.Map$Entry".
  (testing "a JSON-object string is parsed and honoured like the map"
    (let [{:keys [res opts]} (spawn-with {} {:_caller_id "coordinator:s1"
                                             :grant "{\"tools\": [\"memory\"], \"may_spawn\": false}"})]
      (is (= ["memory"] (get-in opts [:grant :tools])))
      (is (= ["memory"] (get-in (body res) [:grant :tools])))))
  (testing "a blank string shares, as no grant does"
    (let [{:keys [opts]} (spawn-with {} {:_caller_id "coordinator:s1" :grant "  "})]
      (is (nil? (:grant opts)))))
  (doseq [[what bad] [["not JSON" "tools=memory"]
                      ["a JSON array" "[\"memory\"]"]
                      ["a JSON scalar" "42"]
                      ["a number" 42]
                      ["a vector" ["memory"]]]]
    (testing (str "anything else is refused by message, never a ClassCastException: " what)
      (let [{:keys [res opts]} (spawn-with {} {:_caller_id "coordinator:s1" :grant bad})]
        (is (nil? opts) "nothing is spawned")
        (is (:isError res))
        (is (str/includes? (:text res) "`grant` must be a JSON object"))
        (is (not (str/includes? (:text res) "ClassCast")))))))

(deftest spawn-handler-lineage-depth
  ;; Measured 2026-11-09: every ling was recorded at depth 1, because the
  ;; child depth the handler computed never reached the registry row, so a
  ;; grant's max_depth never refused anything.
  (let [rows {"coordinator:s1" {:slave/id "coordinator:s1" :slave/depth 0}
              "ling-a" {:slave/id "ling-a" :slave/depth 1
                        :slave/parent {:slave/id "coordinator:s1"}
                        :slave/spawned-by "coordinator:s1"}}]
    (testing "a child of a coordinator is recorded at depth 1"
      (let [{:keys [res opts]} (spawn-with rows {:_caller_id "coordinator:s1"})]
        (body res)
        (is (= 1 (:depth opts)))))
    (testing "a grandchild (a child of a ling) is recorded at depth 2"
      (let [{:keys [res opts]} (spawn-with rows {:_caller_id "ling-a:bb"})]
        (body res)
        (is (= 2 (:depth opts))))))
  (testing "max_depth=1 lets a ling exist but refuses its child, naming max-depth"
    (let [rows {"ling-a" {:slave/id "ling-a" :slave/depth 1
                          :slave/grant {"max_depth" 1}}}
          {:keys [res opts]} (spawn-with rows {:_caller_id "ling-a:bb"})]
      (is (nil? opts) "nothing is spawned")
      (is (:isError res))
      (is (str/includes? (:text res) "max-depth")))))

(def ^:private spawner-rows
  "One swarm: two coordinators, a restricted ling of each kind, and an
   unrestricted lead."
  {"coordinator:s1" {:slave/id "coordinator:s1" :slave/depth 0}
   "coordinator:s2" {:slave/id "coordinator:s2" :slave/depth 0}
   "limited" {:slave/id "limited" :slave/depth 1 :slave/parent "coordinator:s1"
              :slave/spawned-by "coordinator:s1" :slave/grant {:tools ["agent" "memory:search"]}}
   "shallow" {:slave/id "shallow" :slave/depth 1 :slave/parent "coordinator:s1"
              :slave/spawned-by "coordinator:s1" :slave/grant {"max_depth" 1}}
   "barren"  {:slave/id "barren" :slave/depth 1 :slave/parent "coordinator:s1"
              :slave/spawned-by "coordinator:s1" :slave/grant {"may_spawn" false}}
   "lead"    {:slave/id "lead" :slave/depth 1 :slave/parent "coordinator:s1"
              :slave/spawned-by "coordinator:s1"}})

(deftest dispatch-follows-the-spawner
  (let [rows (assoc spawner-rows
                    "routed" {:slave/id "routed" :slave/depth 1 :slave/parent "coordinator:s2"
                              :slave/spawned-by "limited"})
        no   (fn [tool command] (grant/call-refusal (domain) (registry rows) "routed:bb" tool command))]
    (testing "a child whose named chain is unrestricted is held to its spawner's grant"
      (is (string? (no "bash" nil)))
      (is (string? (no "memory" "add"))))
    (testing "what the spawner holds stays permitted, and so does the ask path"
      (is (nil? (no "memory" "search")))
      (is (nil? (no "hivemind" "ask"))))))

(deftest spawn-grant-follows-the-spawner
  ;; Card 20261222210523-7aaf290e: the grant was read off the lineage of the
  ;; `parent` ARGUMENT, so a restricted ling that named a coordinator there got
  ;; an unrestricted child.
  (testing "a restricted ling naming a coordinator as parent does not free its child"
    (let [{:keys [res opts]} (spawn-with spawner-rows {:_caller_id "limited:bb" :parent "coordinator:s2"})]
      (is (= ["agent" "memory:search"] (get-in opts [:grant :tools])))
      (is (= ["agent" "memory:search"] (get-in (body res) [:grant :tools])))
      (is (= "coordinator:s2" (:parent opts)) "routing still follows the named parent")
      (is (= 2 (:depth opts)) "depth is counted from the spawner")))
  (testing "nor does it let the ling ask for more than it holds"
    (let [{:keys [res opts]} (spawn-with spawner-rows {:_caller_id "limited:bb" :parent "coordinator:s2"
                                                       :grant {"tools" ["bash"]}})]
      (is (nil? opts) "nothing is spawned")
      (is (:isError res))))
  (testing "max_depth holds when a coordinator is named"
    (let [{:keys [res opts]} (spawn-with spawner-rows {:_caller_id "shallow:bb" :parent "coordinator:s2"})]
      (is (nil? opts) "nothing is spawned")
      (is (str/includes? (:text res) "max-depth"))))
  (testing "may_spawn false holds when a coordinator is named"
    (let [{:keys [res opts]} (spawn-with spawner-rows {:_caller_id "barren:bb" :parent "coordinator:s2"})]
      (is (nil? opts) "nothing is spawned")
      (is (:isError res)))))

(def ^:private unreadable-rows
  "Lings whose authority cannot be read off the registry, and ones that look
   alike but can."
  (assoc spawner-rows
         ;; the spawner's row is gone and nothing was decided on this row
         "orphan"  {:slave/id "orphan" :slave/depth 2 :slave/parent "coordinator:s1"
                    :slave/spawned-by "gone:bb"}
         ;; same, but its spawn recorded that it decided on no grant
         "decided" {:slave/id "decided" :slave/depth 2 :slave/parent "coordinator:s1"
                    :slave/spawned-by "gone:bb" :slave/unrestricted? true}
         "loop-a"  {:slave/id "loop-a" :slave/depth 1 :slave/spawned-by "loop-b"}
         "loop-b"  {:slave/id "loop-b" :slave/depth 1 :slave/spawned-by "loop-a"}
         "rooted"  {:slave/id "rooted" :slave/depth 1 :slave/spawned-by ""}
         ;; rows with no recorded spawner: older, restored or Emacs-made
         "legacy"  {:slave/id "legacy" :slave/depth 1 :slave/parent "coordinator:s1"}
         "legacy-limited" {:slave/id "legacy-limited" :slave/depth 2 :slave/parent "limited"}))

(defn- throwing-registry [_] (throw (ex-info "registry down" {})))

(deftest unreadable-authority-fails-closed
  (let [no (fn [caller tool command]
             (grant/call-refusal (domain) (registry unreadable-rows) caller tool command))]
    (testing "dispatch: a broken or looping chain of spawners is refused, with the reason"
      (doseq [ling ["orphan:bb" "loop-a:bb"]]
        (is (str/includes? (str (no ling "memory" "search")) "cannot be read") ling)
        (is (nil? (no ling "hivemind" "ask")) (str ling " can still ask")))
      (is (str/includes? (no "orphan:bb" "bash" nil) "gone:bb") "the refusal names the break"))
    (testing "dispatch: a registry that throws refuses a ling, not a coordinator"
      (is (string? (grant/call-refusal (domain) throwing-registry "lead:bb" "memory" "search")))
      (is (nil? (grant/call-refusal (domain) throwing-registry "coordinator:s1" "memory" "search"))))
    (testing "dispatch: a proven ling with no row is refused; an unproven caller passes, as before"
      (is (string? (grant/call-refusal (domain) (registry {}) "ghost:bb" "bash" nil true)))
      (is (nil? (grant/call-refusal (domain) (registry {}) "ghost:bb" "bash" nil))))
    (testing "dispatch: chains that end at a coordinator, a root caller or a recorded decision pass"
      (doseq [ling ["lead:bb" "rooted:bb" "decided:bb" "coordinator:s1" "coordinator"]]
        (is (nil? (no ling "bash" nil)) ling)))
    (testing "dispatch: a row with no recorded spawner is read through its parent"
      (is (nil? (no "legacy:bb" "bash" nil)))
      (is (string? (no "legacy-limited:bb" "bash" nil))))
    (testing "a reader that only takes a grant gets the narrowest one"
      (is (= grant/no-authority (grant/recorded-grant (registry unreadable-rows) "orphan:bb")))))
  (testing "spawn: refused with a reason, and naming a coordinator does not help"
    (doseq [ling ["orphan:bb" "loop-a:bb" "nobody:bb"]
            parent [nil "coordinator:s2"]]
      (let [{:keys [res opts]} (spawn-with unreadable-rows {:_caller_id ling :parent parent})]
        (is (nil? opts) (str ling " naming " parent " spawns nothing"))
        (is (str/includes? (str (:text res)) "cannot be read") ling))))
  (testing "spawn: a caller whose row records no spawner hands on what its own row reads as"
    (doseq [parent [nil "coordinator:s2"]]
      (is (nil? (:grant (:opts (spawn-with unreadable-rows {:_caller_id "legacy:bb" :parent parent})))))
      (is (= ["agent" "memory:search"]
             (get-in (:opts (spawn-with unreadable-rows {:_caller_id "legacy-limited:bb" :parent parent}))
                     [:grant :tools]))
          (str "naming " parent " does not free it"))))
  (testing "spawn: a readable chain with no grant spawns an unrestricted child"
    (doseq [ling ["lead:bb" "rooted:bb" "decided:bb"]]
      (let [{:keys [res opts]} (spawn-with unreadable-rows {:_caller_id ling})]
        (body res)
        (is (nil? (:grant opts)) ling)
        (is (true? (:unrestricted? opts)) (str ling "'s child records the decision"))))))

(deftest naming-a-parent-never-moves-the-grant
  (testing "a coordinator naming a restricted ling as parent: the child is the coordinator's"
    (let [{:keys [res opts]} (spawn-with spawner-rows {:_caller_id "coordinator:s1" :parent "limited"})]
      (body res)
      (is (= "limited" (:parent opts)))
      (is (nil? (:grant opts)))
      (is (= 1 (:depth opts)))))
  (testing "a coordinator naming another coordinator, or its own lead, spawns as before"
    (doseq [parent ["coordinator:s2" "lead"]]
      (let [{:keys [res opts]} (spawn-with spawner-rows {:_caller_id "coordinator:s1" :parent parent})]
        (body res)
        (is (= parent (:parent opts)))
        (is (= "coordinator:s1" (:spawned-by opts)))
        (is (nil? (:grant opts))))))
  (testing "a ling naming itself gets what it would get naming nobody"
    (doseq [[caller parent] [["lead:bb" "lead"] ["limited:bb" "limited"]]]
      (let [pick #(select-keys (:opts %) [:grant :depth :unrestricted?])]
        (is (= (pick (spawn-with spawner-rows {:_caller_id caller}))
               (pick (spawn-with spawner-rows {:_caller_id caller :parent parent})))
            caller))))
  (testing "with no known caller the named parent still decides"
    (is (= ["agent" "memory:search"]
           (get-in (:opts (spawn-with spawner-rows {:parent "limited"})) [:grant :tools])))))

(deftest a-child-name-must-lead-back-to-its-row
  (testing "a name the gate cannot map from the child's session id to its row is refused"
    (doseq [child ["a:b" "lead:x" "coordinator-x" "coordinator"]
            caller ["limited:bb" "coordinator:s1"]]
      (let [{:keys [res opts]} (spawn-with spawner-rows {:_caller_id caller :name child})]
        (is (nil? opts) (str caller " naming a child " child " spawns nothing"))
        (is (str/includes? (str (:text res)) "name") child))))
  (testing "ordinary names spawn"
    (doseq [child ["worker" "ag1222-grant-rv-2" "my-coordinator"]]
      (let [{:keys [res opts]} (spawn-with spawner-rows {:_caller_id "limited:bb" :name child})]
        (body res)
        (is (some? opts) child)))))

(deftest a-child-name-with-a-leading-space-is-refused
  (testing "the name check trims, as the holder check does"
    (doseq [n [" coordinator" "  coordinator  " " coordinator:12345" "\tcoordinator\t"]]
      (is (some? (grant/name-refusal n)) (pr-str n)))
    (is (nil? (grant/name-refusal " ling-a "))))
  (testing "handle-spawn refuses it and nothing is spawned"
    (let [{:keys [res opts]} (spawn-with spawner-rows {:_caller_id "coordinator:s1"
                                                       :name " coordinator"})]
      (is (nil? opts))
      (is (:isError res))
      (is (re-find #"start with `coordinator`" (str (:text res)))))))

(deftest both-gates-follow-the-spawner
  (let [rows (assoc unreadable-rows
                    "routed" {:slave/id "routed" :slave/depth 1 :slave/parent "coordinator:s2"
                              :slave/spawned-by "limited"})
        dom  (domain)
        ran  (atom 0)]
    (testing "the route middleware"
      (let [h (mw/wrap-handler-grant (fn [_] (swap! ran inc) [{:type "text" :text "ran"}]) "memory")]
        (binding [mw/*grant-get-slave* (registry rows) mw/*grant-domain* (constantly dom)]
          (doseq [ling ["routed:bb" "orphan:bb"]]
            (is (:isError (first (h {:_caller_id ling :command "add"}))) ling))
          (is (= "ran" (:text (first (h {:_caller_id "routed:bb" :command "search"})))))
          (is (:isError (first (proto-ctx/with-request-context
                                 {:identity {:caller-id "ghost:bb" :verified? true :claims {:agent-id "ghost"}}}
                                 (h {:_caller_id "ghost:bb" :command "add"}))))
              "a verified spawn credential with no registry row"))))
    (testing "the delegation path, for the caller the runner names"
      (with-redefs [hive-mcp.agent.registry/get-tool
                    (fn [_] {:handler (fn [_] (swap! ran inc) "ran")})
                    grant/registry-get-slave (registry rows)
                    grant/domain (constantly dom)]
        (doseq [ling ["routed" "orphan"]]
          (is (false? (:success (executor/execute-tool "memory" {:command "add"} ling))) ling))
        (is (:success (executor/execute-tool "memory" {:command "search"} "routed")))))
    (is (= 2 @ran) "only the two permitted calls ran")))
