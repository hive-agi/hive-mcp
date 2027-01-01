(ns hive-mcp.config.doctor-test
  "config doctor against stub configs: no keys, a backend with no providers,
   a tier pointing at a keyless provider, an editor-bound default with no
   Emacs, and the secret-never-printed guarantee."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.config.doctor :as doctor]
            [hive-mcp.memory.seed :as seed]
            [hive-mcp.memory.seed.pack :as pack]
            [hive-mcp.test.stub.memory-store :as mem-stub]))

(def providers
  {:anthropic {:dispatch :anthropic-oauth :secret-key :anthropic-api-key}
   :chatgpt   {:dispatch :chatgpt-oauth :secret-key nil}
   :venice    {:api-url "https://x" :secret-key :venice-api-key}
   :openrouter {:api-url "https://y" :secret-key :openrouter-api-key}})

(def spawn-modes
  {:claude   {:requires-emacs? true}
   :vterm    {:requires-emacs? true}
   :headless {:requires-emacs? false}})

(def transports
  {:spawn      {:chain [:headless :tmux :vterm]}
   :git-editor {:chain [:hive-git :emacs]}
   :repl       {:chain [:headless-nrepl :emacs-cider]}})

(defn facts
  "A healthy baseline, overridden per test."
  [& {:as over}]
  (merge {:config {}
          :env {}
          :backends {:hive-agent {:provides #{:anthropic :chatgpt :venice} :priority 50}}
          :providers providers
          :credentials {:anthropic-api-key :absent :venice-api-key :env
                        :openrouter-api-key :absent}
          :spawn-modes spawn-modes
          :transports transports
          :shipped-tiers {:cheap ["opus"] :frontier ["claude-fable-5-2"]}
          :editor {:emacs-up? false :vessels [] :editor-services []}
          :matrix {:available? true :version "v1" :stale? false}}
         over))

(defn ids [report] (set (map :id (:problems report))))

(deftest healthy-baseline-has-no-problems
  (let [r (doctor/diagnose (facts))]
    (is (= #{} (ids r)))
    (is (= :headless (get-in r [:spawn :ling-default :value])))
    (is (= "shipped default" (get-in r [:spawn :ling-default :decided-by])))
    (is (= :hive-agent (get-in r [:spawn :backend :value])))
    (is (= "opus" (:resolves-to (first (filter #(= :cheap (:tier %)) (:tiers r))))))
    (testing "a backend's providers are listed, and providers name who serves them"
      (is (= [:anthropic :chatgpt :venice] (:provides (first (:backends r)))))
      (is (= [:hive-agent] (:served-by (first (filter #(= :venice (:id %)) (:providers r))))))
      (is (= :oauth (:credential (first (filter #(= :chatgpt (:id %)) (:providers r)))))))))

(deftest no-keys
  (let [r (doctor/diagnose (facts :credentials {:anthropic-api-key :absent
                                                :venice-api-key :absent
                                                :openrouter-api-key :absent}))]
    (is (contains? (ids r) :no-credentials))
    (is (every? :fix (:problems r)) "every problem carries a one-line fix")
    (is (not-any? #(str/includes? (:fix %) "\n") (:problems r)))))

(deftest backend-with-no-providers
  (let [r (doctor/diagnose (facts :backends {:bare {:priority 1}}))]
    (is (contains? (ids r) :backend-no-providers))
    (is (= [] (:provides (first (:backends r)))))))

(deftest no-backend-mounted
  (is (contains? (ids (doctor/diagnose (facts :backends {}))) :no-backends)))

(deftest tier-pointing-at-a-keyless-provider
  (let [cfg {:ling {:tiers {:cheap ["openrouter:cheap-model" "opus"]}}}
        r   (doctor/diagnose (facts :config cfg))
        cheap (first (filter #(= :cheap (:tier %)) (:tiers r)))]
    (is (contains? (ids r) :tier-keyless))
    (is (= "config.edn [:ling :tiers :cheap]" (:decided-by cheap)))
    (is (= "opus" (:resolves-to cheap)) "falls through to the next usable route")
    (testing "a tier whose only route is keyless has no route at all"
      (let [r2 (doctor/diagnose (facts :config {:ling {:tiers {:cheap ["openrouter:m"]}}}))]
        (is (contains? (ids r2) :tier-no-route))))
    (testing "an unknown provider prefix is named as such"
      (is (contains? (ids (doctor/diagnose (facts :config {:ling {:tiers {:cheap ["nope:m" "opus"]}}})))
                     :tier-unknown-provider)))))

(deftest keyed-route-with-credential-is-taken
  (let [r (doctor/diagnose (facts :config {:ling {:tiers {:cheap ["venice:m" "opus"]}}}))]
    (is (= "venice:m" (:resolves-to (first (filter #(= :cheap (:tier %)) (:tiers r))))))))

(deftest precedence-config-over-env-over-shipped
  (testing "env decides when config is silent"
    (let [r (doctor/diagnose (facts :env {"HIVE_LING_DEFAULT_SPAWN_MODE" "vterm"}
                                    :editor {:emacs-up? true :vessels ["emacs"]}))]
      (is (= :vterm (get-in r [:spawn :ling-default :value])))
      (is (= "env HIVE_LING_DEFAULT_SPAWN_MODE" (get-in r [:spawn :ling-default :decided-by])))))
  (testing "config wins over env"
    (let [r (doctor/diagnose (facts :config {:ling {:default-spawn-mode :headless}}
                                    :env {"HIVE_LING_DEFAULT_SPAWN_MODE" "vterm"}))]
      (is (= "config.edn [:ling :default-spawn-mode]" (get-in r [:spawn :ling-default :decided-by]))))))

(deftest editor-bound-default-without-emacs
  (let [r (doctor/diagnose (facts :config {:ling {:default-spawn-mode :claude}}))]
    (is (contains? (ids r) :default-spawn-needs-editor))
    (is (= :not-running (get-in r [:editor :emacs-daemon]))))
  (testing "the same default with a running daemon is fine"
    (is (not (contains? (ids (doctor/diagnose (facts :config {:ling {:default-spawn-mode :claude}}
                                                      :editor {:emacs-up? true :vessels ["emacs"]})))
                        :default-spawn-needs-editor))))
  (testing "a spawn chain with only editor modes is flagged"
    (is (contains? (ids (doctor/diagnose (facts :config {:transports {:spawn {:chain [:vterm :claude]}}})))
                   :spawn-chain-editor-only)))
  (testing "a git chain routed only through Emacs is flagged, with the editor-free alternative"
    (let [r (doctor/diagnose (facts :config {:transports {:git-editor {:chain [:emacs]}}}))
          git (first (filter #(= :git-editor (:port %)) (get-in r [:editor :ports])))]
      (is (contains? (ids r) :port-editor-only))
      (is (:editor-only? git))
      (is (str/includes? (:editor-free git) ":hive-git")))))

(deftest a-port-nothing-can-serve-is-a-problem
  (testing "a chain that names an editor-free adapter which never registered"
    (let [r (doctor/diagnose
             (facts :unserved [{:port :repl :chain [:headless-nrepl :emacs-cider] :registered []}
                               {:port :git-editor :chain [:hive-git :emacs] :registered [:emacs]}]))
          whats (map :what (filter #(= :port-no-adapter (:id %)) (:problems r)))]
      (is (= 2 (count whats)))
      (is (str/includes? (first whats) "[:transports :repl :chain]"))
      (is (str/includes? (first whats) "no registered adapter"))
      (is (str/includes? (second whats) "need an editor"))))
  (testing "the live facts carry the check"
    (is (sequential? (:unserved (doctor/collect-facts))))))

(deftest configured-backend-not-mounted
  (let [r (doctor/diagnose (facts :config {:headless {:default-backend :ghost}}))]
    (is (contains? (ids r) :configured-backend-missing))
    (is (= :hive-agent (get-in r [:spawn :backend :value])))))

(deftest matrix-problems
  (is (contains? (ids (doctor/diagnose (facts :matrix {:available? true :invalid true}))) :matrix-invalid))
  (is (contains? (ids (doctor/diagnose (facts :matrix {:available? true :stale? true :age-days 30}))) :matrix-stale)))

(deftest credential-source-never-reads-a-value
  (let [secret "sk-live-SHOULD-NEVER-APPEAR"]
    (is (= :config (doctor/credential-source {:k secret} :k "K" nil (constantly nil) (constantly false))))
    (is (= :pass-ref (doctor/credential-source {:k "pass:a/b"} :k "K" nil (constantly nil) (constantly false))))
    (is (= :env (doctor/credential-source {} :k "K" nil {"K" secret} (constantly false))))
    (is (= :pass-store (doctor/credential-source {} :k "K" "a/b" (constantly nil) (constantly true))))
    (is (= :absent (doctor/credential-source {} :k "K" "a/b" (constantly nil) (constantly false))))
    (testing "a report over a config holding a raw secret never contains it"
      (let [r (doctor/diagnose (facts :config {:secrets {:venice-api-key secret}}
                                      :credentials {:venice-api-key :config}))]
        (is (not (str/includes? (pr-str (dissoc r :config)) secret)))))))

(deftest every-problem-id-is-in-the-catalog
  (doseq [id [:no-backends :backend-no-providers :configured-backend-missing :no-credentials
              :tier-keyless :tier-unknown-provider :tier-no-route :default-spawn-needs-editor
              :spawn-chain-editor-only :port-editor-only :port-no-adapter :matrix-invalid :matrix-stale
              :addon-degraded :addon-silent
              :seed-not-seeded :seed-diverged :seed-store-down :no-memory-store]]
    (is (get-in doctor/problem-catalog [id :fix]) (str id " has a fix"))
    (is (get-in doctor/problem-catalog [id :symptom]) (str id " has a symptom"))))

;;; ----------------------------------------------------------- addon health

(deftest an-addon-that-is-not-healthy-is-a-problem-with-its-own-reason
  (let [r (doctor/diagnose (facts :addons {"a.fine"   {:status :ok}
                                           "b.partly" {:status :degraded :reason "two rules are off"}
                                           "c.dead"   {:status :down :reason nil}
                                           "d.silent" {:status :no-answer}}))
        whats (fn [id] (mapv :what (filter #(= id (:id %)) (:problems r))))]
    (is (= ["addon b.partly is degraded: two rules are off"
            "addon c.dead is down; it gives no reason"]
           (whats :addon-degraded)))
    (is (= ["addon d.silent did not answer its health check"] (whats :addon-silent)))
    (is (= {:checked 4
            :unhealthy [{:id "b.partly" :status :degraded :reason "two rules are off"}
                        {:id "c.dead" :status :down :reason nil}
                        {:id "d.silent" :status :no-answer :reason nil}]}
           (:addons r))))
  (testing "no addon facts is no problem"
    (is (= {:checked 0 :unhealthy []} (:addons (doctor/diagnose (facts)))))))

(deftest addon-health-is-read-from-every-active-addon
  (let [healths {:a {:status :ok :details {}}
                 :b {:status :degraded :details {:reason "why"}}
                 :c {:status :degraded :details {:reason :some/keyword}}
                 :d {:status :down :details {:error "broke"}}}
        hang    (promise)
        entry   (fn [k] {:addon k :state :active})
        read    (doctor/collect-addon-health
                 {"a" (entry :a) "b" (entry :b) "c" (entry :c) "d" (entry :d)
                  "throws" (entry :throws) "hangs" (entry :hangs)
                  "not-active" {:addon :b :state :registered}
                  "no-instance" {:addon nil :state :active}}
                 (fn [k] (case k
                           :throws (throw (ex-info "no health" {}))
                           :hangs  @hang
                           (healths k)))
                 200)]
    (deliver hang nil)
    (is (= {"a" {:status :ok :reason nil}
            "b" {:status :degraded :reason "why"}
            "c" {:status :degraded :reason ":some/keyword"}
            "d" {:status :down :reason "broke"}
            "throws" {:status :down :reason "its health check threw: no health"}
            "hangs" {:status :no-answer :reason nil}}
           read)
        "only active addons; one that throws or hangs is told apart from a healthy one")))

;;; ------------------------------------------------------------ seed state

(deftest the-seed-section-reports-each-state-with-its-fix
  (testing "seeded: no problem, no fix"
    (let [r (doctor/diagnose (facts :seed {:state :seeded :pack/version "2" :stored-versions ["2"]
                                           :missing [] :outdated [] :edited []}))]
      (is (= :seeded (get-in r [:seed :state])))
      (is (nil? (get-in r [:seed :fix])))
      (is (= #{} (ids r)))))
  (testing "not seeded names memory seed"
    (let [r (doctor/diagnose (facts :seed {:state :not-seeded :pack/version "2" :missing ["a" "b"]}))]
      (is (contains? (ids r) :seed-not-seeded))
      (is (str/includes? (get-in r [:seed :fix]) "memory seed"))
      (is (str/includes? (:fix (first (:problems r))) "memory seed"))))
  (testing "diverged names what differs and memory seed"
    (let [r (doctor/diagnose (facts :seed {:state :diverged :pack/version "3" :stored-versions ["2"]
                                           :missing ["seed-hive-guards"] :outdated ["seed-hive-tools-tour"]}))
          p (first (filter #(= :seed-diverged (:id %)) (:problems r)))]
      (is (some? p))
      (is (str/includes? (:what p) "seed-hive-guards"))
      (is (str/includes? (:what p) "seed-hive-tools-tour"))
      (is (str/includes? (:what p) "pack version 2"))
      (is (str/includes? (:fix p) "memory seed"))))
  (testing "store down names the store's error"
    (let [r (doctor/diagnose (facts :seed {:state :store-down :pack/version "2" :error "milvus: refused"}))
          p (first (filter #(= :seed-store-down (:id %)) (:problems r)))]
      (is (str/includes? (:what p) "milvus: refused"))
      (is (str/includes? (:fix p) "memory seed"))))
  (testing "no store configured"
    (is (contains? (ids (doctor/diagnose (facts :seed {:state :no-store}))) :no-memory-store)))
  (testing "no seed facts at all is reported as unknown, not a problem"
    (let [r (doctor/diagnose (facts :seed nil))]
      (is (= :unknown (get-in r [:seed :state])))
      (is (= #{} (ids r))))))

(deftest collect-seed-reads-the-store-through-its-ports
  (let [pack     (pack/load-pack pack/index-resource nil)
        seeded   (doto (mem-stub/->stub) (seed/seed! pack nil {}))
        collect  (fn [store-set? store]
                   (doctor/collect-seed (constantly store-set?) (constantly store)
                                        (constantly pack) seed/seed-state))]
    (is (= :not-seeded (:state (collect true (mem-stub/->stub)))))
    (is (= :seeded (:state (collect true seeded))))
    (is (= :store-down (:state (collect true (mem-stub/->observing (mem-stub/->stub) {:get-entry "down"})))))
    (is (= {:state :no-store} (collect false nil)))
    (testing "the whole doctor over an empty store: not seeded, fix memory seed"
      (let [r (doctor/diagnose (facts :seed (collect true (mem-stub/->stub))))]
        (is (contains? (ids r) :seed-not-seeded))
        (is (= "run `memory seed` (idempotent; `memory seed dry_run=true` shows what it writes)"
               (get-in r [:seed :fix])))))))
