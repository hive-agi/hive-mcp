(ns hive-mcp.config.doctor
  "`config doctor`: one read-only call that says how THIS machine's hive is
   set up and what is wrong with it, each problem with a one-line fix.

   Why it exists (HIVE-FB-5): a new user's agent read a config-dependent
   setup from fixed text and guessed wrong. Skills are fixed text and configs
   differ per machine, so the skill teaches the method and this answers the
   facts.

   CPPB:
     collect   `collect-facts` reads the live registries, config, env and
               vessels through soft lookups. It never prints a secret value:
               a credential is reduced to WHERE it would come from
               (:config :pass-ref :env :pass-store) or :absent.
     promote   `diagnose` is pure: a Facts map in, the report out. Tests
               drive it with stub facts.
     boundary  `doctor` = (diagnose (collect-facts)).

   Hive needs no editor. Emacs, Vim and VS Code are vessels: only vessel
   features (vterm/claude spawn modes, Emacs-routed adapters) need one, and
   the report flags any default that silently does."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;;; ------------------------------------------------------------------ values

(def config-paths
  "The config.edn paths the doctor reports as the deciders."
  {:ling-default-spawn-mode [:ling :default-spawn-mode]
   :headless-default-backend [:headless :default-backend]
   :tiers                    [:ling :tiers]
   :spawn-chain              [:transports :spawn :chain]
   :git-editor-chain         [:transports :git-editor :chain]
   :repl-chain               [:transports :repl :chain]
   :secrets                  [:secrets]
   :llm-providers            [:llm-providers]})

(def env-vars
  "Environment overrides that sit between config.edn and the shipped value."
  {:ling-default-spawn-mode  "HIVE_LING_DEFAULT_SPAWN_MODE"
   :headless-default-backend "HIVE_HEADLESS_DEFAULT_BACKEND"})

(def editor-adapters
  "Transport adapters that run through an editor vessel."
  #{:emacs :emacs-cider :vterm :claude})

(def editor-free-alternative
  "For each port whose adapter may need an editor, the verb that does not."
  {:spawn      "agent spawn spawn_mode=headless (an OS subprocess)"
   :git-editor "the git tool on its :hive-git adapter (plain git), or `git` in a shell"
   :repl       "an nREPL you start yourself (clojure -M:dev-repl) on a free port"
   :delivery   "nats-inbox / headless-ling delivery"})

(def problem-catalog
  "Every problem the doctor can report: the symptom a user sees, and the fix.
   The hive skill's symptom table is GENERATED from this map, so a new
   problem shows up in the skill at the next `bb skill:gen`."
  (sorted-map
   :addon-degraded
   {:symptom "an addon is mounted, and part of what it does is off"
    :fix     "act on the reason `config doctor` gives; `hot lifecycle` lists the mounted addons"}
   :addon-silent
   {:symptom "an addon is mounted and its tools hang"
    :fix     "check the process or service behind the addon, then remount it"}
   :no-backends
   {:symptom "agent spawn fails: no headless backend can serve"
    :fix     "activate an addon that contributes a headless backend (`hot lifecycle` lists them), then rerun config doctor"}
   :backend-no-providers
   {:symptom "a backend is mounted but never chosen for a provider"
    :fix     "name it in config.edn [:headless :default-backend], or have its addon declare :provides"}
   :configured-backend-missing
   {:symptom "spawn refused with :spawn/backend-unavailable"
    :fix     "remount the addon that contributes it, or set [:headless :default-backend] :auto"}
   :no-credentials
   {:symptom "every keyed provider is refused; only subscription (OAuth) models run"
    :fix     "set the provider's env var, or `config set secrets.<key> pass:<path>`"}
   :tier-keyless
   {:symptom "tier=cheap or tier=frontier skips a route, or falls through to its last entry"
    :fix     "give that provider a credential, or drop the route from config.edn [:ling :tiers <tier>]"}
   :tier-unknown-provider
   {:symptom "a tier route names a provider hive does not know"
    :fix     "fix the route's provider prefix, or add the provider under config.edn [:llm-providers]"}
   :tier-no-route
   {:symptom "tier spawn refused: no route of the chain passes"
    :fix     "give one route's provider a credential, or end the chain with a subscription model (e.g. \"opus\")"}
   :default-spawn-needs-editor
   {:symptom "a spawn with no spawn_mode hangs or is refused when no Emacs runs"
    :fix     "`config set ling.default-spawn-mode :headless`, or start emacs --daemon"}
   :spawn-chain-editor-only
   {:symptom "every spawn without spawn_mode is refused while no editor runs"
    :fix     "put :headless first in config.edn [:transports :spawn :chain]"}
   :port-editor-only
   {:symptom "a tool's verbs fail with no editor attached"
    :fix     "add the editor-free adapter to that port's [:transports <port> :chain]"}
   :port-no-adapter
   {:symptom "a verb answers that its transport chain is exhausted, every adapter unregistered"
    :fix     "read the log for `transport adapters of <port> did not load` and repair that namespace, or load the addon that provides the adapter; `events transport-status` lists them"}
   :matrix-invalid
   {:symptom "every spawn asks the operator (spawn-model guard: matrix-invalid)"
    :fix     "fix ~/.config/hive-mcp/model-matrix.edn so it reads and validates"}
   :matrix-stale
   {:symptom "every spawn asks the operator (spawn-model guard: matrix stale)"
    :fix     "review the model matrix and bump :matrix/updated-at"}
   :seed-not-seeded
   {:symptom "catchup and memory search return nothing about how hive works"
    :fix     "run `memory seed` (idempotent; `memory seed dry_run=true` shows what it writes)"}
   :seed-diverged
   {:symptom "memory holds an older or partial copy of hive's shipped guidance"
    :fix     "run `memory seed`: it adds what is missing and updates untouched entries, keeping your edits and tags"}
   :seed-store-down
   {:symptom "memory seed and catchup fail: the memory store does not answer"
    :fix     "start the memory store (e.g. Milvus), then run `memory seed`"}
   :no-memory-store
   {:symptom "memory commands answer that no store is configured"
    :fix     "configure a memory backend in config.edn, restart hive-mcp, then run `memory seed`"}))

;;; ----------------------------------------------------------------- schemas

(def CredSource [:enum :config :pass-ref :env :pass-store :absent :oauth])

(def AddonHealth
  "What one active addon says of itself. :no-answer is a health check that did
   not come back in time."
  [:map
   [:status [:enum :ok :degraded :down :no-answer]]
   [:reason {:optional true} [:maybe :string]]])

(def Facts
  [:map
   [:config :map]
   [:env {:optional true} [:map-of :string [:maybe :string]]]
   [:backends [:map-of :keyword :map]]
   [:providers [:map-of :keyword :map]]
   [:credentials [:map-of :keyword CredSource]]
   [:spawn-modes [:map-of :keyword :map]]
   [:transports [:map-of :keyword :map]]
   [:shipped-tiers [:map-of :keyword [:vector :string]]]
   [:editor {:optional true} [:map [:emacs-up? :boolean] [:vessels [:vector :any]]
                              [:editor-services {:optional true} [:vector :any]]]]
   [:matrix {:optional true} [:maybe :map]]
   ;; hive-mcp.transport.adapters/unserved-ports over the live registry.
   [:unserved {:optional true}
    [:maybe [:sequential [:map [:port :keyword] [:chain [:vector :keyword]]
                          [:registered [:vector :keyword]]]]]]
   [:addons {:optional true} [:map-of :string AddonHealth]]
   ;; hive-mcp.memory.seed/seed-state, or {:state :no-store} when no memory
   ;; store is configured; absent when the seed namespace is not loadable.
   [:seed {:optional true} [:maybe [:map [:state :keyword]]]]])

;;; ----------------------------------------------------------------- promote

(defn- problem [id what]
  (merge {:id id :what what} (select-keys (get problem-catalog id) [:fix])))

(defn- path-str [p] (str "config.edn " (pr-str p)))

(defn decide
  "Pure three-tier precedence: {:value v :decided-by s}. CONFIG-V wins, then
   ENV-V under ENV-NAME, then SHIPPED. COERCE turns a raw value into the
   value or nil (so a blank/garbled value falls through, as the readers do)."
  [coerce path config-v env-name env-v shipped]
  (if-let [v (coerce config-v)]
    {:value v :decided-by (path-str path)}
    (if-let [v (coerce env-v)]
      {:value v :decided-by (str "env " env-name)}
      {:value shipped :decided-by "shipped default"})))

(defn- ->kw [v]
  (cond (keyword? v) v
        (and (string? v) (not (str/blank? v)))
        (keyword (str/replace (str/trim v) #"^:" ""))
        :else nil))

(defn- route-provider [route]
  (when (string? route)
    (some-> (re-matches #"([a-z][a-z0-9-]*):.+" route) second keyword)))

(defn- ->chain [v]
  (let [v (cond (string? v) [v] (sequential? v) v :else nil)
        out (into [] (comp (map #(if (keyword? %) (name %) %))
                           (filter string?) (remove str/blank?)) v)]
    (when (seq out) out)))

(defn credential-of
  "Pure: how PROVIDER would authenticate. :oauth for a provider with no
   :secret-key (a subscription client logs in on its own), else the
   credential source of its secret key, :absent when none supplies it."
  [{:keys [providers credentials]} provider]
  (let [entry (get providers provider)]
    (cond
      (nil? entry)               :unknown
      (nil? (:secret-key entry)) :oauth
      :else                      (get credentials (:secret-key entry) :absent))))

(defn- usable? [cred] (contains? #{:oauth :config :pass-ref :env :pass-store} cred))

(defn backends-report
  "Pure: each mounted backend with the providers it declares."
  [{:keys [backends]}]
  (->> backends
       (map (fn [[id {:keys [provides priority]}]]
              {:id id :provides (vec (sort (or provides #{}))) :priority (or priority 0)}))
       (sort-by (juxt (comp - :priority) :id))
       vec))

(defn providers-report
  "Pure: each provider, its credential source (never a value) and the
   backends that declare it."
  [{:keys [providers backends] :as facts}]
  (->> (keys providers)
       sort
       (mapv (fn [p]
               {:id p
                :credential (credential-of facts p)
                :secret-key (get-in providers [p :secret-key])
                :served-by (vec (sort (keep (fn [[b {:keys [provides]}]]
                                              (when (contains? (set provides) p) b))
                                            backends)))}))))

(defn- best-backend [backends provider]
  (->> backends
       (filter (fn [[_ m]] (or (nil? provider) (contains? (set (:provides m)) provider))))
       (sort-by (fn [[id m]] [(- (or (:priority m) 0)) id]))
       ffirst))

(defn spawn-report
  "Pure: what a spawn with no spawn_mode resolves to, and who decided.
   :tool-chain is the agent tool's path ([:transports :spawn :chain]);
   :ling-default is the ling layer's default ([:ling :default-spawn-mode]);
   :backend is what the abstract :headless mode resolves to."
  [{:keys [config env backends spawn-modes transports editor]}]
  (let [emacs-up?   (boolean (:emacs-up? editor))
        needs?      (fn [mode] (boolean (get-in spawn-modes [mode :requires-emacs?])))
        chain-cfg   (->chain (get-in config (:spawn-chain config-paths)))
        chain       (mapv keyword (or chain-cfg (map name (get-in transports [:spawn :chain]))))
        usable      (first (filter #(and (contains? spawn-modes %)
                                         (or emacs-up? (not (needs? %))))
                                   chain))
        ling        (decide ->kw (:ling-default-spawn-mode config-paths)
                            (get-in config (:ling-default-spawn-mode config-paths))
                            (:ling-default-spawn-mode env-vars)
                            (get env (:ling-default-spawn-mode env-vars)) :headless)
        backend-cfg (decide ->kw (:headless-default-backend config-paths)
                            (get-in config (:headless-default-backend config-paths))
                            (:headless-default-backend env-vars)
                            (get env (:headless-default-backend env-vars)) :auto)
        configured  (:value backend-cfg)
        backend     (if (and (not= :auto configured) (contains? backends configured))
                      {:value configured :decided-by (:decided-by backend-cfg)}
                      {:value (best-backend backends nil)
                       :decided-by (str "highest-priority mounted backend"
                                        (when (not= :auto configured)
                                          (str " (configured " configured " is not mounted)")))})]
    {:tool-chain   {:chain chain
                    :decided-by (if chain-cfg (path-str (:spawn-chain config-paths)) "shipped default")
                    :resolves-to usable}
     :ling-default (assoc ling :needs-editor? (needs? (:value ling)))
     :backend      (assoc backend :configured configured)}))

(defn tiers-report
  "Pure: each tier's chain, who decided it, and the route a spawn takes now,
   judged on credentials alone (a live 402 marker is the spawn's business)."
  [{:keys [config shipped-tiers providers] :as facts}]
  (->> (keys shipped-tiers)
       (into (sort (keys (get-in config (:tiers config-paths)))))
       distinct sort
       (mapv (fn [tier]
               (let [cfg   (->chain (get-in config (conj (:tiers config-paths) tier)))
                     chain (or cfg (get shipped-tiers tier))
                     steps (mapv (fn [route]
                                   (let [p (route-provider route)]
                                     {:route route :provider p
                                      :credential (cond (nil? p) :oauth
                                                        (not (contains? providers p)) :unknown
                                                        :else (credential-of facts p))}))
                                 chain)
                     taken (first (filter (comp usable? :credential) steps))]
                 {:tier tier
                  :chain chain
                  :decided-by (if cfg (path-str (conj (:tiers config-paths) tier)) "shipped default")
                  :routes steps
                  :resolves-to (:route taken)})))))

(defn editor-report
  "Pure: attached vessels and every transport port whose chain needs one."
  [{:keys [editor transports spawn-modes config]}]
  (let [needs (fn [port a] (or (contains? editor-adapters a)
                               (and (= port :spawn) (get-in spawn-modes [a :requires-emacs?]))))]
    {:emacs-daemon (if (:emacs-up? editor) :running :not-running)
     :vessels (vec (sort (map str (:vessels editor))))
     :editor-services (vec (sort (map str (:editor-services editor))))
     :ports (->> transports
                 (keep (fn [[port {:keys [chain]}]]
                         (let [chain (mapv keyword (or (->chain (get-in config [:transports port :chain]))
                                                       (map name chain)))
                               ed (filterv #(needs port %) chain)]
                           (when (seq ed)
                             {:port port :chain chain :editor-adapters ed
                              :editor-only? (= (count ed) (count chain))
                              :editor-free (get editor-free-alternative port)}))))
                 (sort-by :port) vec)}))

(defn addons-report
  "Pure: how many active addons were asked for their health, and each one that
   is not well, with the reason it gives."
  [addons]
  {:checked   (count addons)
   :unhealthy (->> addons
                   (remove (comp #{:ok} :status val))
                   (sort-by key)
                   (mapv (fn [[id {:keys [status reason]}]]
                           {:id id :status status :reason reason})))})

(defn addon-problems
  "Pure: one problem per addon of `addons-report` that is not well."
  [{:keys [unhealthy]}]
  (mapv (fn [{:keys [id status reason]}]
          (if (= :no-answer status)
            (problem :addon-silent (str "addon " id " did not answer its health check"))
            (problem :addon-degraded
                     (str "addon " id " is " (name status)
                          (if reason (str ": " reason) "; it gives no reason")))))
        unhealthy))

(defn seed-report
  "Pure: the seed section of the report: where memory stands against the
   shipped seed pack, and the command that fixes it. SEED is the Facts
   :seed value (nil when it could not be read)."
  [seed]
  (if (nil? seed)
    {:state :unknown :note "the seed pack namespace is not loadable; nothing to compare"}
    (let [st (:state seed)]
      (cond-> (select-keys seed [:state :pack/version :stored-versions :missing :outdated :edited :error])
        (#{:not-seeded :diverged :store-down :no-store} st)
        (assoc :fix (get-in problem-catalog [(case st
                                               :not-seeded :seed-not-seeded
                                               :diverged   :seed-diverged
                                               :store-down :seed-store-down
                                               :no-store   :no-memory-store)
                                              :fix]))))))

(defn seed-problems
  "Pure: the problem SEED (Facts :seed) raises, if any."
  [seed]
  (case (:state seed)
    :not-seeded [(problem :seed-not-seeded
                          (str "memory holds none of the shipped seed pack v" (:pack/version seed)))]
    :diverged   [(problem :seed-diverged
                          (str "the seed pack v" (:pack/version seed) " differs from memory"
                               (when (seq (:missing seed)) (str "; missing: " (str/join ", " (:missing seed))))
                               (when (seq (:outdated seed)) (str "; older text: " (str/join ", " (:outdated seed))))
                               (when (seq (:stored-versions seed))
                                 (str "; memory holds pack version " (str/join ", " (:stored-versions seed))))))]
    :store-down [(problem :seed-store-down
                          (str "the memory store did not answer the seed check: " (:error seed)))]
    :no-store   [(problem :no-memory-store "no memory store is configured, so nothing is seeded")]
    []))

(defn problems
  "Pure: every problem found in the report sections, each with its fix."
  [{:keys [backends matrix editor seed unserved]}
   {:keys [spawn tiers editor-view providers-view addons-view]}]
  (let [emacs-up? (boolean (:emacs-up? editor))
        configured (get-in spawn [:backend :configured])]
    (vec
     (concat
      (when (empty? backends)
        [(problem :no-backends "no headless backend is mounted")])
      (for [[id m] (sort-by key backends) :when (empty? (:provides m))]
        (problem :backend-no-providers (str "backend " id " declares no providers")))
      (when (and (keyword? configured) (not= :auto configured) (not (contains? backends configured)))
        [(problem :configured-backend-missing
                  (str "[:headless :default-backend] is " configured ", which is not mounted"))])
      (let [keyed (filter :secret-key providers-view)]
        (when (and (seq keyed) (not-any? (comp usable? :credential) keyed))
          [(problem :no-credentials
                    (str "no keyed provider has a credential: "
                         (str/join ", " (map (comp name :id) keyed))))]))
      (for [{:keys [tier routes resolves-to]} tiers
            {:keys [route provider credential]} routes
            :when (#{:absent :unknown} credential)]
        (problem (if (= :unknown credential) :tier-unknown-provider :tier-keyless)
                 (str "tier " (name tier) " route " route " -> provider " (name provider)
                      (if (= :unknown credential) " is unknown" " has no credential")
                      (when resolves-to (str "; spawns take " resolves-to " instead")))))
      (for [{:keys [tier resolves-to]} tiers :when (nil? resolves-to)]
        (problem :tier-no-route (str "tier " (name tier) " has no usable route")))
      (when (and (get-in spawn [:ling-default :needs-editor?]) (not emacs-up?))
        [(problem :default-spawn-needs-editor
                  (str "default spawn mode " (get-in spawn [:ling-default :value])
                       " (" (get-in spawn [:ling-default :decided-by]) ") needs Emacs, and no daemon answers"))])
      (when (and (nil? (get-in spawn [:tool-chain :resolves-to])) (not emacs-up?))
        [(problem :spawn-chain-editor-only
                  (str "no mode of the spawn chain " (pr-str (get-in spawn [:tool-chain :chain]))
                       " runs without an editor"))])
      (for [{:keys [port chain editor-only?]} (:ports editor-view)
            :when (and editor-only? (not= port :spawn))]
        (problem :port-editor-only (str "[:transports " port " :chain] " (pr-str chain)
                                        " has only editor adapters")))
      (for [{:keys [port chain registered]} unserved]
        (problem :port-no-adapter
                 (str "[:transports " port " :chain] " (pr-str chain) " has "
                      (if (seq registered)
                        (str "only " (pr-str registered) " registered, which need an editor, and none runs")
                        "no registered adapter"))))
      (when (:invalid matrix)
        [(problem :matrix-invalid "the model matrix does not read or validate")])
      (when (:stale? matrix)
        [(problem :matrix-stale (str "the model matrix is " (:age-days matrix) " days old"))])
      (seed-problems seed)
      (addon-problems addons-view)))))

(defn diagnose
  "Pure: the doctor report for FACTS."
  [facts]
  (let [providers-view (providers-report facts)
        spawn          (spawn-report facts)
        tiers          (tiers-report facts)
        editor-view    (editor-report facts)
        addons-view    (addons-report (:addons facts))]
    {:backends    (backends-report facts)
     :providers   providers-view
     :spawn       spawn
     :tiers       tiers
     :editor      editor-view
     :matrix      (:matrix facts)
     :seed        (seed-report (:seed facts))
     :addons      addons-view
     :problems    (problems facts {:spawn spawn :tiers tiers :editor-view editor-view
                                   :providers-view providers-view
                                   :addons-view addons-view})
     :note        (str "Hive runs headless with no editor. Only vessel features "
                       "(vterm/claude spawn modes, Emacs-routed adapters) need one. "
                       "Credentials show their source only, never a value.")}))

(m/=> diagnose [:=> [:cat Facts] :map])

;;; ----------------------------------------------------------------- collect

(defn- soft [sym & args]
  (r/rescue nil (when-let [f (requiring-resolve sym)] (apply f args))))

(defn- soft-val
  "The value of the var SYM, or nil when its namespace is absent."
  [sym]
  (r/rescue nil (some-> (requiring-resolve sym) deref)))

(defn- pass-store-dir []
  (or (not-empty (System/getenv "PASSWORD_STORE_DIR"))
      (str (System/getProperty "user.home") "/.password-store")))

(defn credential-source
  "Where SECRET-KEY would come from, read without resolving or printing it.
   RAW is the declared :secrets map; ENV-NAME and PASS-PATH come from the
   secret registry (PASS-PATH may be nil). Checking the pass store looks for
   the .gpg file only; nothing is decrypted."
  [raw secret-key env-name pass-path getenv pass-exists?]
  (let [v (get raw secret-key)]
    (cond
      (and (string? v) (str/starts-with? v "pass:")) :pass-ref
      (and (some? v) (not (str/blank? (str v))))     :config
      (and env-name (not (str/blank? (getenv env-name)))) :env
      (and pass-path (pass-exists? pass-path))       :pass-store
      :else                                          :absent)))

(defn- collect-credentials [config providers]
  (let [registry (or (soft-val 'hive-mcp.config.secrets/secret-registry) {})
        raw      (or (get config :secrets) {})
        keys*    (into (set (keep :secret-key (vals providers))) (filter keyword? (keys raw)))
        exists?  (fn [p] (.isFile (io/file (pass-store-dir) (str p ".gpg"))))]
    (into {} (for [k keys*]
               (let [[env-name pass-path] (get registry k)]
                 [k (credential-source raw k
                                       (or env-name (soft 'hive-mcp.config.secrets/env-var-for k))
                                       pass-path #(System/getenv %) exists?)])))))

(defn- collect-matrix []
  (let [res (soft 'hive-guard.spawn-model.matrix/load-matrix)
        path (soft 'hive-guard.spawn-model.matrix/default-overlay-path)]
    (cond
      (nil? res) {:available? false :note "hive-guard not mounted; no model matrix to read"}
      (:invalid res) {:available? true :invalid true :overlay path}
      :else (let [mx (:matrix res) now (System/currentTimeMillis)]
              {:available? true
               :version (:matrix/version mx)
               :overlay path
               :overlay-present? (boolean (and path (.isFile (io/file path))))
               :age-days (soft 'hive-guard.spawn-model.matrix/age-days mx now)
               :stale? (boolean (soft 'hive-guard.spawn-model.matrix/stale? mx now))}))))

(defn collect-seed
  "Where the memory store stands against the shipped seed pack, read-only:
   hive-mcp.memory.seed/seed-state over the active store, {:state :no-store}
   when none is configured, nil when the seed namespaces are not loadable.
   STORE-SET?, GET-STORE, LOAD-PACK and SEED-STATE default to the live ones."
  ([] (r/rescue nil
        (collect-seed (requiring-resolve 'hive-mcp.protocols.memory/store-set?)
                      (requiring-resolve 'hive-mcp.protocols.memory/get-store)
                      (requiring-resolve 'hive-mcp.memory.seed.pack/load-pack)
                      (requiring-resolve 'hive-mcp.memory.seed/seed-state))))
  ([store-set? get-store load-pack seed-state]
   (r/rescue nil
     (if-not (store-set?)
       {:state :no-store}
       (seed-state (get-store) (load-pack))))))

(def ^:private health-timeout-ms
  "How long the whole doctor waits for the addons' health checks."
  3000)

(defn- health-of
  "One addon's answer as an AddonHealth."
  [health-fn addon]
  (let [res (r/try-effect-throwable* :addon/health-threw (health-fn addon))]
    (if (r/ok? res)
      (let [{:keys [status details]} (:ok res)
            reason (when (map? details) (some details [:reason :problem :error]))]
        {:status (or (#{:ok :degraded :down} status) :down)
         :reason (some-> reason str)})
      {:status :down :reason (str "its health check threw: " (:message res))})))

(defn collect-addon-health
  "The health of every active addon of ENTRIES (addon id to registry entry),
   asked at the same time through HEALTH-FN. All answers share one deadline of
   TIMEOUT-MS, so an addon that hangs costs the doctor that long at most."
  [entries health-fn timeout-ms]
  (let [asked    (into [] (keep (fn [[id {:keys [addon state]}]]
                                  (when (and addon (= :active state))
                                    [(str id) (future (health-of health-fn addon))])))
                       entries)
        deadline (+ (System/nanoTime) (* 1000000 timeout-ms))]
    (into {}
          (map (fn [[id answer]]
                 ;; A late check is left to end by itself: an interrupt can
                 ;; close a channel the addon still needs.
                 (let [left (max 0 (quot (- deadline (System/nanoTime)) 1000000))]
                   [id (deref answer left {:status :no-answer :reason nil})])))
          asked)))

(defn- live-addon-health []
  (let [entries (for [{:keys [name]} (soft 'hive-mcp.addons.core/list-addons)]
                  [name (soft 'hive-mcp.addons.core/get-addon-entry name)])]
    (or (r/rescue nil
                  (collect-addon-health entries
                                        (requiring-resolve 'hive-addon.protocol/health)
                                        health-timeout-ms))
        {})))

(defn collect-facts
  "The live Facts. Read-only: no config write, no secret resolution."
  []
  (let [config    (or (soft 'hive-mcp.config.core/get-global-config) {})
        providers (or (soft 'hive-mcp.agent.provider/effective-registry) {})
        ids       (or (soft 'hive-mcp.agent.ling.headless-registry/registered-headless) #{})
        backends  (into {} (for [id ids]
                             [id (or (soft 'hive-mcp.agent.ling.headless-registry/headless-metadata id) {})]))
        transports (or (soft-val 'hive-mcp.config.merge/default-transports) {})
        emacs-up?  (boolean (soft 'hive-mcp.emacs-ext.client/emacs-running?))]
    {:config      config
     :env         (into {} (map (fn [n] [n (System/getenv n)])) (vals env-vars))
     :backends    backends
     :providers   providers
     :credentials (collect-credentials config providers)
     :spawn-modes (or (soft 'hive-spi.swarm.spawn-modes/registry) {})
     :transports  (dissoc transports :defaults)
     :shipped-tiers (or (soft-val 'hive-mcp.config.tier-route/shipped-chains) {})
     :unserved    (soft 'hive-mcp.transport.adapters/unserved-ports
                        (soft 'hive-mcp.transport.registry/status) editor-adapters emacs-up?)
     :editor      {:emacs-up? emacs-up?
                   :vessels (vec (keep #(soft 'hive-mcp.protocols.vessel/vessel-id %)
                                       (soft 'hive-mcp.protocols.vessel/get-vessels)))
                   :editor-services (vec (keys (soft 'hive-spi.editor.services/registered)))}
     :matrix      (collect-matrix)
     :addons      (live-addon-health)
     :seed        (collect-seed)}))

(defn doctor
  "The doctor report for this process."
  []
  (diagnose (collect-facts)))

;;; --------------------------------------------------------------- contracts

(def ^:private Report [:map [:problems [:vector :map]]])

(m/=> decide [:=> [:cat ifn? [:vector :keyword] :any :string :any :any]
              [:map [:value :any] [:decided-by :string]]])
(m/=> credential-of [:=> [:cat :map :keyword] :keyword])
(m/=> backends-report [:=> [:cat :map] [:vector :map]])
(m/=> providers-report [:=> [:cat :map] [:vector :map]])
(m/=> spawn-report [:=> [:cat :map] [:map [:tool-chain :map] [:ling-default :map] [:backend :map]]])
(m/=> tiers-report [:=> [:cat :map] [:vector :map]])
(m/=> editor-report [:=> [:cat :map] [:map [:emacs-daemon [:enum :running :not-running]]
                                       [:vessels [:vector :string]] [:ports [:vector :map]]]])
(m/=> problems [:=> [:cat :map :map] [:vector [:map [:id :keyword] [:what :string]]]])
(m/=> credential-source [:=> [:cat [:maybe :map] :keyword [:maybe :string] [:maybe :string] ifn? ifn?]
                         CredSource])
(m/=> collect-facts [:=> [:cat] :map])
(m/=> collect-addon-health [:=> [:cat seqable? ifn? nat-int?]
                            [:map-of :string AddonHealth]])
(m/=> addons-report [:=> [:cat [:maybe [:map-of :string AddonHealth]]]
                     [:map [:checked nat-int?] [:unhealthy [:vector :map]]]])
(m/=> addon-problems [:=> [:cat :map] [:vector [:map [:id :keyword] [:what :string]]]])
(m/=> seed-report [:=> [:cat [:maybe [:map [:state :keyword]]]] [:map [:state :keyword]]])
(m/=> seed-problems [:=> [:cat [:maybe :map]] [:vector [:map [:id :keyword] [:what :string]]]])
(m/=> collect-seed [:function
                    [:=> [:cat] [:maybe [:map [:state :keyword]]]]
                    [:=> [:cat ifn? ifn? ifn? ifn?] [:maybe [:map [:state :keyword]]]]])
(m/=> doctor [:=> [:cat] Report])
