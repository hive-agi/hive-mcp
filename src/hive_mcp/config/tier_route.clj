(ns hive-mcp.config.tier-route
  "Economy tiers as config: `tier=cheap` and `tier=frontier` each name an
   ordered CHAIN of routes, and a spawn takes the first route whose provider
   passes a credit preflight.

   CPPB:
     collect  `configured-chain` reads [:ling :tiers <tier>] from config.edn,
              else `shipped-chains`.
     promote  `choose-route` is pure: a chain and the preflight answers in,
              {:route :skipped} out.
     port     the preflight is a 1-arg fn route -> nil (usable) or a reason
              map. `default-preflight` composes the spawn-route slot's
              preflight (secret configured, a credit limit) with the
              `credit-exhausted` marker a provider 402 records for a TTL.
     boundary `choose!` runs the port, keeps the per-tier route state and
              calls the notify port ONCE when a tier falls through to its
              last entry (and once when it recovers), never per spawn.

   A route is a model string as `agent spawn` takes it: a bare alias
   (\"opus\"), a full id, or \"<provider>:<model>\"."
  (:require [clojure.string :as str]
            [hive-spi.agent.spawn-route.registry :as spawn-route]
            [hive-dsl.result :as r]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;;; ------------------------------------------------------------------ values

(def shipped-chains
  "Tier chains used when config.edn names none: cheap runs opus, frontier
   (review) runs claude-fable-5-2. Cheaper routes go IN FRONT in config, e.g.
     [:ling :tiers :cheap] [\"some-provider:cheap-model\"
                            \"another-provider:cheap-model\" \"opus\"]
   Each is skipped by the preflight while its provider is unconfigured,
   out of credit or under a recorded 402, and taken again once funded with
   no further change. They are not shipped here because a key-only provider
   exposes no balance probe: an unfunded key would pass until something
   records its 402."
  {:cheap    ["opus"]
   :frontier ["claude-fable-5-2"]})

(def config-path
  "Where an operator overrides a chain: [:ling :tiers <tier>]."
  [:ling :tiers])

(def Chain [:vector {:min 1} :string])

(def Skip
  [:map [:route :string] [:provider [:maybe :keyword]] [:reason :keyword]
   [:fix {:optional true} [:maybe :string]]])

(def Choice
  [:map [:route [:maybe :string]] [:skipped [:vector Skip]]
   [:fell-through? :boolean]])

(defn route-provider
  "The provider a route names by prefix (\"some-provider:x\" -> :some-provider),
   or nil for a bare model (its provider is resolved later, by the spawn's
   routing)."
  [route]
  (when (string? route)
    (when-let [[_ p] (re-matches #"([a-z][a-z0-9-]*):.+" route)]
      (keyword p))))

(m/=> route-provider [:=> [:cat :any] [:maybe :keyword]])

;;; ----------------------------------------------------------------- promote

(defn choose-route
  "Pure: the first route of CHAIN whose preflight answer is nil.
   ANSWERS maps route -> nil (usable) or a reason map {:error kw :fix str}.
   Every route before the chosen one is reported under :skipped with its
   reason. :fell-through? is true when the chosen route is the chain's last
   entry while earlier ones were skipped. No route passes -> :route nil."
  [chain answers]
  (loop [[route & more] chain skipped []]
    (cond
      (nil? route)
      {:route nil :skipped skipped :fell-through? false}

      (nil? (get answers route))
      {:route route :skipped skipped
       :fell-through? (and (empty? more) (seq skipped) true)}

      :else
      (let [{:keys [error fix]} (get answers route)]
        (recur more (conj skipped {:route route :provider (route-provider route)
                                   :reason (or error :preflight-refused)
                                   :fix fix}))))))

(m/=> choose-route [:=> [:cat Chain [:map-of :string [:maybe :map]]] Choice])

(defn ->chain
  "A configured chain value coerced to a vector of non-blank strings, or nil
   when it is not one (so the shipped chain applies)."
  [v]
  (let [v (cond (string? v) [v] (sequential? v) v :else nil)
        out (into [] (comp (map #(if (keyword? %) (name %) %))
                           (filter string?) (remove str/blank?)) v)]
    (when (seq out) out)))

(m/=> ->chain [:=> [:cat :any] [:maybe Chain]])

;;; ------------------------------------------------------- credit-exhausted marker

(def default-marker-ttl-ms
  "How long a recorded 402 (credit exhausted) skips its provider."
  (* 15 60 1000))

(defonce ^:private exhausted (atom {}))

(defn record-credit-exhausted!
  "Record that PROVIDER answered 402 (no credit) at NOW-MS: tier routing
   skips it until TTL-MS has passed. Called by whatever saw the 402."
  ([provider] (record-credit-exhausted! provider (System/currentTimeMillis)
                                        default-marker-ttl-ms))
  ([provider now-ms ttl-ms]
   (swap! exhausted assoc (keyword provider) (+ now-ms ttl-ms))))

(m/=> record-credit-exhausted!
  [:function
   [:=> [:cat [:or :keyword :string]] :map]
   [:=> [:cat [:or :keyword :string] :int :int] :map]])

(defn clear-credit-exhausted!
  "Drop the marker of PROVIDER, or every marker."
  ([] (reset! exhausted {}))
  ([provider] (swap! exhausted dissoc (keyword provider))))

(m/=> clear-credit-exhausted!
  [:function
   [:=> [:cat] :map]
   [:=> [:cat [:or :keyword :string]] :map]])

(defn marker-refusal
  "Pure over MARKERS (provider -> expires-ms): a refusal while PROVIDER's
   402 marker is live at NOW-MS, else nil."
  [markers provider now-ms]
  (when-let [until (and provider (get markers provider))]
    (when (< now-ms until)
      {:error :provider-credit-exhausted
       :fix   (str (name provider) " answered 402 (no credit); skipped for "
                   (quot (- until now-ms) 1000) "s more, or until funded")})))

(m/=> marker-refusal [:=> [:cat :map [:maybe :keyword] :int] [:maybe :map]])

;;; --------------------------------------------------------------- ports

(defn default-preflight
  "The production preflight port: route -> nil or reason map. A route with no
   provider prefix passes (subscription routes authenticate in their own
   client). A prefixed route fails on a live 402 marker, then on the
   spawn-route slot's preflight (asked through
   `hive-spi.agent.spawn-route.registry/preflight`, which resolves the
   installed router on every call: secret missing, key rejected, rate limit).
   Core names no vendor; with no router installed the Noop refuses nothing."
  [route]
  (when-let [provider (route-provider route)]
    (or (marker-refusal @exhausted provider (System/currentTimeMillis))
        (spawn-route/preflight (name provider)))))

(m/=> default-preflight [:=> [:cat :any] [:maybe :map]])

(defn- config-value
  [path]
  (r/rescue nil
    (when-let [getter (requiring-resolve 'hive-mcp.config.core/get-in-config)]
      (getter path))))

(def ling-default-path
  "Where the ling default lives: the route an unconfigured cheap tier runs."
  [:agent-defaults :ling])

(defn ling-default-route
  "Pure: the route string of a ling default {:provider p :model m}:
   \"p:m\", or m when no provider is named, nil when no model is."
  [{:keys [provider model]}]
  (let [txt (fn [v] (let [s (if (keyword? v) (name v) (some-> v str))]
                      (when-not (str/blank? s) (str/trim s))))
        p (txt provider) mdl (txt model)]
    (cond (and p mdl) (str p ":" mdl)
          mdl mdl)))

(m/=> ling-default-route [:=> [:cat [:maybe :map]] [:maybe :string]])

(defn chain-of
  "Pure: TIER's chain and where it came from, given the config values
   CONFIGURED ([:ling :tiers <tier>]) and LING-DEFAULT ([:agent-defaults
   :ling]). A configured chain wins. An unconfigured :cheap tier runs the
   ling default, the model an unnamed spawn runs (HIVE-FB-2 item 2): never
   a shipped premium route the operator did not choose. Else the shipped
   chain. Answers {:chain vec|nil :source :config|:ling-default|:shipped
   :path [..]}."
  [tier configured ling-default]
  (if-let [c (->chain configured)]
    {:chain c :source :config :path (conj config-path tier)}
    (if-let [d (and (= :cheap tier) (ling-default-route ling-default))]
      {:chain [d] :source :ling-default :path ling-default-path}
      {:chain (get shipped-chains tier) :source :shipped :path nil})))

(m/=> chain-of [:=> [:cat :keyword :any [:maybe :map]]
                [:map [:chain [:maybe Chain]] [:source :keyword] [:path [:maybe vector?]]]])

(defn configured-chain-source
  "TIER's chain and its source, read from live config (see `chain-of`)."
  [tier]
  (chain-of tier (config-value (conj config-path tier))
            (let [d (config-value ling-default-path)] (when (map? d) d))))

(m/=> configured-chain-source [:=> [:cat :keyword]
                               [:map [:chain [:maybe Chain]] [:source :keyword]
                                [:path [:maybe vector?]]]])

(defn configured-chain
  "The chain of TIER: config.edn [:ling :tiers <tier>], else for :cheap the
   ling default ([:agent-defaults :ling]), else the shipped one."
  [tier]
  (:chain (configured-chain-source tier)))

(m/=> configured-chain [:=> [:cat :keyword] [:maybe Chain]])

;;; ---------------------------------------------------------------- boundary

(defonce ^{:doc "tier -> last choice, for status surfaces."} route-state (atom {}))

(defn transition
  "Pure: the notification due when a tier moves from PREV to NEXT choice:
   :fell-through when it newly lands on its last entry, :recovered when it
   leaves it, else nil."
  [prev next]
  (let [was (boolean (:fell-through? prev)) now (boolean (:fell-through? next))]
    (cond (and now (not was)) :fell-through
          (and was (not now)) :recovered)))

(m/=> transition
  [:=> [:cat [:maybe :map] [:maybe :map]] [:maybe [:enum :fell-through :recovered]]])

(defn choose!
  "Choose the route of TIER. PORTS: {:chain vec (default configured-chain)
   :preflight fn (default default-preflight) :notify fn (event map -> any)
   :state atom (default route-state) :now-ms fn}. Answers the Choice plus
   :tier, :chain, :source (:config, :ling-default, :shipped or :given) and
   :path (the config path the chain was read from); notify is called only on
   a transition."
  ([tier] (choose! tier {}))
  ([tier {:keys [chain preflight notify state now-ms]
          :or {preflight default-preflight state route-state
               now-ms #(System/currentTimeMillis)}}]
   (let [{src :source path :path :as found}
         (if chain {:chain chain :source :given :path nil} (configured-chain-source tier))
         chain   (:chain found)
         answers (into {} (map (fn [rt] [rt (preflight rt)])) chain)
         choice  (cond-> (assoc (choose-route chain answers) :tier tier :chain chain
                                :source src :at-ms (now-ms))
                   path (assoc :path path))
         prev    (get @state tier)]
     (swap! state assoc tier choice)
     (when-let [ev (and notify (transition prev choice))]
       (r/rescue nil (notify {:event ev :tier tier :route (:route choice)
                              :skipped (:skipped choice)})))
     choice)))

(m/=> choose!
  [:function
   [:=> [:cat :keyword] :map]
   [:=> [:cat :keyword :map] :map]])

(defn status
  "Route state of every tier chosen so far, as data."
  []
  @route-state)

(m/=> status [:=> [:cat] :map])
