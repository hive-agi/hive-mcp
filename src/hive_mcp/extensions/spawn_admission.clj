(ns hive-mcp.extensions.spawn-admission
  "Spawn admission: the provider and model a spawn will ACTUALLY run are
   judged here, after every routing layer (tier chain, spawn-route slot,
   :spawn/opts-overlay contributors) and before any process starts
   (card 20261215161830-1fb55723, GUARD-ROUTE-PIN).

   Sits in the extensions segment beside `hive-mcp.extensions.effort`: it is
   a port over one host extension key and holds no policy of its own, so the
   kernel keeps it (the agent segment is a frozen extraction target).

   Core holds no model policy. A policy addon (hive-guard's model matrix)
   registers ONE fn under the host extension key `ext-key`:

     (admit route) -> nil              the route may run
                   -> refusal map      it may not; at least :message

   ROUTE is {:provider str|kw|nil :model str|nil :tier kw|nil
             :presets [str] :task str|nil :sessions [str] :source kw}.

   With nothing registered every route is admitted, so a host without the
   addon spawns as before. A registered admission that throws, or answers
   something that is neither nil nor a map, REFUSES (fail closed): a policy
   that could not judge must not let an unjudged model run.

   `admission-refusal` is the one function every spawn path calls at its last
   point before a process starts: `Ling.spawn!` (agent spawn, batch-spawn,
   dag, create-ling!) and the agent backend's ling-wave members, which reach
   the same key through the extension registry. A dry run calls it too."
  (:require [clojure.string :as str]
            [hive-mcp.extensions.registry :as ext]
            [hive-spi.agent.spawn-route.registry :as spawn-route]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ext-key
  "The host extension key the admission fn is registered under. hive-guard
   publishes it through its addon hooks; the agent backend's ling-wave reads
   it."
  :spawn/admission)

(def Route
  [:map
   [:provider {:optional true} [:maybe [:or :string :keyword]]]
   [:model {:optional true} [:maybe :string]]
   [:tier {:optional true} [:maybe :keyword]]
   [:presets {:optional true} [:maybe [:sequential :any]]]
   [:task {:optional true} [:maybe :string]]
   [:sessions {:optional true} [:maybe [:sequential :string]]]
   [:source {:optional true} [:maybe :keyword]]])

(def Refusal
  [:map [:success [:= false]] [:refused [:= true]] [:reason :string]
   [:message :string]])

(defn- provider-name [p]
  (cond (keyword? p) (name p) (some? p) (str p)))

(defn- route-label [{:keys [provider model]}]
  (str (or (provider-name provider) "?") ":" (or model "?")))

(defn ->refusal
  "The refusal map a spawn answers for ROUTE given the admission's ANSWER
   (a map). Always names the route; keeps every key the admission gave."
  [route answer]
  (merge {:success false
          :refused true
          :reason  "spawn-model-off-policy"
          :message (str "Spawn refused: " (route-label route)
                        " is outside the model policy.")}
         (dissoc answer :success :refused)
         {:success false :refused true
          :provider (provider-name (:provider route))
          :model (:model route)}))

(defn admission-refusal
  "nil when ROUTE may run, else the refusal map. ADMIT is the admission fn
   (default: the one registered under `ext-key`, nil when none)."
  ([route] (admission-refusal route (ext/get-extension ext-key)))
  ([route admit]
   (when admit
     (let [answer (try (admit route)
                       (catch Throwable t
                         {:reason  "spawn-admission-failed"
                          :message (str "Spawn refused: the spawn admission check failed ("
                                        (ex-message t) ") while judging "
                                        (route-label route) ", so nothing runs.")}))]
       (cond
         (nil? answer) nil
         (map? answer) (->refusal route answer)
         :else (->refusal route {:reason "spawn-admission-failed"
                                 :message (str "Spawn refused: the spawn admission check answered "
                                               (pr-str answer) " for " (route-label route)
                                               ", which is not a verdict.")}))))))

(defn admit!
  "Throw ex-info carrying :spawn/refusal when ROUTE is refused, else nil."
  ([route] (admit! route (ext/get-extension ext-key)))
  ([route admit]
   (when-let [refusal (admission-refusal route admit)]
     (throw (ex-info (:message refusal) {:spawn/refusal refusal})))))

(defn- blank->nil [v]
  (when-not (str/blank? (some-> v provider-name)) v))

(defn default-route
  "The provider and model the agent backend runs when a spawn names neither:
   the default the hive-spi spawn-route slot answers for an empty request
   ({:provider str|nil :model str|nil}). Both nil when no router is installed
   or it refuses. A plain `agent spawn` with no model and no
   [:agent-defaults :ling] runs THIS, so this is what admission judges
   (GUARD-ROUTE-PIN finding 4)."
  []
  (let [res (try (spawn-route/route-spawn {}) (catch Throwable _ nil))]
    (if-let [ok (:ok res)]
      {:provider (blank->nil (:provider ok)) :model (blank->nil (:model ok))}
      {:provider nil :model nil})))

(defn- resolved-route
  "PROVIDER and MODEL as the backend will run them. A route naming neither
   takes the backend's own default (`default-route`), so admission never
   judges an empty route that is not what runs. A route naming one of them
   is left as named: the backend resolves the other from it.
   DEFAULT is the 0-arg `default-route` port."
  [provider model default]
  (if (or (blank->nil provider) (blank->nil model))
    {:provider (blank->nil provider) :model (blank->nil model)}
    (default)))

(def ^:dynamic *default-route*
  "0-arg port answering the backend default route. Rebound by tests."
  default-route)

(defn route-of
  "The admission route of a Ling spawn: the routed OPTS over LING. With no
   provider and no model anywhere, the backend's default route
   (`*default-route*`), because that is what the spawn runs.

   NIL ROUTE: when even the backend names no default (no router installed),
   :provider and :model are nil. An admission reads that as \"the host could
   not say what runs\"; hive-guard refuses it as unknown-provider (fail
   closed), so a host with hive-guard mounted needs the agent backend's
   router installed, which the agent backend does at initialize!."
  [ling opts]
  (let [req (:spawn/request opts)
        tier (some-> (or (:tier opts) (:tier req)) name str/lower-case keyword)
        {:keys [provider model]} (resolved-route (or (:provider opts) (:provider ling))
                                                 (or (:model opts) (:model ling))
                                                 *default-route*)]
    (cond-> {:provider provider
             :model    model
             :presets  (vec (or (:presets opts) (:presets ling) []))
             :sessions (vec (distinct (filter #(and (string? %) (not (str/blank? %)))
                                              [(:spawned-by opts) (:parent opts)])))
             :source   (if (:router/choice opts) :router :spawn)}
      tier (assoc :tier tier)
      (string? (:task opts)) (assoc :task (:task opts)))))

(m/=> ->refusal [:=> [:cat :map :map] Refusal])
(m/=> admission-refusal [:function
                         [:=> [:cat :map] [:maybe Refusal]]
                         [:=> [:cat :map [:maybe ifn?]] [:maybe Refusal]]])
(m/=> admit! [:function [:=> [:cat :map] :nil] [:=> [:cat :map [:maybe ifn?]] :nil]])
(m/=> route-of [:=> [:cat :any [:maybe :map]] Route])
(m/=> default-route [:=> [:cat] [:map [:provider [:maybe :string]] [:model [:maybe :string]]]])
