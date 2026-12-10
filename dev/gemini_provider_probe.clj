;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(ns gemini-provider-probe
  "What does :gemini resolve to right now, and would a spawn on it be refused?

   Answers, without printing a token: the registry entry, the routing decision
   for a few model spellings, the credential source, and the preflight verdict
   the spawn boundary would reach. Nothing is sent and nothing is spent.

   Run it from a REPL, never from a shell -e
   (:guard/dev-ns-not-shell-clojure-eval):

     cider spawn, project_dir this repo, aliases [\"dev\"]
     cider eval  (require 'gemini-provider-probe) (gemini-provider-probe/-main)

   The same three layers it reads are the ones a spawn passes, so a `:refusal`
   of nil here means `agent spawn` with provider=gemini will get as far as the
   loop, and a refusal map is exactly what the spawn would answer.

   Both spellings exist because vendors-tables and the hive-agent router treat
   gemini and google as one vendor with two names; a probe that checked only
   one would hide an alias regression.

   Two names below are deliberately not the obvious ones:
     `gemini-keys` — a bare `keys` would shadow clojure.core/keys;
     `:invalid-reason` — `provider/validate-provider` returns NIL when valid
       and an error map otherwise, so a `:valid?` flag would read as the
       exact opposite of its own value."
  (:require [hive-mcp.agent.provider :as provider]
            [hive-mcp.agent.provider.policy :as policy]
            [hive-mcp.agent.provider.preflight :as preflight]
            [hive-mcp.agent.cider :as cider]))

;; Named `gemini-keys`, not `keys`: a bare `keys` shadows clojure.core/keys.
(def ^:private gemini-keys
  "Every registry key that means Gemini."
  [:gemini :google])

(def ^:private models
  "Spellings that must all land on the Gemini route: bare family, both reseller
   prefixes, and an explicit model id."
  ["gemini-2.5-pro" "google/gemini-2.5-pro" "gemini/gemini-2.5-flash" nil])

(defn entry-report
  "The registry entry of each key, plus whether it dispatches to the Gemini
   client. A missing key means the seed edit did not land. :invalid-reason is
   nil exactly when `validate-provider` accepted the key: it returns nil on
   success, so a `:valid?` flag would read as the opposite of its value."
  []
  (into {}
        (map (fn [k]
               (let [e (get (provider/effective-registry) k)]
                 [k {:present?       (some? e)
                     :dispatch       (:dispatch e)
                     :router-key     (cider/router-key k)
                     :invalid-reason (provider/validate-provider k)}])))
        gemini-keys))

(defn routing-report
  "Where each model spelling routes. Every :provider here must be :gemini
   (or nil for the nil model, which has no family to claim it)."
  [registry]
  (into {}
        (map (fn [m] [m (policy/subscription-route registry m)]))
        models))

(defn credential-report
  "The credential source the probe finds, and whether a spawn would be
   refused. :refusal nil is the healthy answer."
  [k]
  {:source  (preflight/gemini-credential-source)
   :refusal (preflight/refusal k)})

(defn -main
  "Print the whole picture for both keys."
  [& _]
  (let [registry (provider/effective-registry)
        report   {:entries     (entry-report)
                  :routing     (routing-report registry)
                  :credentials (into {} (map (fn [k] [k (credential-report k)])) gemini-keys)}]
    (doseq [[label value] report]
      (println (str label ":") (pr-str value)))
    report))
