(ns hive-mcp.agent.provider.preflight
  "Provider BOUNDARY for spawn preflight: can the resolved provider be called
   right now?

   Composes the pipeline (`hive-mcp.agent.provider`) with one network read per
   provider that declares an :auth-probe. The probe kinds are an open set:
   `probe-credential` dispatches on the probe's :kind, and a provider without
   a probe is only checked for a configured secret.

   `*http-get*` is the transport seam: (fn [url headers timeout-ms]) ->
   {:status int :body map-or-nil}, read at call time."
  (:require [clj-http.client :as http]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [hive-mcp.agent.provider :as provider]
            [taoensso.timbre :as log]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [clojure.string :as str]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def ^:private default-timeout-ms
  "Budget for one credential probe, connect and read each."
  5000)

(defn- parse-json-body
  "The JSON body `s` as a keywordized map, or nil when it is not JSON."
  [s]
  (when (string? s)
    (r/rescue nil (json/read-str s :key-fn keyword))))

(defn- clj-http-get
  "GET `url` with `headers`; never throws on an HTTP status."
  [url headers timeout-ms]
  (let [resp (http/get url {:headers            headers
                            :throw-exceptions   false
                            :socket-timeout     timeout-ms
                            :connection-timeout timeout-ms})]
    {:status (:status resp)
     :body   (parse-json-body (:body resp))}))

(def ^:dynamic *http-get*
  "Transport for credential probes: (fn [url headers timeout-ms]) ->
   {:status int :body map-or-nil}."
  clj-http-get)

(defmulti probe-credential
  "Ask the provider whether `secret` is usable now, as described by the entry's
   :auth-probe `probe`. Returns {:status int :remaining number-or-nil}, or nil
   when no method knows the probe's :kind."
  (fn [probe _secret] (:kind probe)))

(defmethod probe-credential :default [_ _] nil)

(defmethod probe-credential :openrouter-key-info
  [{:keys [url timeout-ms]} secret]
  (let [{:keys [status body]} (*http-get* url
                                          {"Authorization" (str "Bearer " secret)}
                                          (or timeout-ms default-timeout-ms))]
    {:status    status
     :remaining (get-in body [:data :limit_remaining])}))

;;; ---------------------------------------------------------------------------
;;; Gemini: the credential is a file or an env var, not a stored secret
;;; ---------------------------------------------------------------------------

(def gemini-creds-file
  "Path of the Gemini CLI login the probe reads: $GEMINI_CLI_HOME/.gemini/
   oauth_creds.json, else ~/.gemini/oauth_creds.json (the locations
   hive-agent.auth.gemini uses). Same algorithm, kept local so hive-mcp needs
   no hive-agent classpath to answer \"is Gemini logged in\"."
  (delay
    (let [home (or (not-empty (System/getenv "GEMINI_CLI_HOME"))
                   (System/getProperty "user.home"))]
      (io/file home ".gemini" "oauth_creds.json"))))

(defn- gemini-login-present?
  "True when the Gemini CLI has left a token of its own behind: an
   oauth_creds.json carrying an access or refresh token. Contents are read,
   never printed."
  []
  (let [f (io/file @gemini-creds-file)]
    (boolean
     (when (.isFile f)
       (let [creds (r/rescue nil (json/read-str (slurp f) :key-fn keyword))]
         (or (not (str/blank? (:access_token creds)))
             (not (str/blank? (:refresh_token creds)))))))))

(defn- gemini-api-key-present?
  "True when GEMINI_API_KEY or GOOGLE_API_KEY holds a non-blank value."
  []
  (boolean (some (fn [k] (not (str/blank? (System/getenv k))))
                 ["GEMINI_API_KEY" "GOOGLE_API_KEY"])))

(defn gemini-credential-source-of
  "Pure: which of the two Gemini credential sources a pair of presence flags
   names. The login file wins, since that is the subscription :gemini runs on;
   an API key is the fallback; neither is nil."
  [login? api-key?]
  (cond login?   :login-file
        api-key? :api-key))

(defn gemini-credential-source
  "Where a Gemini credential would come from right now: :login-file,
   :api-key, or nil when neither exists (see `gemini-credential-source-of`)."
  []
  (gemini-credential-source-of (gemini-login-present?) (gemini-api-key-present?)))

;; A local probe: it answers 200 with the credential source when a login file or
;; an API key exists, and 401 with :source nil when neither does, so
;; `credential-refusal` refuses the spawn instead of letting it fail at the
;; first turn. Nothing is sent and no token is returned.
(defmethod probe-credential :gemini-login
  [_probe _secret]
  (if-let [source (gemini-credential-source)]
    {:status 200 :remaining nil :source source}
    {:status 401 :remaining nil :source nil}))

(defn- probe-refusal
  "The refusal a credential probe of `provider` returns, or nil. A probe that
   cannot complete (network error, timeout) is inconclusive: it logs and passes."
  [provider]
  (when-let [{:keys [probe secret]} (provider/credential-probe provider)]
    (try
      (some->> (probe-credential probe secret)
               (provider/credential-refusal provider))
      (catch Exception e
        (log/warn "Provider credential probe inconclusive; spawn proceeds"
                  {:provider provider :kind (:kind probe) :error (ex-message e)})
        nil))))

(defn- provider-key
  "`provider` as the registry keyword: a keyword unchanged, a non-blank
   string keywordised (a leading colon dropped), anything else nil."
  [provider]
  (cond
    (keyword? provider) provider
    (string? provider)  (let [s (str/replace (str/trim provider) #"^:" "")]
                          (when-not (str/blank? s) (keyword s)))
    :else               nil))

(def ^:private gemini-providers
  "The registry keys that run on the Gemini CLI login; all answer the
   :gemini-login probe and share one refusal message."
  #{:gemini :google})

(defn- gemini-refusal
  "The refusal for a Gemini spawn with no login and no API key, or nil when
   one exists. Names both ways to supply the credential."
  [provider]
  (when (and (contains? gemini-providers provider)
             (nil? (gemini-credential-source)))
    {:error    :provider-credential-rejected
     :provider provider
     :status   401
     :fix      (str (name provider) " runs on the Gemini CLI login and none was "
                    "found: run `gemini` to sign in (writing "
                    (str @gemini-creds-file) "), or export GEMINI_API_KEY, or "
                    "name another provider for this spawn")}))

(defn refusal
  "nil when `provider` can be called now, else an error map with :error,
   :provider and :fix. Checks the configured secret first, then the provider's
   credential probe when it declares one.

   `provider` may be a keyword or a string: the router's choice names it as a
   string (\"venice\"), while the registry is keyed by keyword. It is
   normalised here, at the one boundary every spawn preflight passes, so a
   routed string provider is checked exactly like its keyword."
  [provider]
  (when-let [provider (provider-key provider)]
    (or (provider/missing-secret provider)
        (gemini-refusal provider)
        (probe-refusal provider))))

(m/=> gemini-credential-source-of
      [:=> [:cat :boolean :boolean] [:maybe [:enum :login-file :api-key]]])

(m/=> gemini-credential-source
      [:=> [:cat] [:maybe [:enum :login-file :api-key]]])

(m/=> refusal
      [:=> [:cat [:maybe [:or :keyword :string]]]
       [:maybe [:map [:error :keyword] [:provider :keyword] [:fix :string]]]])
