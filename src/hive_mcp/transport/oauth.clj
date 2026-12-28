(ns hive-mcp.transport.oauth
  "The MCP endpoint as an OAuth resource server (MCP authorization,
   2026-07-28): it accepts access tokens an authorization server issued for
   this endpoint, and says in its metadata which server that is.

   propolis.mcp.authorization owns the metadata, the challenge and the decision
   over a token's claims. What it leaves to its caller is here: fetching the
   authorization server's public keys and checking the signature with them.

   RS256 only. The algorithm is this namespace's choice and the token's header
   can only agree with it, so neither `none` nor an HMAC over the public key
   gets a token accepted. The JDK does the arithmetic; no JWT library.

   When the keys cannot be had, the answer is 503, never an open door."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-mcp.dns.result :as result]
            [hive-mcp.transport.exposure :as exposure]
            [malli.core :as m]
            [propolis.mcp.authorization :as authz]
            [taoensso.timbre :as log])
  (:import [java.math BigInteger]
           [java.net URI]
           [java.net.http HttpClient HttpClient$Redirect HttpRequest
            HttpResponse HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.security KeyFactory PublicKey Signature]
           [java.security.interfaces RSAPublicKey]
           [java.security.spec RSAPublicKeySpec]
           [java.time Duration]
           [java.util Base64]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; ── Configuration ───────────────────────────────────────────────────────────

(def SecureUrl
  "https, or http to this machine. Keys fetched in the clear could be anyone's."
  [:re #"^(https://[^\s/?#]+|http://(127\.0\.0\.1|localhost|\[::1\])(:\d+)?)([/?#]\S*)?$"])

(def Config
  "What `services.mcp-http.oauth` holds. :issuer and :resource are compared
   exactly with the token's `iss` and `aud`. The rest is
   `propolis.mcp.authorization/Policy`. At least one scope or role is
   demanded: a realm's users are not all this server's users."
  [:and
   [:map {:closed true}
    [:issuer SecureUrl]
    [:resource authz/ResourceUri]
    [:jwks-uri {:optional true} SecureUrl]
    [:scopes {:optional true} [:vector authz/ScopeToken]]
    [:roles {:optional true} [:vector [:string {:min 1}]]]
    [:roles-path {:optional true} [:vector {:min 1} :keyword]]
    [:claims {:optional true} [:map-of :keyword [:string {:min 1}]]]
    [:leeway-s {:optional true} [:int {:min 0 :max 300}]]]
   [:fn {:error/message ":roles needs :roles-path"}
    (fn [{:keys [roles roles-path]}] (or (empty? roles) (some? roles-path)))]
   [:fn {:error/message "name at least one of :scopes and :roles"}
    (fn [{:keys [scopes roles]}] (boolean (or (seq scopes) (seq roles))))]])

(def ^:private key-ttl-ms
  "How long fetched keys are used before they are fetched again."
  300000)

(def ^:private min-refetch-ms
  "At most one fetch per this long, however many tokens name an unknown key or
   however long the authorization server is down."
  10000)

(def ^:private max-token-length 16384)

;; ── Pure: keys and signatures ───────────────────────────────────────────────

(defn- b64url ^bytes [^String s] (.decode (Base64/getUrlDecoder) s))

(defn- json-part
  "The JSON object in base64url text `s`, or nil."
  [s]
  (let [v (result/rescue nil
            (json/read-str (String. (b64url s) StandardCharsets/UTF_8) :key-fn keyword))]
    (when (map? v) v)))

(defn- rsa-public-key
  "The key of one JWK, or nil when it is malformed or shorter than 2048 bits."
  [{:keys [n e]}]
  (result/rescue nil
    (let [^RSAPublicKey k (.generatePublic (KeyFactory/getInstance "RSA")
                                           (RSAPublicKeySpec. (BigInteger. 1 (b64url n))
                                                              (BigInteger. 1 (b64url e))))]
      (when (<= 2048 (.bitLength (.getModulus k))) k))))

(def SigningKeys
  "Key id to public key."
  [:map-of :string [:fn {:gen/schema :nil} #(instance? PublicKey %)]])

(defn signing-keys
  "The keys of a JWK set (RFC 7517) that may sign an RS256 token, by `kid`. A
   key published for encryption or for another algorithm is left out."
  [jwks]
  (into {}
        (keep (fn [{:keys [kid kty use alg] :as jwk}]
                (when (and (string? kid)
                           (= "RSA" kty)
                           (contains? #{nil "sig"} use)
                           (contains? #{nil "RS256"} alg))
                  (when-let [k (rsa-public-key jwk)] [kid k]))))
        (let [ks (:keys jwks)] (when (sequential? ks) (filter map? ks)))))

(m/=> signing-keys [:=> [:cat [:maybe :map]] SigningKeys])

(defn parse-token
  "The parts of a compact JWS, unverified, or nil when TOKEN is not one this
   server could accept: three parts, an RS256 header with a key id and no
   critical extension, a JSON object of claims."
  [token]
  (when (and (string? token) (<= (count token) max-token-length))
    (let [[h p s :as parts] (str/split token #"\." -1)]
      (when (= 3 (count parts))
        (let [{:keys [alg kid crit]} (json-part h)
              claims (json-part p)
              sig    (result/rescue nil (b64url s))]
          (when (and (= "RS256" alg) (string? kid) (nil? crit) claims sig)
            {:kid kid :claims claims :signed (str h "." p) :signature sig}))))))

(def ParsedToken
  [:map [:kid :string] [:claims :map] [:signed :string]
   [:signature [:fn {:gen/schema :nil} bytes?]]])

(m/=> parse-token [:=> [:cat [:maybe :string]] [:maybe ParsedToken]])

(defn- signed-by?
  [^PublicKey k {:keys [^String signed ^bytes signature]}]
  (boolean
   (result/rescue false
     (.verify (doto (Signature/getInstance "SHA256withRSA")
                (.initVerify k)
                (.update (.getBytes signed StandardCharsets/US_ASCII)))
              signature))))

;; ── Boundary: the authorization server's keys ───────────────────────────────

(defn- http-json!
  "The JSON object at URL, or nil unless the answer is 200. No redirects: the
   keys come from the address the configuration names."
  [^HttpClient client url]
  (let [req  (-> (HttpRequest/newBuilder (URI/create url))
                 (.timeout (Duration/ofSeconds 5))
                 (.header "Accept" "application/json")
                 (.build))
        ^HttpResponse resp (.send client req (HttpResponse$BodyHandlers/ofString))]
    (when (= 200 (.statusCode resp))
      (let [v (json/read-str (.body resp) :key-fn keyword)]
        (when (map? v) v)))))

(defn- default-fetch []
  (let [client (-> (HttpClient/newBuilder)
                   (.connectTimeout (Duration/ofSeconds 3))
                   (.followRedirects HttpClient$Redirect/NEVER)
                   (.build))]
    (fn [url] (http-json! client url))))

(defn- fetch-keys!
  "The signing keys now published, or nil when they cannot be read. The
   discovery document must speak for the configured issuer."
  [fetch! {:keys [issuer jwks-uri]}]
  (try
    (let [uri (or jwks-uri
                  (let [doc (fetch! (str (str/replace issuer #"/+$" "")
                                         "/.well-known/openid-configuration"))]
                    (when (= issuer (:issuer doc)) (:jwks_uri doc))))]
      (when (m/validate SecureUrl uri)
        (not-empty (signing-keys (fetch! uri)))))
    (catch Exception e
      (log/warn "OAuth: could not read the authorization server's keys"
                {:issuer issuer :error (ex-message e)})
      nil)))

(defn- current-keys!
  "The key map to judge a token naming KID with. Fetches when the keys are old
   or do not hold KID, at most once per `min-refetch-ms`. Keys once fetched stay
   in use while the authorization server cannot be reached."
  [{:keys [state fetch! config now-ms]} kid]
  (locking state
    (let [now (now-ms)
          {:keys [ks fetched-at attempted-at]} @state]
      (if (and (or (not (contains? ks kid))
                   (< key-ttl-ms (- now fetched-at)))
               (or (nil? attempted-at) (<= min-refetch-ms (- now attempted-at))))
        (let [fresh (fetch-keys! fetch! config)]
          (:ks (swap! state #(cond-> (assoc % :attempted-at now)
                               fresh (assoc :ks fresh :fetched-at now)))))
        ks))))

;; ── The decision ────────────────────────────────────────────────────────────

(def Decision
  "`propolis.mcp.authorization/Decision`, or 503 when nothing could be judged."
  [:or authz/Decision
   [:map {:closed true}
    [:allowed? [:= false]] [:status [:= 503]] [:reason [:= :keys-unavailable]]]])

(defn- invalid [reason]
  {:allowed? false :status 401 :error "invalid_token" :reason reason})

(defn- judge
  [{:keys [config now-ms] :as server} auth-header]
  (if (str/blank? auth-header)
    authz/no-token
    (if-let [{:keys [kid claims] :as parsed} (parse-token (authz/bearer-token auth-header))]
      (let [ks (current-keys! server kid)]
        (cond
          (empty? ks)                          {:allowed? false :status 503 :reason :keys-unavailable}
          (not (contains? ks kid))             (invalid :unknown-key)
          (not (signed-by? (get ks kid) parsed)) (invalid :bad-signature)
          :else (authz/decide (dissoc config :jwks-uri) claims (quot (now-ms) 1000))))
      (invalid :malformed-token))))

(defn- metadata [{:keys [issuer resource scopes]}]
  (authz/protected-resource-metadata
   {:resource resource :authorization-servers [issuer] :scopes scopes
    :resource-name "hive-mcp"}))

(defn- refusal-reply
  [{:keys [resource scopes]} {:keys [status] :as decision}]
  (if (= 503 status)
    {:status  503
     :headers {"Retry-After" "10"}
     :body    {:error "Cannot verify tokens now"}}
    {:status  status
     :headers {"WWW-Authenticate" (authz/refusal-challenge resource scopes decision)}
     :body    {:error (if (= 403 status) "Not allowed" "Invalid or missing access token")}}))

(defrecord ResourceServer [config fetch! now-ms state]
  exposure/IGate
  (public-reply [_ {:keys [request-method uri]}]
    (when (and (= :get request-method)
               (or (= uri authz/well-known-segment)
                   (= uri (authz/metadata-path (:resource config)))))
      {:status 200 :body (metadata config)}))
  (refuse [this req]
    (let [{:keys [allowed? status reason] :as decision}
          (judge this (get-in req [:headers "authorization"]))]
      (when-not allowed?
        ;; The reason stays here: a caller is told the protocol facts only.
        (log/info "MCP HTTP refused a request" {:status status :reason reason})
        (refusal-reply config decision)))))

(def Collaborators
  "What a test replaces: how a URL's JSON is read, and the clock."
  [:map {:closed true}
   [:fetch! {:optional true} [:fn {:gen/schema [:= nil] :gen/fmap (fn [_] (constantly nil))} ifn?]]
   [:now-ms {:optional true} [:fn {:gen/schema [:= nil] :gen/fmap (fn [_] (constantly 0))} ifn?]]])

(defn resource-server
  "The gate of an endpoint that accepts OAuth access tokens under CONFIG.
   Throws on a configuration that does not fit `Config`: an endpoint whose
   protection is misconfigured must not start."
  ([config] (resource-server config {}))
  ([config {:keys [fetch! now-ms]}]
   (when-not (m/validate Config config)
     (throw (ex-info "services.mcp-http.oauth is invalid"
                     {:errors (mapv #(select-keys % [:path :type])
                                    (:errors (m/explain Config config)))})))
   (->ResourceServer config
                     (or fetch! (default-fetch))
                     (or now-ms #(System/currentTimeMillis))
                     (atom {}))))

(m/=> resource-server
      [:function
       [:=> [:cat Config] exposure/Gate]
       [:=> [:cat Config Collaborators] exposure/Gate]])

(defn decide
  "The `Decision` SERVER takes on an Authorization header."
  [server auth-header]
  (judge server auth-header))

(m/=> decide [:=> [:cat [:fn {:gen/schema :nil} #(instance? ResourceServer %)]
                   [:maybe :string]]
              Decision])
