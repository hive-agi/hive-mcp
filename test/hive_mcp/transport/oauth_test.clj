(ns hive-mcp.transport.oauth-test
  "The MCP endpoint as an OAuth resource server. Tokens are really signed, by
   keys made here; the authorization server is a stub that serves JSON."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.transport.mcp-http :as mh]
            [hive-mcp.transport.oauth :as oauth]
            [propolis.mcp.authorization :as authz])
  (:import [java.security KeyPair KeyPairGenerator Signature]
           [java.security.interfaces RSAPublicKey]
           [java.util Base64]
           [javax.crypto Mac]
           [javax.crypto.spec SecretKeySpec]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(use-fixtures :each (fn [t] (mh/stop!) (try (t) (finally (mh/stop!)))))

;; ── An authorization server ─────────────────────────────────────────────────

(defn- key-pair ^KeyPair [bits]
  (.generateKeyPair (doto (KeyPairGenerator/getInstance "RSA") (.initialize (int bits)))))

(def ^:private realm-key (delay (key-pair 2048)))
(def ^:private other-key (delay (key-pair 2048)))

(def ^:private issuer "https://auth.test/realms/hive")
(def ^:private resource "https://hive.test/mcp")
(def ^:private now-s 1800000000)

(def ^:private config
  {:issuer issuer :resource resource
   :scopes ["hive:mcp"]
   :roles ["operator"] :roles-path [:realm_access :roles]
   :claims {:typ "Bearer"}})

(defn- b64 [^bytes bs] (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) bs))
(defn- json-b64 [m] (b64 (.getBytes ^String (json/write-str m) "UTF-8")))

(defn- jwk [kid ^KeyPair kp & {:as extra}]
  (let [^RSAPublicKey k (.getPublic kp)]
    (merge {:kid kid :kty "RSA" :use "sig" :alg "RS256"
            :n (b64 (.toByteArray (.getModulus k)))
            :e (b64 (.toByteArray (.getPublicExponent k)))}
           extra)))

(defn- rs256 [^KeyPair kp ^String text]
  (b64 (.sign (doto (Signature/getInstance "SHA256withRSA")
                (.initSign (.getPrivate kp))
                (.update (.getBytes text "UTF-8"))))))

(def ^:private operator-claims
  {:iss issuer :aud resource :sub "user-1" :typ "Bearer"
   :exp (+ now-s 300) :scope "openid hive:mcp"
   :realm_access {:roles ["customer" "operator"]}})

(defn- token
  "A compact JWS of `claims`, signed by the realm unless told otherwise."
  [claims & {:keys [header kp sign]
             :or   {header {:alg "RS256" :kid "k1" :typ "JWT"}}}]
  (let [text (str (json-b64 header) "." (json-b64 claims))]
    (str text "." ((or sign #(rs256 (or kp @realm-key) %)) text))))

(defn- realm
  "{:fetch! f :urls atom :jwks atom}: a realm that publishes `ks`. A nil :jwks
   is a realm that cannot be reached."
  [ks]
  (let [jwks (atom {:keys ks}) urls (atom [])]
    {:jwks jwks
     :urls urls
     :fetch! (fn [url]
               (swap! urls conj url)
               (when-not @jwks (throw (java.net.ConnectException. "down")))
               (if (str/ends-with? url "/.well-known/openid-configuration")
                 {:issuer issuer :jwks_uri (str issuer "/certs")}
                 @jwks))}))

(defn- server
  "{:server :clock :realm}; the clock is an atom of milliseconds."
  ([] (server (realm [(jwk "k1" @realm-key)])))
  ([r]
   (let [clock (atom (* 1000 now-s))]
     {:realm r :clock clock
      :server (oauth/resource-server config {:fetch! (:fetch! r) :now-ms #(deref clock)})})))

(defn- verdict [{:keys [server]} tok]
  (oauth/decide server (when tok (str "Bearer " tok))))

(def ^:private status-and-reason (juxt :status :reason))

;; ── Who gets in ─────────────────────────────────────────────────────────────

(deftest an-operator-token-for-this-server-is-allowed
  (is (= {:allowed? true :subject "user-1" :scopes #{"openid" "hive:mcp"}}
         (verdict (server) (token operator-claims))))
  (testing "an audience list that holds this server"
    (is (:allowed? (verdict (server) (token (assoc operator-claims :aud ["account" resource])))))))

(deftest a-genuine-token-that-does-not-qualify-is-refused
  (let [s (server)]
    (doseq [[what claims expected]
            [["no token at all" nil [401 :no-token]]
             ["expired" (assoc operator-claims :exp (dec now-s)) [401 :expired]]
             ["another audience" (assoc operator-claims :aud "https://store.test") [401 :wrong-audience]]
             ["another issuer" (assoc operator-claims :iss "https://auth.test/realms/other") [401 :wrong-issuer]]
             ["an ID token" (assoc operator-claims :typ "ID") [401 :wrong-claim]]
             ["a store customer" (assoc operator-claims :realm_access {:roles ["customer"]}) [403 :missing-role]]
             ["without the scope" (assoc operator-claims :scope "openid") [403 :missing-scope]]]]
      (testing what
        (is (= expected (status-and-reason (verdict s (some-> claims token)))))))))

(deftest a-forged-token-is-refused
  (let [s        (server)
        good     (token operator-claims)
        [h p sig] (str/split good #"\.")
        customer (json-b64 (assoc operator-claims :realm_access {:roles ["customer"]}))
        ;; the classic confusion: the public key as an HMAC secret
        hmac     (fn [^String text]
                   (b64 (.doFinal (doto (Mac/getInstance "HmacSHA256")
                                    (.init (SecretKeySpec. (.getEncoded (.getPublic ^KeyPair @realm-key))
                                                           "HmacSHA256")))
                                  (.getBytes text "UTF-8"))))]
    (doseq [[what tok reason]
            [["signed by another key" (token operator-claims :kp @other-key) :bad-signature]
             ["claims swapped" (str h "." customer "." sig) :bad-signature]
             ["signature cut off" (str h "." p ".") :bad-signature]
             ["alg none" (token operator-claims :header {:alg "none" :kid "k1"} :sign (constantly "")) :malformed-token]
             ["alg HS256" (token operator-claims :header {:alg "HS256" :kid "k1"} :sign hmac) :malformed-token]
             ["no key id" (token operator-claims :header {:alg "RS256"}) :malformed-token]
             ["a critical extension" (token operator-claims :header {:alg "RS256" :kid "k1" :crit ["x"]}) :malformed-token]
             ["a key nobody published" (token operator-claims :header {:alg "RS256" :kid "k9"}) :unknown-key]
             ["two parts" (str h "." p) :malformed-token]
             ["not a token" "s3cret" :malformed-token]
             ["enormous" (apply str (repeat 20000 "a")) :malformed-token]]]
      (testing what
        (is (= [401 reason] (status-and-reason (verdict s tok))))))))

;; ── The realm's keys ────────────────────────────────────────────────────────

(deftest only-rsa-signing-keys-are-used
  (is (= #{"ok" "bare"}
         (set (keys (oauth/signing-keys
                     {:keys [(jwk "ok" @realm-key)
                             (dissoc (jwk "bare" @realm-key) :use :alg)
                             (jwk "enc" @realm-key :use "enc")
                             (jwk "ps" @realm-key :alg "PS256")
                             (jwk "short" (key-pair 1024))
                             {:kid "ec" :kty "EC" :crv "P-256" :x "a" :y "b"}
                             {:kid "broken" :kty "RSA" :n "!" :e nil}
                             "junk"]})))))
  (is (= {} (oauth/signing-keys nil)))
  (is (= {} (oauth/signing-keys {:keys "junk"}))))

(deftest keys-are-fetched-once-and-again-when-they-rotate
  (let [{:keys [realm clock] :as s} (server)
        fetches #(count (filter (partial = (str issuer "/certs")) @(:urls realm)))]
    (dotimes [_ 5] (is (:allowed? (verdict s (token operator-claims)))))
    (is (= 1 (fetches)))
    (reset! (:jwks realm) {:keys [(jwk "k2" @other-key)]})
    (let [rotated (token operator-claims :header {:alg "RS256" :kid "k2"} :kp @other-key)]
      (testing "unknown keys cost at most one fetch per ten seconds"
        (dotimes [_ 5] (is (= :unknown-key (:reason (verdict s rotated)))))
        (is (= 1 (fetches))))
      (swap! clock + 10000)
      (is (:allowed? (verdict s rotated)))
      (is (= 2 (fetches)))
      (testing "a key the realm withdrew no longer opens the door"
        (is (= :unknown-key (:reason (verdict s (token operator-claims)))))))))

(deftest an-unreachable-realm-closes-the-door-and-an-outage-does-not
  (let [r (realm nil)]
    (reset! (:jwks r) nil)
    (let [s (server r)]
      (is (= [503 :keys-unavailable] (status-and-reason (verdict s (token operator-claims)))))
      (reset! (:jwks r) {:keys [(jwk "k1" @realm-key)]})
      (swap! (:clock s) + 10000)
      (is (:allowed? (verdict s (token operator-claims))))
      (testing "keys already held stay in use while the realm is down"
        (reset! (:jwks r) nil)
        (swap! (:clock s) + 301000)
        (is (:allowed? (verdict s (token (update operator-claims :exp + 1000)))))))))

(deftest a-discovery-document-of-another-issuer-is-not-believed
  (let [r (assoc (realm [(jwk "k1" @realm-key)])
                 :fetch! (fn [url] (if (str/ends-with? url "openid-configuration")
                                     {:issuer "https://evil.test" :jwks_uri "https://evil.test/certs"}
                                     {:keys [(jwk "k1" @realm-key)]})))]
    (is (= 503 (:status (verdict (server r) (token operator-claims)))))))

;; ── Configuration ───────────────────────────────────────────────────────────

(deftest a-configuration-that-protects-nothing-is-refused
  (doseq [[what c] {"no scope and no role"  (dissoc config :scopes :roles)
                    "roles without a path"  (dissoc config :roles-path)
                    "keys over plain http"  (assoc config :issuer "http://auth.test/realms/hive")
                    "a misspelled key"      (assoc config :audience resource)
                    "nothing"               {}}]
    (testing what
      (is (thrown? clojure.lang.ExceptionInfo (oauth/resource-server c))))))

;; ── Over HTTP ───────────────────────────────────────────────────────────────

(defrecord CountingDispatch [calls]
  mh/IRpcDispatch
  (request! [_ method _] (swap! calls conj method) {:ok true})
  (notify! [_ _ _] nil))

(defn- post [h auth]
  (h {:request-method :post :uri "/mcp"
      :headers (cond-> {} auth (assoc "authorization" (str "Bearer " auth)))
      :body (json/write-str {:jsonrpc "2.0" :id 1 :method "tools/list"})}))

(deftest the-endpoint-says-where-to-log-in-and-lets-operators-in
  (let [calls (atom [])
        h     (mh/gated-handler (->CountingDispatch calls) (:server (server)))
        fetch (fn [uri] (h {:request-method :get :uri uri :headers {}}))]
    (testing "metadata needs no token, at both addresses a client tries"
      (doseq [uri ["/.well-known/oauth-protected-resource/mcp" "/.well-known/oauth-protected-resource"]]
        (let [r (fetch uri)
              m (json/read-str (:body r) :key-fn keyword)]
          (is (= 200 (:status r)))
          (is (authz/metadata-for? resource m))
          (is (= [issuer] (:authorization_servers m)))
          (is (= ["hive:mcp"] (:scopes_supported m))))))
    (testing "no token: 401 that names the metadata and the scope to ask for"
      (let [r (post h nil)]
        (is (= 401 (:status r)))
        (is (= {:resource-metadata "https://hive.test/.well-known/oauth-protected-resource/mcp"
                :scope ["hive:mcp"]}
               (authz/parse-challenge (get-in r [:headers "WWW-Authenticate"]))))))
    (testing "a customer: 403, and no hint of what is missing"
      (let [r (post h (token (assoc operator-claims :realm_access {:roles ["customer"]})))]
        (is (= 403 (:status r)))
        (is (not (re-find #"(?i)role|operator" (str r))))))
    (is (= [] @calls) "nothing reached the dispatcher")
    (is (= 200 (:status (post h (token operator-claims)))))
    (is (= ["tools/list"] @calls))
    (is (= 200 (:status (fetch "/health"))))
    (is (= 404 (:status (fetch "/other"))))))

(deftest a-resource-without-a-path-publishes-its-metadata
  (let [root   "https://hive.test"
        server (oauth/resource-server (assoc config :resource root) {:fetch! (constantly nil)})
        h      (mh/gated-handler (->CountingDispatch (atom [])) server)
        r      (h {:request-method :get :uri "/.well-known/oauth-protected-resource" :headers {}})]
    (is (= 200 (:status r)))
    (is (authz/metadata-for? root (json/read-str (:body r) :key-fn keyword)))))

(deftest a-keyless-realm-is-503-over-http
  (let [r (realm nil)
        _ (reset! (:jwks r) nil)
        h (mh/gated-handler (->CountingDispatch (atom [])) (:server (server r)))
        reply (post h (token operator-claims))]
    (is (= 503 (:status reply)))
    (is (= "10" (get-in reply [:headers "Retry-After"])))))

(deftest a-server-with-a-broken-oauth-map-does-not-listen
  (is (nil? (mh/start! {:dispatch (->CountingDispatch (atom [])) :port 0
                        :token "tok" :oauth (dissoc config :scopes :roles)})))
  (is (= {:running? false :auth? false} (select-keys (mh/status) [:running? :auth?]))))

(deftest oauth-replaces-the-shared-token
  (let [port (mh/start! {:dispatch (->CountingDispatch (atom [])) :port 0
                         :token "tok" :bind "127.0.0.1" :oauth config})
        conn (doto (.openConnection (java.net.URL. (str "http://127.0.0.1:" port "/mcp")))
               (.setRequestMethod "POST")
               (.setDoOutput true)
               (.setRequestProperty "Authorization" "Bearer tok"))]
    (is (pos-int? port))
    (is (:auth? (mh/status)))
    (with-open [out (.getOutputStream conn)] (.write out (.getBytes "{}")))
    (is (= 401 (.getResponseCode conn)))))
