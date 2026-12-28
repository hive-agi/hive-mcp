(ns hive-mcp.transport.exposure
  "Exposure policy shared by every network transport (a2a, mcp-http).

   One rule, stated once: a listener with no secret answers anyone who can
   reach it, so it binds loopback only, whatever was requested. With a
   secret the requested host wins, default all interfaces, and every call
   must carry `Authorization: Bearer <secret>`, compared in constant time so
   a caller cannot learn the secret by timing.

   A listener with another way to know its callers puts its own IGate in front
   (hive-mcp.transport.oauth) and keeps the same rule: no gate, loopback.

   Pure: no I/O, no state."
  (:require [clojure.string :as str]
            [malli.core :as m])
  (:import [java.security MessageDigest]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def loopback "127.0.0.1")

(def all-interfaces "0.0.0.0")

(def Secret
  "A shared secret or token; blank or nil means none is configured."
  [:maybe :string])

(def Host
  "An interface to listen on: a requested host string, or one of the two
   defaults."
  [:string {:min 1}])

(defn listen-host
  "The interface to listen on. Loopback unless callers are AUTHENTICATED?,
   whatever was REQUESTED. Otherwise REQUESTED, default all interfaces."
  [authenticated? requested]
  (cond
    (not authenticated?)   loopback
    (str/blank? requested) all-interfaces
    :else                  requested))

(m/=> listen-host [:=> [:cat :boolean [:maybe :string]] Host])

(defn bind-host
  "The interface to listen on. Loopback when SECRET is blank, whatever was
   REQUESTED. Otherwise REQUESTED, default all interfaces."
  [secret requested]
  (listen-host (not (str/blank? secret)) requested))

;; A blank (but non-empty) requested host passes through only with a secret,
;; and only when not blank, so the answer is never blank.
(m/=> bind-host [:=> [:cat Secret [:maybe :string]] Host])

(defn bearer-ok?
  "True when SECRET is blank (no auth configured), or AUTH-HEADER is exactly
   `Bearer SECRET`. The comparison is constant-time."
  [secret auth-header]
  (or (str/blank? secret)
      (MessageDigest/isEqual
       (.getBytes (str auth-header) "UTF-8")
       (.getBytes (str "Bearer " secret) "UTF-8"))))

;; The header is read with `str`, so a missing header (nil) is a refusal, not
;; a throw.
(m/=> bearer-ok? [:=> [:cat Secret [:maybe :string]] :boolean])

(defprotocol IGate
  "What stands in front of an HTTP endpoint and decides who gets through. A
   reply is {:status :headers :body}, the body as data; REQ is a ring request."
  (public-reply [this req]
    "The gate's own answer to a request anybody may make, or nil.")
  (refuse [this req]
    "The reply that refuses REQ, or nil to let it through."))

(defrecord SecretGate [secret]
  IGate
  (public-reply [_ _] nil)
  (refuse [_ req]
    (when-not (bearer-ok? secret (get-in req [:headers "authorization"]))
      {:status  401
       :headers {"WWW-Authenticate" "Bearer"}
       :body    {:error "Invalid or missing bearer token"}})))

(def Gate
  "An IGate."
  [:fn {:gen/schema :nil :gen/fmap (fn [_] (->SecretGate nil))}
   #(satisfies? IGate %)])

(defn secret-gate
  "The gate of one shared SECRET. Blank lets everybody through, which is safe
   only on the loopback listener `bind-host` then insists on."
  [secret]
  (->SecretGate secret))

(m/=> secret-gate [:=> [:cat Secret] Gate])
