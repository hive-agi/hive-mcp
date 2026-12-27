(ns hive-mcp.presence.store
  "Presence store port and runtime-selectable default.

   Reads the active adapter at call time so a coordinator can switch between
   the local atom and broker-backed store without callers retaining stale state."
  (:require [malli.core :as m]
            [hive-mcp.presence.domain :as domain]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def IPresenceStore
  [:protocol
   [:put! {:doc "Store a PresenceCard, replacing any card with the same inbox."
           :schema [:=> [:cat :any domain/PresenceCard] domain/PresenceCard]}]
   [:fetch {:doc "Fetch the card for an inbox, or nil when absent."
            :schema [:=> [:cat :any :string] [:maybe domain/PresenceCard]]}]
   [:all {:doc "Return every currently stored presence card."
          :schema [:=> [:cat :any] [:sequential domain/PresenceCard]]}]
   [:remove! {:doc "Remove and return the card for an inbox, or nil when absent."
              :schema [:=> [:cat :any :string] [:maybe domain/PresenceCard]]}]])

(defprotocol PresenceStore
  (put! [store card])
  (fetch [store inbox])
  (all [store])
  (remove! [store inbox]))

(defn presence-store? [store]
  (satisfies? PresenceStore store))

(m/=> presence-store? [:=> [:cat :any] :boolean])

(defrecord AtomPresenceStore [state]
  PresenceStore
  (put! [_ card]
    (swap! state assoc (:inbox card) card)
    card)
  (fetch [_ inbox]
    (get @state inbox))
  (all [_]
    (vals @state))
  (remove! [_ inbox]
    (let [removed (volatile! nil)]
      (swap! state (fn [cards]
                     (vreset! removed (get cards inbox))
                     (dissoc cards inbox)))
      @removed)))

(defn atom-store
  "Create an independent in-memory adapter, optionally seeded with cards."
  ([] (atom-store []))
  ([cards]
   (->AtomPresenceStore (atom (into {} (map (juxt :inbox identity) cards))))))

(defonce ^:private default-store* (atom nil))

(defn default-store
  "The in-memory adapter used when no broker adapter is installed."
  []
  (or @default-store*
      (let [store (atom-store)]
        (if (compare-and-set! default-store* nil store)
          store
          @default-store*))))

(def ^:dynamic *store*
  "Optional thread-bound adapter. When nil, `store` resolves the current
   process default each time it is called."
  nil)

(defn store []
  (or *store* @default-store* (default-store)))

(defn install-default!
  "Install a process default adapter; nil resets it to the lazy atom default."
  [adapter]
  (when (and adapter (not (presence-store? adapter)))
    (throw (ex-info "adapter does not implement PresenceStore"
                    {:error :presence/invalid-store :adapter (class adapter)})))
  (reset! default-store* adapter)
  (or adapter (default-store)))

(defn with-store
  "Run `f` with an explicit thread-bound adapter (useful for isolated callers)."
  [adapter f]
  (binding [*store* adapter]
    (f)))

(defn put-card! [card] (put! (store) card))
(defn fetch-card [inbox] (fetch (store) inbox))
(defn all-cards [] (all (store)))
(defn remove-card! [inbox] (remove! (store) inbox))

(m/=> put-card! [:=> [:cat domain/PresenceCard] domain/PresenceCard])
(m/=> fetch-card [:=> [:cat :string] [:maybe domain/PresenceCard]])
(m/=> all-cards [:=> [:cat] [:sequential domain/PresenceCard]])
(m/=> remove-card! [:=> [:cat :string] [:maybe domain/PresenceCard]])

(m/=> atom-store [:function
                  [:=> [:cat] :any]
                  [:=> [:cat [:sequential :map]] :any]])
(m/=> default-store [:=> [:cat] :any])
(m/=> store [:=> [:cat] :any])
(m/=> install-default! [:=> [:cat :any] :any])
(m/=> with-store [:=> [:cat :any ifn?] :any])
