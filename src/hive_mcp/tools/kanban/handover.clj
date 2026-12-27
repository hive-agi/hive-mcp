(ns hive-mcp.tools.kanban.handover
  "`kanban release` and `kanban transfer`: clear a card's claim, or hand it
   to a new owner, only while the EXPECTED owner holds it.

   The holder is read and compared inside the commit, under the per-card lock
   every kanban verb takes (`events/dispatch-committed!`), so a claim another
   agent took after the caller last looked is never erased: the verb is
   refused and names the present holder. The status does not move.

   Owners are compared by `claim/owner-key`. `expected-owner` is a condition
   on the card, not a proof of who is calling. The lock is per process: two
   hive-mcp processes on one store do not exclude each other."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive.events.cofx :as cofx]
            [hive.events.fx :as fx]
            [hive.events.router :as router]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.events :as events]
            [hive-mcp.tools.kanban.fx-builders :as fxb]
            [hive-mcp.tools.kanban.predicates :as pred]
            [hive-mcp.tools.kanban.schema :as ks]
            [hive-mcp.tools.kanban.transitions :as kt]
            [hive-mcp.tools.kanban.triple :as triple]
            [malli.core :as m]
            [hive-mcp.tools.kanban.holders :as holders]
            [hive-mcp.tools.kanban.triple-attest :as attest]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- refused
  "The effect map of a refused release or transfer: nothing is written."
  [task-id reason {:keys [owner since]} message]
  {:kanban/handover-refused {:task-id task-id :reason reason :holder owner
                             :since since :message message}})

(defn- not-holder
  "The refusal when `expected` does not hold the card under `held`, or nil."
  [task-id held expected]
  (when-not (= (claim/owner-key expected) (claim/owner-key (:owner held)))
    (refused task-id :not-holder held
             (str "Card " task-id " is held by " (or (:owner held) "nobody")
                  (when-let [since (:since held)] (str " since " since))
                  ", not by " expected ". Nothing was changed."))))

(defn release-fx
  "Pure handler of `:kanban/release`: the card without its claim when
   `:expected-owner` holds it. A card nobody holds answers only
   `:kanban/already-free`, another holder only `:kanban/handover-refused`.
   nil for a missing or non-kanban entry."
  [{:keys [:kanban/entry]} [_ {:keys [task-id expected-owner]}]]
  (when (and entry (pred/kanban-entry? entry))
    (let [content (or (kt/entry-content entry) {})
          held    (claim/claim-of content)]
      (if (nil? held)
        {:kanban/already-free {:task-id task-id}}
        (or (not-holder task-id held expected-owner)
            (fxb/with-facade-update {} task-id {:content (claim/strip-claim content)}))))))

(defn transfer-fx
  "Pure handler of `:kanban/transfer`: the card claimed by `:new-owner` when
   `:expected-owner` holds it. Any other holder, or none, and a done card
   answer only `:kanban/handover-refused`. It writes a holder, so the
   card-triple guard judges it as it judges a claim. A transfer to the
   present holder keeps its :since. With the guards on, the new owner joins
   the card's `:holders` (`attest/claimants`). nil for a missing or
   non-kanban entry."
  [{:keys [:kanban/entry :kanban/triple-ctx]} [id {:keys [task-id expected-owner new-owner]}]]
  (when (and entry (pred/kanban-entry? entry))
    (let [content (or (kt/entry-content entry) {})
          held    (claim/claim-of content)
          owner   (claim/owner-key new-owner)
          verdict (if (= owner (claim/owner-key (:owner held))) :keep :steal)
          guard   (triple/refusal {:task-id task-id :path :claim :verdict verdict
                                   :ctx triple-ctx})]
      (or (when (pred/done? (kt/content-val content :status "todo"))
            (refused task-id :done held
                     (str "Card " task-id " is done, and a done card is never claimed.")))
          (not-holder task-id held expected-owner)
          (when guard {:kanban/triple-refused guard})
          (fxb/with-facade-update {} task-id
            {:content (cond-> (claim/apply-claim content nil verdict owner (kt/kanban-timestamp))
                        (triple/enabled?)
                        (holders/with-holders (attest/claimants [id {:new-owner new-owner}])))})))))

(defn register!
  "Register both events, after the kanban events they build on, and the
   effects the dispatch boundary only reads. Key-addressed, so idempotent.
   Returns true."
  []
  (events/init!)
  (fx/reg-fx :kanban/handover-refused (fn [_] nil))
  (fx/reg-fx :kanban/already-free (fn [_] nil))
  (router/reg-event-fx :kanban/release [(cofx/inject-cofx :kanban/entry)] release-fx)
  (router/reg-event-fx :kanban/transfer
                       [(cofx/inject-cofx :kanban/entry)
                        (cofx/inject-cofx :kanban/triple-ctx)]
                       transfer-fx)
  true)

(defn- missing-param
  "The Result error of the first of `ks` that is blank in `payload`, or nil."
  [verb payload ks]
  (when-let [k (first (filter #(str/blank? (some-> (get payload %) str)) ks))]
    (let [param (str/replace (name k) "-" "_")]
      (r/err :kanban/missing-param {:message (str "kanban " verb " requires " param)
                                    :param   (keyword param)}))))

(defn dispatch-release!
  "Clear the claim on `:task-id` if `:expected-owner` holds it. (r/ok fx-map),
   whose `:kanban/already-free` says there was no claim to clear, or
   (r/err :kanban/handover-refused {:reason :holder :since :message}), or the
   usual :kanban/invalid-task / write errors."
  [{:keys [task-id] :as payload}]
  (register!)
  (or (missing-param "release" payload [:task-id :expected-owner])
      (events/dispatch-committed! [:kanban/release payload] task-id)))

(defn dispatch-transfer!
  "Hand the claim on `:task-id` from `:expected-owner` to `:new-owner` in one
   commit: the card is never free in between. Errors as `dispatch-release!`,
   plus :kanban/triple-refused."
  [{:keys [task-id] :as payload}]
  (register!)
  (or (missing-param "transfer" payload [:task-id :expected-owner :new-owner])
      (events/dispatch-committed! [:kanban/transfer payload] task-id)))

(m/=> release-fx [:=> [:cat ks/Coeffects ks/Event] [:maybe ks/FxMap]])
(m/=> transfer-fx [:=> [:cat ks/Coeffects ks/Event] [:maybe ks/FxMap]])
(m/=> register! [:=> [:cat] [:= true]])
(m/=> dispatch-release! [:=> [:cat ks/DispatchPayload] ks/Result])
(m/=> dispatch-transfer! [:=> [:cat ks/DispatchPayload] ks/Result])
