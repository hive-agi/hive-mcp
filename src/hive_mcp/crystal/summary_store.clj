(ns hive-mcp.crystal.summary-store
  "Where a wrap writes its session summary. A failed embedding must not lose
   the summary: like `memory add`, the entry is then parked in the durable
   outbox (hive-mcp.tools.memory.crud.deferred) under the id it keeps, and the
   reembed sweep stores it. A failed store write stays an error."
  (:require [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.tools.memory.crud.deferred :as deferred]
            [hive-mcp.vectordb.facade :as facade]
            [malli.core :as m]
            [taoensso.timbre :as log]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private one-try
  "No immediate retry: an embed that timed out already took about 30 s, a wrap
   may store several summaries, and the outbox owns the later tries."
  {:attempts 1 :delay-ms 0})

(defn store!
  "Store summary ENTRY. Answers {:id id}, or {:id id :deferred {:error kw
   :message s}} when its embedding failed and the entry waits in the outbox.
   Throws when the store refused it for any other reason."
  [entry]
  (let [{:keys [ok failure]} (deferred/call-with-embed-retry
                              #(facade/index-memory-entry! entry)
                              one-try
                              (constantly nil))]
    (if failure
      (let [parked (update entry :id #(or % (mem-proto/generate-id)))]
        (log/warn "wrap summary parked for reembed (NOT vectorized):"
                  (:id parked) "cause:" (pr-str failure))
        (deferred/park! (deferred/with-failure parked failure
                          (str (java.time.Instant/now))))
        {:id (:id parked) :deferred failure})
      {:id ok})))

(defn rewrite!
  "Merge FIELDS into summary ID: into its outbox record while it is parked,
   else into the store. Answers what the write answered."
  [id fields]
  (or (deferred/amend! id fields)
      (facade/update-entry! id fields)))

(m/=> store! [:=> [:cat :map]
              [:map [:id :string] [:deferred {:optional true} deferred/Failure]]])
(m/=> rewrite! [:=> [:cat :string :map] :any])
