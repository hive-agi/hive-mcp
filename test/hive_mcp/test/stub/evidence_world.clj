(ns hive-mcp.test.stub.evidence-world
  "A small world for card-evidence tests: a stub memory store, a throwaway
   Ed25519 signer, injected swarm registry rows, and the real `kanban update`
   and `memory add` handlers. Nothing here stubs a signature check."
  (:require [hive-mcp.agent.identity :as identity]
            [hive-mcp.context.request :as req]
            [hive-mcp.presence.hooks :as presence-hooks]
            [hive-mcp.test.stub.memory-store :as ms]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.kanban.triple-attest :as lineage]
            [hive-mcp.tools.memory-kanban :as mk]
            [hive-mcp.tools.memory.crud :as crud]
            [hive-system.crypto.ed25519-der :as ed]
            [hive-mcp.tools.kanban.evidence-seal :as seal]
            [hive-mcp.tools.kanban.claim :as claim]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def coordinator "coordinator:c")

(defn new-signer [] (identity/->signer (ed/generate-keypair)))

(defn ling
  "Registry rows of one ling: spawned by `spawner`, for card `card` if given."
  ([id] (ling id coordinator nil))
  ([id spawner] (ling id spawner nil))
  ([id spawner card]
   {id (cond-> {:slave/id id :slave/parent spawner :slave/spawned-by spawner}
         card (assoc :slave/kanban-task-id card))}))

(defn with-signer
  "Run `f` with a throwaway signer."
  [f]
  (let [signer (new-signer)]
    (binding [seal/*signer* (constantly signer)]
      (f))))

(defn with-rows
  "Run `f` with the swarm registry answering `rows` ({id row} map, or a fn of
   id) for both the attestation lineage (`triple-attest/slave-row`) and the
   claim lineage (`claim`'s registry read)."
  [rows f]
  (let [get-row (if (map? rows) (fn [id] (get rows id)) rows)]
    (with-redefs-fn {#'lineage/slave-row get-row
                     #'claim/get-slave get-row}
      f)))

(defn with-world
  "Run `(f store)` with the guards on (`:on?` false switches them off)."
  ([rows f] (with-world rows {} f))
  ([rows {:keys [on? store-opts] :or {on? true}} f]
   (ms/with-stub-store
     (fn []
       (let [store (ms/install! (ms/->stub nil store-opts))]
         (with-signer
           (fn []
             (with-rows rows
               (fn []
                 (binding [triple/*enabled?* on?]
                   (with-redefs [presence-hooks/claim-title! (fn [& _] nil)
                                 mk/with-open-children (fn [slim & _] slim)]
                     (f store))))))))))))

(defn as
  "Call `f` as verified agent `id`; `extra` is merged into its identity."
  ([id f] (as id nil f))
  ([id extra f]
   (req/with-request-context {:agent-id id :caller-id id
                              :identity (merge {:caller-id id :claimant :server-loop :verified? true}
                                               extra)}
     (f))))

(defn as-transport
  "Call `f` as a ling behind the bridge: caller id `<agent>:<instance>` with
   the verified credential of `agent`."
  [agent instance f]
  (let [caller (str agent ":" instance)]
    (req/with-request-context {:agent-id agent :caller-id caller
                               :identity {:caller-id caller :claimant :spawned :verified? true
                                          :claims {:agent-id agent}}}
      (f))))

(defn seed-card!
  "A stored card that establishes `unit` on sha `s1`; `more` is merged into
   its content, :tags into its tags."
  [store id & {:keys [tags status] :or {status "todo"} :as more}]
  (ms/seed! store [{:id id :type "note" :project-id "p"
                    :tags (into ["kanban" status "priority-medium" "scope:project:p"] tags)
                    :content (merge {:task-type "kanban" :title id :status status :priority "medium"
                                     :sha "s1" :establishes [{:check "unit"}]}
                                    (dissoc more :tags))}]))

(defn update!
  "The real `kanban update` tool handler."
  [params]
  (mk/handle-mem-kanban-move params))

(defn take! [id] (update! {:task_id id :new_status "inprogress"}))

(defn close-with-tag!
  "One update that adds the evidence tag of `unit` on `s1` and closes the card."
  [id & {:as more}]
  (update! (merge {:task_id id :new_status "done" :sha "s1" :add_tags ["evidence:unit@s1"]} more)))

(defn close! [id & {:as more}]
  (update! (merge {:task_id id :new_status "done" :sha "s1"} more)))

(defn remember!
  "Add an evidence memory for `unit` on `s1` through the real add handler."
  [id content]
  (crud/handle-add {:type "note" :reserved_id id :content content
                    :tags ["check:unit" "sha:s1" "scope:project:p"]}))

(defn content [store id] (get-in (ms/entries store) [id :content]))
(defn status [store id] (:status (content store id)))
(defn owner [store id] (get-in (content store id) [:claim :owner]))
