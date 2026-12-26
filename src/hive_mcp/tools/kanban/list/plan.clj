(ns hive-mcp.tools.kanban.list.plan
  "Pure planner + shaper for `kanban list` (CPPB Promote stratum).

   `plan`  ListRequest -> FetchPlan. Decides what is pushed to the store
           (required tags), how wide the store window must be, which
           filters run client-side and which page is cut.
   `shape` FetchPlan x Board x multi-project? -> SlimPage. Applies the
           post-filters, projects to the slim shape, sorts, paginates.

   Contract of the window: the store must return the WHOLE scoped board.
   The final order is priority-then-id, not the store's created-desc, so
   any page of the answer may need any row of the board. `whole-board` is
   the one constant list, stats and catchup share for that.
   Rationale: hive memory 20260907074339-258aae45."
  (:require [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.filters :as kf]
            [hive-mcp.tools.kanban.list.schema :as s]
            [hive-mcp.tools.kanban.predicates :as kp]
            [hive-mcp.tools.kanban.transitions :as kt]
            [malli.core :as m]
            [clojure.string :as str]
            [hive-mcp.tools.kanban.schema :as ks]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def whole-board
  "Store fetch window that covers every scoped board. Shared by list,
   stats and catchup so no caller re-invents a smaller one."
  20000)

(def bare-page-cap
  "Rows a bare, unfiltered, unlimited list answers with (token budget)."
  100)

(def all-statuses
  "The `status` value that asks for every status: no status tag is pushed to
   the store and the answer is not cut to `bare-page-cap`, so one
   tag-filtered call is a run's whole result table (RUN-LEDGER-2)."
  "all")

(defn all-statuses?
  "True iff `status` asks for every status: exactly \"all\", the same
   case-sensitive spelling `ListStatus` and the MCP enum accept."
  [status]
  (= all-statuses status))

(defn status-filter
  "The status pushed to the store: nil for none or \"all\", else the
   normalised status."
  [status]
  (when (and status (not (all-statuses? status)))
    (kp/normalize-status status)))

(defn tag-mode
  "Normalise `tag_match` (string, keyword or nil) to :all | :any."
  [tag_match]
  (if (= :any (some-> tag_match name keyword)) :any :all))

(defn required-tags
  "Tags pushed into the store query: kanban, the normalised status, and
   the AND-tags. These filter the whole scoped board server-side."
  [{:keys [status tags tag_match]}]
  (vec (concat ["kanban"]
               (when-let [st (status-filter status)] [st])
               (when (and (= :all (tag-mode tag_match)) (seq tags)) tags))))

(defn page-cap
  "Rows the answer is cut to: the caller's limit; nil (all matches) when a
   status or any post-filter narrows the request; else `bare-page-cap`."
  [{:keys [status limit] :as req}]
  (or limit
      (when-not (or status (kf/post-filters? req)) bare-page-cap)))

(defn window
  "Store window: never below `whole-board`, never below the last row the
   caller can address (offset + limit)."
  [{:keys [offset limit]}]
  (max whole-board (+ (or offset 0) (or limit 0))))

(defn claimed-by-filter
  "The owner a `claimed_by` value filters on, or nil when none is asked: a
   non-blank string, trimmed. The literal `me` is resolved to the caller's
   agent id at the boundary (`memory-kanban.query/resolve-claimed-by`)."
  [claimed_by]
  (when (and (string? claimed_by) (not (str/blank? claimed_by)))
    (str/trim claimed_by)))

(defn claimed-by?
  "True iff `entry`'s live claim (content :claim; a move to todo or done
   clears it) names `owner`. Both ids are compared through `claim/owner-key`,
   so `coordinator:7-hive` and `coordinator:7` are one owner. A nil owner
   matches every entry."
  [entry owner]
  (or (nil? owner)
      (let [holder (:owner (claim/claim-of (kt/entry-content entry)))]
        (boolean (and holder (= (claim/owner-key owner) (claim/owner-key holder)))))))

(defn select-claimed-by
  "The ENTRIES whose live claim names `claimed_by` (`claimed-by?`); every
   entry when no owner is asked (`claimed-by-filter`). Runs over the fetched
   board BEFORE `shape`, so the page is cut from the owner's cards."
  [entries claimed_by]
  (if-let [owner (claimed-by-filter claimed_by)]
    (filterv #(claimed-by? % owner) entries)
    (vec entries)))

(defn plan
  "Derive the FetchPlan for a ListRequest."
  [{:keys [tags tag_match query priority created_after updated_after
           offset fields]
    :as req}]
  {:required-tags (required-tags req)
   :window        (window req)
   :post-filters  {:query         query
                   :priority      priority
                   :created_after created_after
                   :updated_after updated_after
                   :or-tags       (when (and (= :any (tag-mode tag_match)) (seq tags))
                                    (vec tags))}
   :page          {:offset offset
                   :limit  (page-cap req)
                   :fields (when (seq fields) (vec fields))}})

(defn store-queries
  "Tag sets the store is asked for, one AND-query each; the fetched board is
   their union. With OR-tags the request fans out into one query per OR-tag
   (required tags plus that tag), so the store narrows by tag server-side;
   otherwise a single query on the required tags. `shape` still applies every
   post-filter, so the answer is the same as filtering the required-tag board."
  [{:keys [required-tags post-filters]}]
  (if-let [ors (seq (distinct (:or-tags post-filters)))]
    (mapv #(conj (vec required-tags) %) ors)
    [(vec required-tags)]))

(m/=> store-queries [:=> [:cat s/FetchPlan] [:vector {:min 1} [:vector {:min 1} s/Tag]]])

(def session-todo-tag
  "Tag an agent's ITodoStore puts on the cards that mirror its session step
   list (hive-agent.todo.kanban-store). Those cards are private working
   state, not backlog, so the shared board hides them unless asked."
  "session-todo")

(def default-hidden-tags
  "Tags a board read hides unless the caller opts in."
  [session-todo-tag])

(defn opt-in?
  "True iff an opt-in flag is boolean true or the text \"true\" (any case,
   surrounding blanks ignored). A flag can reach a handler as text, so a
   bare truthiness check would let \"false\" opt in."
  [flag]
  (or (true? flag)
      (and (string? flag)
           (= "true" (str/lower-case (str/trim flag))))))

(defn hidden-tags
  "Tags whose cards this request hides. A request opts in by naming the
   exact tag in :tags (AND or OR; the owning agent reads its own list that
   way, always naming `session-todo` alongside `session-agent:<id>`) or with
   :include_session_todos true / \"true\". Naming only `session-agent:<id>`
   does not opt in."
  [{:keys [tags include_session_todos]}]
  (if (opt-in? include_session_todos)
    []
    (let [named (set tags)]
      (into [] (remove named) default-hidden-tags))))

(defn drop-hidden
  "Entries carrying none of the `hidden` tags."
  [entries hidden]
  (if (empty? hidden)
    (vec entries)
    (let [hide? (set hidden)]
      (into [] (remove #(some hide? (:tags %))) entries))))

(defn tagged-with?
  "True iff the entry carries every tag in `required`."
  [entry required]
  (let [ts (set (:tags entry))]
    (every? #(contains? ts %) required)))

(defn select-tagged
  "Kanban entries carrying every required tag."
  [entries required]
  (->> entries
       (filter #(tagged-with? % required))
       (filter kp/kanban-entry?)))

(defn shape
  "Apply the plan's post-filters and page to a fetched board."
  [{:keys [required-tags post-filters page]} entries multi-project?]
  (let [{:keys [query priority created_after updated_after or-tags]} post-filters
        {:keys [offset limit fields]} page]
    (->> (select-tagged entries required-tags)
         (filter #(kf/entry-tags-match? % or-tags :any))
         (filter #(kf/entry-matches-query? % query))
         (filter #(kf/entry-priority? % priority))
         (filter #(kf/entry-after-ts? % :created created_after))
         (filter #(kf/entry-after-ts? % :updated updated_after))
         (mapv #(kt/task->slim % multi-project?))
         kt/sort-by-priority-then-created
         (#(kf/paginate % offset limit))
         (mapv #(kf/project-fields % fields)))))

(m/=> all-statuses? [:=> [:cat :any] :boolean])
(m/=> claimed-by-filter [:=> [:cat :any] [:maybe :string]])
(m/=> claimed-by?   [:=> [:cat ks/MaybeEntry [:maybe :string]] :boolean])
(m/=> select-claimed-by [:=> [:cat [:maybe [:sequential ks/EntryIn]] :any] [:vector ks/EntryIn]])
(m/=> status-filter [:=> [:cat :any] [:maybe :string]])
(m/=> tag-mode      [:=> [:cat [:maybe [:or :string :keyword]]] [:enum :all :any]])
(m/=> opt-in?       [:=> [:cat :any] :boolean])
(m/=> hidden-tags   [:=> [:cat [:maybe [:map [:tags {:optional true} ks/TagsIn]
                                         [:include_session_todos {:optional true} :any]]]]
                     [:vector :string]])
(m/=> drop-hidden   [:=> [:cat [:maybe [:sequential ks/EntryIn]] [:maybe [:sequential :string]]]
                     [:vector ks/EntryIn]])
(m/=> tagged-with?  [:=> [:cat ks/MaybeEntry [:maybe [:sequential :any]]] :boolean])
(m/=> select-tagged [:=> [:cat [:maybe [:sequential ks/EntryIn]] [:maybe [:sequential :any]]]
                     [:sequential ks/EntryIn]])

(m/=> required-tags [:=> [:cat s/ListRequest] [:vector {:min 1} s/Tag]])
(m/=> page-cap      [:=> [:cat s/ListRequest] [:maybe s/PageIndex]])
(m/=> window        [:=> [:cat s/ListRequest] s/Window])
(m/=> plan          [:=> [:cat s/ListRequest] s/FetchPlan])
(m/=> shape         [:=> s/ShapeArgs s/SlimPage])
