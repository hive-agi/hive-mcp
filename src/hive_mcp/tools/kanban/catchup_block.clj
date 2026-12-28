(ns hive-mcp.tools.kanban.catchup-block
  "The kanban contribution to catchup: bucket counts and the most recent
   todos of the caller's project and its descendants, registered as a
   catchup block (hive-spi.catchup.registry) under :kanban."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [ok ok? let-ok try-effect*]]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.project.scope :as project-scope]
            [hive-mcp.tools.catchup.block-cache :as bc]
            [hive-mcp.tools.catchup.caller :as catchup-caller]
            [hive-mcp.tools.catchup.scope-filter :as sf]
            [hive-mcp.tools.kanban.claim :as claim]
            [hive-mcp.tools.kanban.list.plan :as list-plan]
            [hive-mcp.tools.kanban.list.source :as src]
            [hive-mcp.tools.kanban.transitions :as kt]
            [hive-mcp.tools.memory-kanban.query :as mkq]
            [hive-spi.catchup.registry :as blocks]
            [hive-mcp.tools.kanban.schema :as ks]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def empty-summary
  "The block's value when the board cannot be read."
  {:counts {} :recent-todos []})

(defn- entry-title [e]
  (or (get-in e [:content :title])
      (when (string? (:content e))
        (first (str/split-lines (:content e))))
      "(no title)"))

(def status-buckets
  "Count bucket per status tag, in display order."
  [[:todo "todo"] [:inprogress "doing"] [:inreview "review"] [:done "done"]])

(defn board-view
  "What the block reads for PROJECT-ID: {:scope-spec :view}. :scope-spec asks
   an IBoardSource for the board; :view ({:scope-tags :visible-ids}) is what
   `gate-board` admits from it, nil for an ungated read.
     - a project: its own and its descendants' cards, never its ancestors',
       under the HCR view (`sf/hcr-view`) over those same projects;
     - \"global\": the cards stored under project_id \"global\", minus those
       tagged `scope:project:X` for a project X;
     - nil: the whole board, ungated."
  [project-id]
  (cond
    (sf/in-project? project-id)
    (let [ids (vec (distinct (cons project-id (project-scope/descendant-scopes project-id))))]
      {:scope-spec {:project-id           project-id
                    :include-descendants? true
                    :include-ancestors?   false}
       :view       (sf/hcr-view project-id ids (map project-scope/scope->tag ids))})

    (= "global" project-id)
    {:scope-spec {:project-id           "global"
                  :include-descendants? false
                  :include-ancestors?   false}
     :view       {:scope-tags  #{"scope:project:global"}
                  :visible-ids #{"global"}}}

    :else
    {:scope-spec {:project-id           nil
                  :include-descendants? true
                  :include-ancestors?   false}
     :view       nil}))

(defn gate-board
  "The ENTRIES `sf/hcr-visible?` admits under VIEW ({:scope-tags
   :visible-ids}); every entry when VIEW is nil."
  [view entries]
  (vec (if view
         (sf/scope-filter-entries entries (:scope-tags view) (:visible-ids view))
         entries)))

(defn- tagged? [entry tag] (boolean (some #{tag} (:tags entry))))

(defn summarize-board
  "Summary of the gated board ENTRIES: {:counts {bucket n} :projects n
   :recent-todos [...]}. A card counts in every `status-buckets` bucket whose
   tag it carries; :projects is the number of distinct projects (scope tag,
   else :project-id); :recent-todos are the ten most recently :updated todo
   cards as {:id :title :tags}."
  [entries]
  {:counts       (into {} (map (fn [[k tag]] [k (count (filter #(tagged? % tag) entries))]))
                       status-buckets)
   :projects     (count (distinct (keep #(or (kt/extract-project-id-from-tags %) (:project-id %))
                                        entries)))
   :recent-todos (->> entries
                      (filter #(tagged? % "todo"))
                      (sort-by :updated #(compare %2 %1))
                      (take 10)
                      (mapv (fn [e] {:id (:id e) :title (entry-title e) :tags (:tags e)})))})

(def held-statuses
  "Status tags of a card its claim holder is still working: doing and review."
  ["doing" "review"])

(def held-cap
  "Most held cards the block lists for one caller."
  10)

(defn held-cards
  "The claimed cards of the gated board ENTRIES that sit in doing or review,
   as [{:id :title :status :owner}], doing first, then review, each by id.
   A claim is cleared on a move to todo or done, so these are live claims."
  [entries]
  (vec (for [status held-statuses
             e      (sort-by (comp str :id) entries)
             :when  (tagged? e status)
             :let   [owner (:owner (claim/claim-of (kt/entry-content e)))]
             :when  owner]
         {:id (:id e) :title (entry-title e) :status status :owner owner})))

(def title-cap
  "Most title characters a held card carries in the block; a longer title is
   cut there and ends with an ellipsis. The kanban block is pinned in the
   catchup inline budget, so ten uncapped titles would shed other blocks."
  80)

(defn- cap-title
  "TITLE cut to `title-cap` characters plus an ellipsis when longer; any
   other value as given."
  [title]
  (if (and (string? title) (> (count title) title-cap))
    (str (subs title 0 title-cap) "…")
    title))

(defn- caller-keys
  "The `claim/owner-key`s CALLER names: one id, or a collection of candidate
   ids (see `caller-candidates`). Blank and nil ids name nothing."
  [caller]
  (into #{} (keep claim/owner-key) (if (sequential? caller) caller [caller])))

(defn- caller-candidates
  "The ids a block CTX caller may hold claims under, most specific first:
   the session agent id (`ctx/current-session-agent-id`, the id a claim is
   recorded under and `kanban list claimed_by=me` resolves to), then the raw
   transport `:caller-id`, then its `<slave-id>` when it reads
   `<slave-id>:<pid>` (`catchup.caller/caller-id-candidates`). The bare
   coordinator role is never a candidate: it is shared by every session."
  [{:keys [session-agent-id caller-id]}]
  (into [] (comp (remove nil?)
                 (remove #{ctx/coordinator-role})
                 (distinct))
        (cons session-agent-id
              (when caller-id (catchup-caller/caller-id-candidates caller-id)))))

(defn cards-held-by
  "The HELD cards (see `held-cards`) whose owner is CALLER, compared through
   `claim/owner-key`, as [{:id :title :status}], at most `held-cap`, each
   title capped at `title-cap` characters. CALLER is one id or a collection
   of candidate ids, any of which matches. [] when CALLER names no id."
  [held caller]
  (if-let [me (not-empty (caller-keys caller))]
    (into [] (comp (filter #(contains? me (claim/owner-key (:owner %))))
                   (map #(-> (select-keys % [:id :title :status])
                             (update :title cap-title)))
                   (take held-cap))
          held)
    []))

(defn gather-board
  "Bucket counts, project count and the ten most recently updated todos of
   PROJECT-ID's board (see `board-view`), plus :held (`held-cards`), read in
   one fetch from `mkq/*board-source*` and gated by `gate-board`. Cards
   carrying a `list-plan/default-hidden-tags` tag are not counted.

   The empty summary (with :scope-tag and :held []) when the board read
   fails."
  [project-id]
  (let [scope-tag    (when project-id (str "scope:project:" project-id))
        empty-result (assoc empty-summary :scope-tag scope-tag :held [])
        {:keys [scope-spec view]} (board-view project-id)
        result (let-ok [board (try-effect* :kanban/board-failed
                                (src/scoped-board mkq/*board-source* scope-spec
                                                  {:required-tags ["kanban"]
                                                   :window        list-plan/whole-board}))]
                 (let [gated (-> (:entries board)
                                 (list-plan/select-tagged ["kanban"])
                                 (list-plan/drop-hidden list-plan/default-hidden-tags)
                                 (->> (gate-board view)))]
                   (ok (assoc (summarize-board gated) :held (held-cards gated)))))]
    (if (ok? result) (merge empty-result (:ok result)) empty-result)))

(defn gather-kanban-summary
  "`gather-board` without :held: {:counts {:todo n :inprogress n :inreview n
   :done n} :projects n :recent-todos [{:id :title :tags} ...] :scope-tag
   str-or-nil}; the empty summary (with :scope-tag) when the board read
   fails."
  [project-id]
  (dissoc (gather-board project-id) :held))

(def ^:private hint
  "Kanban summary for current project scope. Use mcp__hive__project kanban list status=todo|inprogress for full rows.")

(defn catchup-section
  "The catchup section for SUMMARY: nil when the board is empty (an empty
   board is not news), else the summary with its usage hint."
  [{:keys [counts recent-todos] :as summary}]
  (when (or (pos? (apply + (vals (or counts {}))))
            (seq recent-todos))
    (assoc summary :hint hint)))

(defn caller-section
  "The catchup section for the board SUMMARY (`gather-board`, with :held) as
   CALLER-ID sees it. When the caller holds cards in doing or review they
   come FIRST, under :my-cards [{:id :title :status}], then the counts and
   the recent todos as `catchup-section` answers them. The byte backstop
   (`catchup.format/enforce-block-budget`) trims the LAST vector first, so a
   tight budget cuts recent todos before the caller's own cards. With held
   cards the recent todos drop their :tags ({:id :title}), so the pinned
   block stays small. Without held cards the section is exactly
   `catchup-section`'s."
  [summary caller-id]
  (let [mine (cards-held-by (:held summary) caller-id)
        base (catchup-section (dissoc summary :held))]
    (if (seq mine)
      (-> (into (array-map :my-cards mine)
                (or base (assoc (dissoc summary :held) :hint hint)))
          (update :recent-todos #(mapv (fn [t] (dissoc t :tags)) %)))
      base)))

(def board-policy
  "Cache policy of the per-project board read the block cuts every caller's
   view from: the block cache's default numbers, dropped by any kanban write."
  (assoc bc/default-block-policy :drop-tags #{"kanban"}))

(defn cached-board
  "`gather-board` for PROJECT-ID through the catchup block cache, keyed by
   project only: one board scan serves every caller on the project."
  [project-id]
  (bc/cached [:kanban-board project-id] board-policy #(gather-board project-id)))

(def block
  "The catchup block contribution. Reads :project-id, :session-agent-id and
   :caller-id from the context; the caller's cards are those claimed under
   any of `caller-candidates`. The board scan is cached per project
   (`cached-board`); the section, which lists the caller's own doing/review
   cards first, is cached per project and caller. A kanban-tagged write drops
   both."
  {:block/id    :kanban
   :block/fn    (fn [{:keys [project-id] :as ctx}]
                  (caller-section (cached-board project-id) (caller-candidates ctx)))
   :block/order 40
   :block/cache {:key-by [:project-id :session-agent-id :caller-id] :drop-tags #{"kanban"}}})

(defn register!
  "Install the kanban block in the catchup block registry. Returns it."
  []
  (blocks/register-block! block))

(m/=> gather-kanban-summary [:=> [:cat [:maybe :string]] ks/Summary])
(m/=> gather-board [:=> [:cat [:maybe :string]] [:map [:held [:vector ks/HeldCard]]]])
(m/=> held-cards [:=> [:cat [:maybe [:sequential ks/EntryIn]]] [:vector ks/HeldCard]])
(m/=> cards-held-by [:=> [:cat [:maybe [:sequential ks/HeldCard]] :any] [:vector ks/MyCard]])
(m/=> caller-section [:=> [:cat ks/SummaryIn :any] ks/Section])
(m/=> cached-board [:=> [:cat [:maybe :string]] [:map [:held [:vector ks/HeldCard]]]])
(m/=> catchup-section [:=> [:cat ks/SummaryIn] ks/Section])
(m/=> register! [:=> [:cat] ks/CatchupBlock])
(m/=> board-view [:=> [:cat [:maybe ks/ProjectId]] ks/BoardView])
(m/=> gate-board [:=> [:cat ks/BoardGate [:maybe [:sequential ks/EntryIn]]] [:vector ks/EntryIn]])
(m/=> summarize-board [:=> [:cat [:maybe [:sequential ks/EntryIn]]] ks/BoardSummary])
