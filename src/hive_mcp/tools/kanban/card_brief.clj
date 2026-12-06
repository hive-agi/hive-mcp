(ns hive-mcp.tools.kanban.card-brief
  "The brief a ling starts from when it is spawned on a kanban card: PURE
   renderers from a card map, the ids of the memories the card links, and the
   rules of the plan that owns it, to the brief text. Nothing here reads a
   store; the spawn handler (hive-mcp.tools.agent.spawn) and the DAG
   scheduler (hive-mcp.scheduler.dag-waves) read and pass the data in.

   `dag-prompt` is the prompt `swarm dag start` has always built, kept byte
   for byte for a card with no requires/establishes. `render` is the full
   card brief of a direct `agent spawn kanban_task_id=<id>` with no task.
   `rules-section` cuts the plan's 'Rules for every card' section out of the
   plan memory's markdown."
  (:require [clojure.string :as str]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

(def max-chars
  "Cap of a rendered card brief, in characters (the catchup prefix's cap)."
  10000)

(def none-declared "none declared")

(defn- blank? [s] (str/blank? (str s)))

(defn- ref-line
  "One requires/establishes entry as text: a card id or check name as is, a
   map as `k=v` pairs ({:check \"x\" :sha \"abc\"} -> `check=x sha=abc`)."
  [x]
  (cond
    (map? x) (str/join " " (map (fn [[k v]]
                                  (str (if (keyword? k) (name k) k) "="
                                       (if (keyword? v) (name v) v)))
                                (sort-by (comp str key) x)))
    (keyword? x) (name x)
    :else (str x)))

(defn triple-lines
  "Pure: the Requires and Establishes lines of a card (content :requires and
   :establishes, CBC card triple shape). Each reads `none declared` when the
   card declares nothing."
  [{:keys [requires establishes]}]
  (letfn [(block [label xs]
            (let [xs (if (sequential? xs) xs (when (some? xs) [xs]))]
              (if (seq xs)
                (str label ":\n" (str/join "\n" (map #(str "- " (ref-line %)) xs)))
                (str label ": " none-declared))))]
    (str (block "Requires" requires) "\n" (block "Establishes" establishes))))

(m/=> triple-lines [:=> [:cat [:maybe :map]] :string])

(defn- declares-triple? [card]
  (boolean (or (seq (:requires card)) (seq (:establishes card)))))

(defn dag-prompt
  "Pure: the prompt `swarm dag start` hands a card's ling: the plan rules,
   the title, the pointer to the card and the description. For a card with no
   requires/establishes this is byte-identical to the prompt dag-waves built
   before the renderer moved here; a card that declares either gets its
   Requires/Establishes lines between the pointer and the description."
  [{:keys [task-id title description rules] :as card}]
  (str (when-not (blank? rules)
         (str "Rules for every card of this plan (follow them):\n" rules "\n\n"))
       title
       "\n\nKanban card " task-id ": read it in full with"
       " `project kanban get id=" task-id "` before starting."
       (when (declares-triple? card) (str "\n\n" (triple-lines card)))
       (when-not (blank? description) (str "\n\n" description))))

(m/=> dag-prompt [:=> [:cat [:map [:task-id :any]]] :string])

(defn rules-section
  "Pure: the body of the 'Rules for every card' section of a plan's
   markdown CONTENT (the heading's own line excluded), up to the next heading
   of the same or a higher level. nil when the plan has no such section or it
   is empty."
  [content]
  (when (string? content)
    (let [lines (str/split-lines content)
          head  (fn [l] (re-find #"^(#+)\s+Rules for every card" l))
          idx   (first (keep-indexed (fn [i l] (when (head l) i)) lines))]
      (when idx
        (let [level (count (second (head (nth lines idx))))
              stop? (fn [l] (when-let [[_ hs] (re-find #"^(#+)\s" l)]
                              (<= (count hs) level)))
              body  (take-while (complement stop?) (drop (inc idx) lines))]
          (not-empty (str/trim (str/join "\n" body))))))))

(m/=> rules-section [:=> [:cat :any] [:maybe :string]])

(defn report-line
  "Pure: how the ling reports: one hive memory, then the card to inreview
   naming it."
  [task-id plan-id]
  (str "Report: write ONE hive memory"
       (when-not (blank? plan-id) (str " (kg_refines " plan-id ")"))
       ", then `project kanban update task_id=" task-id
       " new_status=inreview append_description=\"REPORT: <memory id>\"`."
       " No md brief, report or hand-off file."))

(m/=> report-line [:=> [:cat :any :any] :string])

(defn- truncate
  [s n]
  (cond
    (<= (count s) n) s
    (<= n 0) ""
    :else (let [note (str "\n[... truncated, " (- (count s) n)
                          " chars dropped: read the card for the rest]")
                keep (max 0 (- n (count note)))]
            (str (subs s 0 keep) note))))

(defn render
  "Pure: the brief of a ling spawned on CARD with no task.
   CARD is a kanban Task map (:id :title :description, plus content
   :requires / :establishes when the card declares them). OPTS: :linked, the
   ids of the memories the card links (ids only, never content); :rules, the
   owning plan's 'Rules for every card' section; :plan-id, that plan's id.

   Sections, in order: title; the pointer to the card; description;
   Requires and Establishes; linked memory ids; the workspace id; the report
   line; the plan rules. At most `max-chars`: the description is the section
   cut to fit; only when the rest alone is over the cap is the whole text cut."
  ([card] (render card nil))
  ([{:keys [id title description] :as card} {:keys [linked rules plan-id]}]
   (let [sections (fn [desc]
                    (->> [(if (blank? title) (str "Card " id) title)
                          (str "Kanban card " id " is your brief. Re-read it with"
                               " `project kanban get task_id=" id "`.")
                          desc
                          (triple-lines card)
                          (str "Linked memories: "
                               (if (seq linked) (str/join ", " (distinct linked)) "none"))
                          (str "Workspace: " id)
                          (report-line id plan-id)
                          (when-not (blank? rules)
                            (str "Rules for every card of this plan (follow them):\n" rules))]
                         (remove blank?)
                         (str/join "\n\n")))
         desc  (when-not (blank? description) description)
         full  (sections desc)]
     (if (<= (count full) max-chars)
       full
       (let [without (sections nil)
             room    (- max-chars (count without) 2)]
         (if (and desc (pos? room))
           (sections (truncate desc room))
           (truncate without max-chars)))))))

(def RenderOpts
  "render's second argument."
  [:maybe [:map
           [:linked {:optional true} [:maybe [:sequential :any]]]
           [:rules {:optional true} [:maybe :string]]
           [:plan-id {:optional true} :any]]])

(m/=> render [:function
              [:=> [:cat [:map [:id :any]]] :string]
              [:=> [:cat [:map [:id :any]] RenderOpts] :string]])
