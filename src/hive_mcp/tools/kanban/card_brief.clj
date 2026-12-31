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
            [malli.core :as m]
            [hive-mcp.tools.kanban.phase-agents :as pa]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def max-chars
  "Cap of a rendered card brief, in characters (the catchup prefix's cap)."
  10000)

(def max-title-chars
  "Cap of the card title in a rendered card brief, in characters."
  300)

(def max-rules-chars
  "Cap of the plan rules section in a rendered card brief, in characters."
  3000)

(def max-triple-chars
  "Cap of the Requires/Establishes block in a rendered card brief."
  2000)

(def max-linked-chars
  "Cap of the linked-memories line in a rendered card brief."
  1500)

(def none-declared "none declared")

(defn- blank? [s] (str/blank? (str s)))

(defn- one-line
  "S with every run of whitespace, newlines included, folded to one space."
  [s]
  (str/trim (str/replace (str s) #"\s+" " ")))

(defn- safe-cut
  "S cut to at most N UTF-16 units, never between the two halves of a
   surrogate pair: an emoji or other astral character is kept or dropped
   whole."
  [^String s n]
  (let [n (max 0 (long n))]
    (if (<= (count s) n)
      s
      (subs s 0 (if (and (pos? n) (Character/isHighSurrogate (.charAt s (dec n))))
                  (dec n)
                  n)))))

(defn- truncate
  "S cut to at most N characters; a cut ends with a note naming how much was
   dropped and WHERE the rest can be read."
  ([s n] (truncate s n "read the card for the rest"))
  ([s n where]
   (let [note (fn [dropped] (str "\n[... truncated, " dropped " chars dropped: " where "]"))]
     (cond
       (<= (count s) n) s
       (<= n (count (note (count s)))) (safe-cut s n)
       :else (let [kept (safe-cut s (- n (count (note (count s)))))]
               (str kept (note (- (count s) (count kept)))))))))

(defn- ref-line
  "One requires/establishes entry as text on one line: a card id or check
   name as is, a map as `k=v` pairs ({:check \"x\" :sha \"abc\"} ->
   `check=x sha=abc`)."
  [x]
  (one-line
   (cond
     (map? x) (str/join " " (map (fn [[k v]]
                                   (str (if (keyword? k) (name k) k) "="
                                        (if (keyword? v) (name v) v)))
                                 (sort-by (comp str key) x)))
     (keyword? x) (name x)
     :else (str x))))

(defn triple-lines
  "Pure: the Requires and Establishes lines of a card (content :requires and
   :establishes, CBC card triple shape). Each reads `none declared` when the
   card declares nothing; each entry is folded to one line."
  [{:keys [requires establishes]}]
  (letfn [(block [label xs]
            (let [xs (if (sequential? xs) xs (when (some? xs) [xs]))]
              (if (seq xs)
                (str label ":\n" (str/join "\n" (map #(str "- " (ref-line %)) xs)))
                (str label ": " none-declared))))]
    (str (block "Requires" requires) "\n" (block "Establishes" establishes))))

(m/=> triple-lines [:=> [:cat [:maybe :map]] :string])

(def max-phase-agents-chars
  "Cap of the phase-agents block in a rendered card brief."
  1200)

(def phase-agents-label
  "Heading of the phase-agents block in a rendered card brief."
  "Phase agents:")

(defn- profile-line
  "One phase's agent spec on one line: an inline profile as `k=v` pairs,
   sorted by key, or a reference as `ref=<x>`."
  [spec]
  (let [m (pa/normalize spec)]
    (if (contains? m :profile/ref)
      (let [r (pa/ref-of m)]
        (str "ref=" (if (keyword? r) (name r) r)))
      (str/join " " (map (fn [[k v]]
                           (str (if (keyword? k) (name k) k) "="
                                (if (and (sequential? v) (not (string? v)))
                                  (str/join "," (map #(if (keyword? %) (name %) %) v))
                                  (if (keyword? v) (name v) v))))
                         (sort-by (comp str key) m))))))

(defn phase-agents-lines
  "Pure: the `Phase agents:` block of a card brief — one line per declared
   phase, the phase name then its agent spec — or nil when the card declares
   no valid :phase-agents. The card's :phase-agents field may sit on the card
   map or inside its :content (the kanban entry content), keyword or string
   keys. Phases are open keywords, listed sorted by name; a phase value is an
   inline {:provider :model :effort :presets :role} profile or a
   {:profile/ref x} reference, rendered as declared. Reads no store."
  [card]
  (let [pa-map (pa/declared card)]
    (when (seq pa-map)
      (str phase-agents-label "\n"
           (str/join "\n" (map (fn [[k v]] (str "- " (name k) ": " (profile-line v)))
                               (sort-by (comp name key) pa-map)))))))

(m/=> phase-agents-lines [:=> [:cat :any] [:maybe :string]])

(m/=> phase-agents-lines [:=> [:cat [:maybe :map]] [:maybe :string]])

(def max-attachments-chars
  "Cap of the attached images block in a rendered card brief."
  1500)

(defn- attachments-lines
  "The attached images of CARD, one line each: path, role and caption. nil
   when the card has none."
  [{:keys [attachments]}]
  (when (seq attachments)
    (str "Attached images (open the file to see one):\n"
         (str/join "\n" (map (fn [{:keys [path role caption]}]
                               (str "- " (one-line path)
                                    (when-not (blank? role) (str " (" (one-line role) ")"))
                                    (when-not (blank? caption) (str ": " (one-line caption)))))
                             attachments)))))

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
   of the same or a higher level. A `#` line inside a fenced code block is
   not a heading. nil when the plan has no such section or it is empty."
  [content]
  (when (string? content)
    (let [lines (str/split-lines content)
          head  (fn [l] (re-find #"^(#+)\s+Rules for every card" l))
          idx   (first (keep-indexed (fn [i l] (when (head l) i)) lines))]
      (when idx
        (let [level  (count (second (head (nth lines idx))))
              fence? (fn [l] (re-find #"^\s*(```|~~~)" l))
              stop?  (fn [l] (when-let [[_ hs] (re-find #"^(#+)\s" l)]
                               (<= (count hs) level)))
              body   (loop [ls (drop (inc idx) lines) in-fence? false acc []]
                       (if-let [l (first ls)]
                         (cond
                           (fence? l)                      (recur (rest ls) (not in-fence?) (conj acc l))
                           (and (not in-fence?) (stop? l)) acc
                           :else                           (recur (rest ls) in-fence? (conj acc l)))
                         acc))]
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

(defn- workspace-line
  "The last line of a card brief: the card's working memory and how to open it."
  [id]
  (str "Working memory of this card: `memory command=\"workspace activate\" workspace="
       id "`"))

(defn- omitted-line
  "The line naming the parts of the brief that were not read in time, or nil."
  [id omitted]
  (when (seq omitted)
    (str "Left out of this brief (not read in time): " (str/join ", " omitted)
         ". Read the card with `project kanban get task_id=" id "` and its links for them.")))

(defn- fence-marker
  "A code fence TEXT cannot close: one backtick longer than its longest run
   of backticks, and at least three."
  [text]
  (apply str (repeat (max 3 (inc (reduce max 0 (map count (re-seq #"`+" (str text)))))) \`)))

(def ^:private description-label
  "Card description (the card author's text, between the fences):")

(defn- title-line
  [id title]
  (let [t (one-line title)]
    (cond
      (blank? t)                      (str "Card " id)
      (<= (count t) max-title-chars)  t
      :else                           (str (safe-cut t (- max-title-chars 3)) "..."))))

(defn render
  "Pure: the brief of a ling spawned on CARD with no task.
   CARD is a kanban Task map (:id :title :description, plus content
   :requires / :establishes when the card declares them, and :phase-agents
   when the card declares per-phase agent profiles). OPTS: :linked, the
   ids of the memories the card links (ids only, never content); :rules, the
   card's own plan's 'Rules for every card' section; :plan-id, that plan's
   id; :omitted, the names of the parts that were not read in time.

   Sections, in order: title (one line); the pointer to the card; the
   description, fenced so the card author's text cannot pass for a host
   section; the attached images (:attachments, only when the card has any);
   Requires and Establishes; the Phase agents block (only when the
   card declares :phase-agents); linked memory ids; what was left out; the
   plan rules; the report line; and, always last, the workspace line.
   Title, triple, phase agents, links and rules have caps of their own; the
   description is what is cut to keep the whole within `max-chars`. Cuts
   never split a surrogate pair."
  ([card] (render card nil))
  ([{:keys [id title description] :as card} {:keys [linked rules plan-id omitted]}]
   (let [sections (fn [desc]
                    (->> [(title-line id title)
                          (str "Kanban card " id " is your brief. Re-read it with"
                               " `project kanban get task_id=" id "`.")
                          desc
                          (some-> (attachments-lines card)
                                  (truncate max-attachments-chars
                                            (str "`project kanban attachments task_id=" id "`")))
                          (truncate (triple-lines card) max-triple-chars)
                          (some-> (phase-agents-lines card)
                                  (truncate max-phase-agents-chars))
                          (truncate (str "Linked memories: "
                                         (if (seq linked) (str/join ", " (distinct linked)) "none"))
                                    max-linked-chars)
                          (omitted-line id omitted)
                          (when-not (blank? rules)
                            (str "Rules for every card of this plan (follow them):\n"
                                 (truncate rules max-rules-chars
                                           (if (blank? plan-id)
                                             "read the plan for the rest"
                                             (str "read plan " plan-id " for the rest")))))
                          (report-line id plan-id)
                          (workspace-line id)]
                         (remove blank?)
                         (str/join "\n\n")))
         fence    (fence-marker description)
         wrap     (fn [d] (str description-label "\n" fence "text\n" d "\n" fence))
         without  (sections nil)
         room     (- max-chars (count without) 2 (count (wrap "")))
         out      (cond
                    (blank? description) without
                    (<= (+ (count without) 2 (count (wrap description))) max-chars)
                    (sections (wrap description))
                    (pos? room) (sections (wrap (truncate description room)))
                    :else without)]
     (if (<= (count out) max-chars) out (truncate out max-chars)))))

(def RenderOpts
  "render's second argument."
  [:maybe [:map
           [:linked {:optional true} [:maybe [:sequential :any]]]
           [:rules {:optional true} [:maybe :string]]
           [:plan-id {:optional true} :any]
           [:omitted {:optional true} [:maybe [:sequential :string]]]]])

(m/=> render [:function
              [:=> [:cat [:map [:id :any]]] :string]
              [:=> [:cat [:map [:id :any]] RenderOpts] :string]])
