(ns hive-mcp.tools.consolidated.transcript
  "MCP transcript supertool: query agent conversation transcripts.

   Commands: help, list, runs, find, digest, query, tail, since, stats,
   replay, report.

   Entries carry a 120-char `preview` by default; `full true` returns each
   entry's whole `content`, `max_chars N` returns up to N chars of it. Every
   entry names its tool calls (`tool_calls`) and is marked `empty true` when
   it has neither text nor tool calls. `report` is what a coordinator reads
   when a ling finishes: its last assistant text in full, turn count, how the
   transcript ends, and the last tool result. `runs` lists the chat-point
   runs a spawn's `resume {run_id}` continues; each `list` row carries its
   agent's newest `run_id`.

   Reads go through the `TranscriptSource` port
   (hive-mcp.agent.transcript-source), which covers legacy JSONL files and
   the Datalevin stores headless hive-agent lings write, and the `:runs`
   port over hive-agent's chat-point store (see `handle-transcript`). Params
   are coerced at this boundary (strings and numbers alike), and every
   failure, thrown or returned, leaves as an MCP error envelope."
  (:require [hive-mcp.agent.transcript-query :as tq]
            [hive-mcp.agent.transcript-insight :as ti]
            [hive-mcp.agent.transcript-source :as src]
            [hive-mcp.tools.memory-kanban.transcript-card :as tcard]
            [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-mcp.tools.core :as tcore]
            [malli.core :as m]
            [hive-mcp.resilience.swallow :as swallow]))

;; =============================================================================
;; Query Execution
;; =============================================================================

(declare run-find)

(defn- execute-query
  "Run a TranscriptQuery against `source`. Returns a Result. `ctx` carries
   what the cross-run variants need: {:selection [listing rows] :opts {...}}."
  ([source query] (execute-query source query {}))
  ([source query ctx]
  (adt-case tq/TranscriptQuery query
    :query/by-agent (src/read-entries source (:agent-id query))
    :query/by-time  (r/err :transcript/not-implemented
                           {:message "time-range query is not implemented"})
    :query/since    (r/map-ok (src/read-entries source (:agent-id query))
                              (fn [es] (filterv #(> (src/entry-turn %) (:turn query)) es)))
    :query/tail     (r/map-ok (src/read-entries source (:agent-id query))
                              (fn [es] (vec (take-last (:n query) es))))
    ;; :run-id (optional) selects one run; :known-runs (ctx) are the run ids
    ;; the chat-point index records for this agent id. See ti/final-report.
    :query/report   (r/map-ok (src/read-entries source (:agent-id query))
                              #(ti/final-report (:agent-id query) %
                                                {:run-id     (:run-id query)
                                                 :known-runs (:known-runs ctx)}))
    :query/digest   (r/map-ok (src/read-entries source (:agent-id query))
                              #(ti/digest (:agent-id query) %))
    :query/find     (run-find source (:query query) ctx))))

(defn- err-message
  "Human text for an err Result."
  [res]
  (or (:message res) (pr-str res)))

(m/=> err-message [:=> [:cat [:map [:message {:optional true} [:maybe :string]]]] :string])

;; =============================================================================
;; Response Formatting
;; =============================================================================

(def ^:private entry-role ti/entry-role)
(def ^:private entry-content ti/entry-content)
(def ^:private preview-chars ti/preview-chars)
(def ^:private clip ti/clip)
(def ^:private entry-turn ti/entry-turn)
(def ^:private entry-tool-names ti/entry-tool-names)
(def ^:private entry-empty? ti/entry-empty?)

(defn- format-entry-compact
  "One entry for list responses. `mode` is {:full? bool :max-chars int?}:
   the default gives a 120-char `preview`; `:full?` gives the whole
   `content`; `:max-chars` gives up to that many chars of it (with
   `truncated true` when it was cut). Tool-call names and an `empty`
   flag are added whenever they apply."
  ([entry] (format-entry-compact entry {}))
  ([entry {:keys [full? max-chars]}]
   (let [content (entry-content entry)
         names   (entry-tool-names entry)
         base    {:role (entry-role entry) :turn (entry-turn entry)}]
     (cond-> (cond
               full?     (assoc base :content content)
               max-chars (cond-> (assoc base :content (clip content max-chars))
                           (> (count content) max-chars) (assoc :truncated true))
               :else     (assoc base :preview (clip content preview-chars)))
       (seq names)          (assoc :tool_calls names)
       (entry-empty? entry) (assoc :empty true)))))

(def final-report
  "Pure: the final report of a ling read from its transcript entries.
   See hive-mcp.agent.transcript-insight/final-report."
  ti/final-report)

(defn- format-replay
  "Format entries as markdown conversation."
  [entries agent-id]
  (let [header (format "## Transcript: %s (%d entries)\n\n" agent-id (count entries))]
    (->> entries
         (map #(format "**[%s]** %s\n" (or (entry-role %) "?") (entry-content %)))
         (str/join "\n")
         (str header))))

(def ^:private cost-note
  (str "total-cost sums the cost-usd stored on each entry. hive-agent's bb loop "
       "(hive-agent.loop.bb-agentic/record-entry!) writes 0.0 there and never meters "
       "usage, so headless lings read 0.0 here whatever they spent."))

(defn- compute-stats
  "Compute transcript statistics from entries."
  [entries agent-id]
  {:agent-id   agent-id
   :total      (count entries)
   :by-role    (frequencies (map entry-role entries))
   :turns      (apply max 0 (keep #(or (:turn %) (:transcript/turn %)) entries))
   ;; hive-agent's bb loop records :cost-usd 0.0 on every entry, so this sum
   ;; is 0.0 for headless lings whatever their model; see cost-note.
   :total-cost (reduce + 0.0 (keep #(or (:cost_usd %) (:transcript/cost-usd %)) entries))
   :cost-note  cost-note})

(defn- entries-response
  ([agent-id entries] (entries-response agent-id entries {}))
  ([agent-id entries mode]
   (tcore/mcp-json {:entries  (mapv #(format-entry-compact % mode) entries)
                    :count    (count entries)
                    :agent-id agent-id})))

;; =============================================================================
;; Param coercion
;; =============================================================================

(defn- with-int-param
  "Coerce an integer MCP param, then call `f` with it.
   A number or numeric string becomes an int, nil takes `default`, anything
   else is an MCP error naming the param."
  [value param-name default f]
  (let [{:keys [ok error]} (tcore/coerce-int value param-name default)]
    (if error
      (tcore/mcp-error error)
      (f (int ok)))))

(defn- truthy? [v]
  (or (true? v) (and (string? v) (contains? #{"true" "1" "yes"} (str/lower-case (str/trim v))))))

(defn- with-content-mode
  "Coerce `full` and `max_chars` into {:full? :max-chars}, then call `f`.
   A bad `max_chars` is an MCP error naming it."
  [full max-chars f]
  (if (nil? max-chars)
    (f {:full? (truthy? full)})
    (let [{:keys [ok error]} (tcore/coerce-int max-chars :max_chars nil)]
      (cond
        error         (tcore/mcp-error error)
        (not (pos? ok)) (tcore/mcp-error "transcript: `max_chars` must be a positive integer")
        :else         (f {:full? (truthy? full) :max-chars (long ok)})))))

(defn- with-agent-id
  "Call `f` with a non-blank agent id string, else an MCP error naming agent_id."
  [agent-id f]
  (let [s (some-> agent-id str str/trim)]
    (if (str/blank? s)
      (tcore/mcp-error "transcript: `agent_id` is required")
      (f s))))

(defn- run-query
  "Execute `query` and render the ok value with `render`, or an MCP error."
  ([source query render] (run-query source query {} render))
  ([source query ctx render]
  (let [res (execute-query source query ctx)]
    (if (r/ok? res)
      (render (:ok res))
      (tcore/mcp-error (err-message res))))))

;; =============================================================================
;; MCP Command Router
;; =============================================================================

(def ^:private content-params
  "Params that choose how much of each entry's text comes back."
  ["full" "max_chars"])

(def ^:private help-response
  {:tool     "transcript"
   :entry-shape (str "Each entry: role, turn, preview (first 120 chars) or content (with full/max_chars), "
                     "tool_calls [names] when it called tools, empty true when it has neither text nor tool calls.")
   :options  {"full"      "true: return each entry's whole content instead of the 120-char preview"
              "max_chars" "N: return up to N chars of content (truncated true when cut)"}
   :filters  {"agent"   "agent id prefix, or a glob with * / ?"
              "project" "project id (exact)"
              "parent"  "spawning coordinator/ling id (exact)"
              "since"   (str "30m, 2h, 1d, or an ISO-8601 instant. On find it keeps the ENTRIES whose own timestamp is at or after it "
                             "(entries with no timestamp are left out); on list|runs|digest it keeps the transcripts or runs last modified at or after it")
              "limit"   "max rows/hits (default 25; 100 entries with card)"
              "card"    (str "kanban card id: list/find select exactly the card's exchanges: the agents and runs its tags name "
                             "(ling:<agent-id>, chat-run:<uuid>, agent-session:coordinator:<8hex>), its claim owner, and the "
                             "chat-point runs spawned on it; entries recorded on another card are left out, and a coordinator's "
                             "entries are clipped to claim.since .. the card's move to review or done")}
   :commands [{:command "list"   :params ["agent" "project" "parent" "since" "limit" "card"]
               :description (str "Transcripts, newest first: agent project parent turns modified ending run_id (the agent's newest chat-point run, null when none; matched = total before limit). "
                                 "With card: the card's agents only, each with its card entries count, turns, ending and the card's run_ids; plus runs and window")}
              {:command "runs"   :params ["agent" "project" "parent" "since" "limit"]
               :description "Chat-point runs, newest first: run_id agent project parent parent_point {run_id seq turn} model created tip {seq turn} ended. agent spawn resume={run_id} continues any of them, dead lings included"}
              {:command "find"   :params ["query" "role" "tool" "agent" "project" "parent" "since" "limit" "runs" "card" "full" "max_chars"]
               :description (str "Cross-run search. query: substring (case-insensitive) or /regex/[i]; role assistant|tool|user; tool: tool name; runs: newest runs scanned (default 50). Hits: agent run turn role tool snippet. "
                                 "With card: query is optional; answers the card's entries in time order (agent role turn at, a preview, or content with full/max_chars, and snippets when a query is given), plus agents, runs, window, skipped (store not opened) and missing (no transcript)")}
              {:command "digest" :params (into ["agent" "parent" "project" "since" "limit"] content-params)
               :description "What a ling did: tools, files written, shell commands by class, commits, test runs, errors, idle gap, final report. With parent or an agent glob: one compact row per ling"}
              {:command "query"  :params (into ["agent_id"] content-params)        :description "Full conversation entries"}
              {:command "tail"   :params (into ["agent_id" "n"] content-params)    :description "Last N entries (default 10)"}
              {:command "since"  :params (into ["agent_id" "turn"] content-params) :description "Entries after turn"}
              {:command "report" :params ["agent_id" "run_id"] :description "A finished ling's final report: last assistant text in full, turns, ending (text|tool-calls|error|unknown), last tool result preview. run_id selects one run of a reused agent id; without it, entries spanning several runs answer status transcript/ambiguous-runs with run_ids"}
              {:command "stats"  :params ["agent_id"]        :description "Turn count, cost, role breakdown"}
              {:command "replay" :params ["agent_id"]        :description "Formatted markdown conversation"}]})

;; =============================================================================
;; Selection: list filters (boundary: one listing read + parent lookups)
;; =============================================================================

(def ^:private default-list-limit 25)
(def ^:private default-find-runs 50)

(defn- trimmed-param
  "The param `k` of `params` as trimmed non-blank text, or nil."
  [params k]
  (some-> (get params k) str str/trim not-empty))

(defn- with-limit
  "Coerce `limit` (default `default`) to a positive int, then call `f`."
  [value param default f]
  (with-int-param value param default
    (fn [n] (if (pos? n) (f n) (tcore/mcp-error (str "transcript: `" (name param) "` must be positive"))))))

(defn- with-filters
  "Coerce the listing filters into ti/select-listing opts, then call `f`.
   A bad `since` is an MCP error naming it. `agent_id` is not a filter: the
   MCP bridge injects the caller's id under that key on every call."
  [{:keys [agent id project project_id parent since]} now-ms f]
  (let [since-ms (ti/parse-since since now-ms)]
    (if (:error since-ms)
      (tcore/mcp-error (:error since-ms))
      (f {:agent    (or agent id)
          :project  (some-> (or project project_id) str str/trim not-empty)
          :parent   (some-> parent str str/trim not-empty)
          :since-ms since-ms}))))

(defn- select-runs
  "Result<[row]>: the collapsed listing, parent-annotated when a parent
   filter asks for it, filtered and capped by `opts`."
  [source parents opts]
  (r/map-ok (src/list-transcripts source)
            (fn [rows]
              (let [rows (ti/collapse-listing rows)
                    rows (if (:parent opts)
                           (map #(assoc % :parent (src/parent-of parents (:agent-id %))) rows)
                           rows)]
                (ti/select-listing rows opts)))))

(defn- run-summary
  "{:turns :ending} of one run, read through `source`; {:status kw} when
   its store was deliberately not opened (busy/unknown); {} when unreadable."
  [source agent-id]
  (let [res (src/read-entries source agent-id)]
    (cond
      (r/ok? res)        {:turns (ti/max-turn (:ok res)) :ending (ti/ending (:ok res))}
      (src/unopened? res) {:status (:error res)}
      :else              {})))

(defn- latest-runs
  "{agent-id run-id}: each agent's newest chat-point run, read through
   `runs`; {} when the store is unreadable, so a listing never fails on it."
  [runs]
  (let [res ((:list-runs runs))]
    (if-not (r/ok? res)
      (do (log/warn "[transcript] chat-point runs unreadable:" (err-message res)) {})
      (->> (:ok res)
           (filter :agent-id)
           (sort-by #(or (:created %) 0))
           (reduce #(assoc %1 (:agent-id %2) (:run-id %2)) {})))))

(defn- known-runs-of
  "Run ids the chat-point index records for `agent-id`, read through `runs`;
   [] when the index is unreadable, so `report` never fails on it (it then
   relies on the run ids the entries themselves carry)."
  [runs agent-id]
  (let [res ((:list-runs runs))]
    (if-not (r/ok? res)
      (do (log/warn "[transcript] chat-point runs unreadable:" (err-message res)) [])
      (into [] (comp (filter #(= agent-id (:agent-id %))) (keep :run-id) (map str))
            (:ok res)))))

(defn- list-row
  "Wire projection of one listing row: strings and numbers only, plus a
   keyword :status when the run's store was not opened. `latest` is
   {agent-id run-id}; `summary` is (fn [agent-id]) -> run-summary."
  [summary parents latest row]
  (let [{:keys [turns ending status]} (summary (:agent-id row))]
    (cond-> {:agent    (:agent-id row)
             :project  (:project-id row)
             :parent   (or (:parent row) (src/parent-of parents (:agent-id row)))
             :turns    turns
             :modified (ti/iso (:modified row))
             :ending   ending
             :run_id   (get latest (:agent-id row))}
      status (assoc :status (subs (str status) 1)))))

(defn- with-listing
  "Coerce the listing filters and `limit` (default 25) of `params`, then
   call `f` with the filter opts and the limit. A bad param is an MCP error
   naming it."
  [params now-ms f]
  (with-filters params now-ms
    (fn [opts]
      (with-limit (:limit params) :limit default-list-limit
        (fn [limit] (f opts limit))))))

(defn- result->json
  "The MCP envelope of a Result: its ok value as JSON, its error as text."
  [res]
  (if (r/ok? res)
    (tcore/mcp-json (:ok res))
    (tcore/mcp-error (err-message res))))

(defn- list-body
  "The wire body of a listing page: each of the first `limit` `matched` rows
   with its run summary, read once per agent so a store is never opened
   twice, and its newest run id."
  [source parents runs matched limit]
  (let [page    (take limit matched)
        latest  (if (seq page) (latest-runs runs) {})
        summary (memoize #(run-summary source %))]
    {:transcripts (mapv #(list-row summary parents latest %) page)
     :count       (count page)
     :matched     (count matched)}))

(defn- list-response [source parents runs params now-ms]
  (with-listing params now-ms
    (fn [opts limit]
      (result->json (r/map-ok (select-runs source parents opts)
                              #(list-body source parents runs % limit))))))

;; =============================================================================
;; runs: chat-point runs a spawn's resume can continue
;; =============================================================================

(defn- run-wire
  "Wire projection of one run summary, its tip read through `runs`."
  [runs parents {:keys [run-id agent-id parent-point created] :as row}]
  (let [tip (let [res ((:run-tip runs) run-id)] (when (r/ok? res) (:ok res)))]
    {:run_id       run-id
     :agent        agent-id
     :project      (:project-id row)
     :parent       (or (:parent row) (when agent-id (src/parent-of parents agent-id)))
     :parent_point (when parent-point
                     {:run_id (:run-id parent-point) :seq (:seq parent-point) :turn (:turn parent-point)})
     :model        (:model row)
     :created      (some-> created ti/iso)
     :tip          (when tip (select-keys tip [:seq :turn]))
     :ended        (boolean (:ended? tip))}))

(defn- runs-body
  "The wire body of a runs page: the chat-point run summaries `rows`
   filtered by `opts` (parent-annotated when a parent filter asks for it,
   created standing in for modified), the first `limit` with their tips."
  [runs parents rows opts limit]
  (let [rows    (map #(cond-> (assoc % :modified (:created %))
                        (:parent opts)
                        (assoc :parent (some->> (:agent-id %) (src/parent-of parents))))
                     rows)
        matched (ti/select-listing rows opts)
        page    (take limit matched)]
    {:runs    (mapv #(run-wire runs parents %) page)
     :count   (count page)
     :matched (count matched)}))

(defn- runs-response [runs parents params now-ms]
  (with-listing params now-ms
    (fn [opts limit]
      (let [res ((:list-runs runs))]
        (if (r/ok? res)
          (tcore/mcp-json (runs-body runs parents (:ok res) opts limit))
          (tcore/mcp-error (str "transcript runs: chat-point store unreadable: " (err-message res))))))))

;; =============================================================================
;; find: cross-run full-text search
;; =============================================================================

(defn- skipped-row
  "Wire row of a run whose store was not opened: agent, project, the
   keyword status and the run id (from `latest`, {agent-id run-id})."
  [latest row res]
  {:agent  (:agent-id row)
   :project (:project-id row)
   :status (subs (str (:error res)) 1)
   :run_id (get latest (:agent-id row))})

(defn- find-step
  "One reduce step of `run-find` over the accumulator {:hits :scanned
   :skipped}: reads `row` through `source` and adds its hits up to `limit`,
   or lists it under :skipped when its store was not opened. Reduced once
   `limit` hits are held, before reading the row."
  [source needle {:keys [limit role tool since-ms]} {:keys [hits] :as acc} row]
  (if (>= (count hits) limit)
    (reduced acc)
    (let [res (src/read-entries source (:agent-id row))
          acc (update acc :scanned inc)]
      (if (src/unopened? res)
        (update acc :skipped conj [row res])
        (let [found (ti/find-hits {:agent (:agent-id row) :run (:project-id row)}
                                  (if (r/ok? res) (:ok res) []) needle
                                  {:role role :tool tool :since-ms since-ms})]
          (assoc acc :hits (into hits (take (- limit (count hits))) found)))))))

(defn- run-find
  "Result<{:hits :runs-scanned :skipped}>: `needle-text` searched across the
   runs of `(:selection ctx)`, newest first, stopping at `(:limit ctx)` hits.
   A run whose store was not opened (busy/unknown) is listed under :skipped."
  [source needle-text {:keys [selection latest-fn] :as ctx}]
  (let [needle (ti/compile-needle needle-text)]
    (if (:error needle)
      (r/err :transcript/bad-query {:message (:error needle)})
      (let [{:keys [hits scanned skipped]}
            (reduce #(find-step source needle ctx %1 %2) {:hits [] :scanned 0 :skipped []} selection)
            latest (if (and (seq skipped) latest-fn) (latest-fn) {})]
        (r/ok (cond-> {:hits hits :count (count hits) :runs-scanned scanned}
                (seq skipped) (assoc :skipped (mapv (fn [[row res]] (skipped-row latest row res)) skipped))))))))

(defn- find-ctx
  "The run-find context of a find call: the selected listing rows, the hit
   limit, the role and tool filters and the newest-run lookup."
  [runs-port params selection limit since-ms]
  {:selection selection :limit limit :since-ms since-ms
   :latest-fn #(latest-runs runs-port)
   :role      (trimmed-param params :role)
   :tool      (trimmed-param params :tool)})

(defn- find-response [source parents runs-port params now-ms]
  (with-listing params now-ms
    (fn [opts limit]
      (with-limit (:runs params) :runs default-find-runs
        (fn [runs]
          (result->json
           (r/bind (select-runs source parents (assoc opts :limit runs))
                   #(execute-query source
                                   (tq/transcript-query :query/find {:query (str (:query params))})
                                   (find-ctx runs-port params % limit (:since-ms opts))))))))))

;; =============================================================================
;; card: the exchanges of one kanban card (list|find card=<id>)
;; =============================================================================

(def ^:private default-card-limit 100)

(defn- card-param
  "The card id a list/find call names, or nil."
  [params]
  (some-> (or (:card params) (:card_id params) (:card-id params)) str str/trim not-empty))

(defn- listed-runs
  "Every run `runs` lists, or [] (logged) when the chat-point store is
   unreadable: a card still selects by its tags without them."
  [runs]
  (let [res ((:list-runs runs))]
    (if (r/ok? res)
      (vec (:ok res))
      (do (log/warn "[transcript] chat-point runs unreadable:" (err-message res)) []))))

(defn- read-card
  "Result<{:selection :reads}>: the card's selection (tcard/card-selection
   over the card read through `cards` and the runs `runs` lists) and
   [[agent-id read-result] ...], one read per selected agent."
  [source cards runs card-id]
  (let [facts (cards card-id)]
    (if-not (r/ok? facts)
      facts
      (let [sel (tcard/card-selection (:ok facts) (listed-runs runs))]
        (r/ok {:selection sel
               :reads     (mapv (fn [aid] [aid (src/read-entries source aid)]) (:agents sel))})))))

(defn- runs-of
  "The selected run ids of `agent-id`."
  [selection agent-id]
  (vec (keep #(when (= agent-id (:agent-id %)) (:run-id %)) (:runs selection))))

(defn- err-status
  "Wire status of an err read: its error keyword without the colon."
  [res]
  (subs (str (:error res)) 1))

(defn- card-header
  "The wire fields every card answer carries: card, runs and window."
  [{:keys [card runs window]}]
  {:card   card
   :runs   (mapv (fn [{:keys [run-id agent-id via]}]
                   {:run_id run-id :agent agent-id :via (mapv name via)})
                 runs)
   :window {:from (ti/iso (:from window)) :to (ti/iso (:to window))}})

(defn- card-list-response
  "`list card=<id>`: one row per selected agent with its card entry count,
   turns, ending and run ids; an agent whose store was not opened or that
   has no transcript keeps its row with a :status."
  [source cards runs card-id]
  (let [res (read-card source cards runs card-id)]
    (if-not (r/ok? res)
      (tcore/mcp-error (err-message res))
      (let [{:keys [selection reads]} (:ok res)
            rows (mapv (fn [[aid read]]
                         (if (r/ok? read)
                           (let [es (tcard/card-entries selection aid (:ok read))]
                             {:agent aid :run_ids (runs-of selection aid)
                              :entries (count es) :turns (ti/max-turn es) :ending (ti/ending es)})
                           {:agent aid :run_ids (runs-of selection aid) :status (err-status read)}))
                       reads)]
        (tcore/mcp-json (assoc (card-header selection)
                               :transcripts rows
                               :count (count rows)))))))

(defn- card-entry-hits
  "Snippets of `needle` in entry `e` of agent `aid` (role/tool filtered), or,
   with no needle, [] when the entry passes the role/tool filters. nil when
   the entry is not selected."
  [needle role tool aid e]
  (if needle
    (not-empty (vec (ti/find-hits {:agent aid :run nil} [e] needle {:role role :tool tool})))
    (when (and (or (nil? role) (= role (ti/entry-role e)))
               (or (nil? tool) (some #{tool} (ti/entry-tool-names e))))
      [])))

(defn- card-hits
  "Pure: {:aid :e :hits} of every card entry the filters `f`
   ({:needle :role :tool}) select from the ok `reads`, in time order
   (entries without a timestamp last)."
  [selection reads {:keys [needle role tool since-ms]}]
  (sort-by (fn [{:keys [aid e]}]
             [(or (ti/entry-timestamp e) Long/MAX_VALUE) aid (or (ti/entry-turn e) 0)])
           (for [[aid read] reads
                 :when (r/ok? read)
                 e     (tcard/card-entries selection aid (:ok read))
                 :when (ti/entry-in-window? e since-ms)
                 :let  [hits (card-entry-hits needle role tool aid e)]
                 :when hits]
             {:aid aid :e e :hits hits})))

(defn- card-hit-wire
  "Wire row of one card hit: the entry in `mode`, its agent, its time, and
   its snippets when it has any."
  [mode {:keys [aid e hits]}]
  (cond-> (assoc (format-entry-compact e mode) :agent aid)
    (ti/entry-timestamp e) (assoc :at (ti/iso (ti/entry-timestamp e)))
    (seq hits)             (assoc :snippets (mapv :snippet hits))))

(defn- unread-rows
  "Wire rows of the failed `reads` whose read `pick?` admits."
  [selection reads pick?]
  (vec (for [[aid read] reads
             :when (and (not (r/ok? read)) (pick? read))]
         {:agent aid :status (err-status read) :run_ids (runs-of selection aid)})))

(defn- card-find-body
  "Pure: the wire body of `find card=<id>` from the card read and the
   compiled query `q` (nil when none)."
  [{:keys [selection reads]} params q mode limit since-ms]
  (let [found   (card-hits selection reads {:needle (:needle q)
                                            :since-ms since-ms
                                            :role   (trimmed-param params :role)
                                            :tool   (trimmed-param params :tool)})
        page    (mapv #(card-hit-wire mode %) (take limit found))
        skipped (unread-rows selection reads src/unopened?)
        missing (unread-rows selection reads (complement src/unopened?))]
    (cond-> (assoc (card-header selection)
                   :agents  (:agents selection)
                   :entries page
                   :count   (count page)
                   :matched (count found))
      q             (assoc :query (:text q))
      (seq skipped) (assoc :skipped skipped)
      (seq missing) (assoc :missing missing))))

(defn- card-query
  "Result<{:text :needle}|nil>: the compiled `query` of a card find, nil
   when none is given."
  [params]
  (if-let [q (trimmed-param params :query)]
    (let [needle (ti/compile-needle q)]
      (if (:error needle)
        (r/err :transcript/bad-query {:message (:error needle)})
        (r/ok {:text q :needle needle})))
    (r/ok nil)))

(defn- card-find-response
  "`find card=<id>`: the card's entries across its agents in time order
   (entries without a timestamp last), `query` optional. Each entry: agent,
   role, turn, at, a preview or literal content (`mode`), and the snippets
   of `query` when one is given. Agents whose store was not opened are
   under :skipped; agents with no transcript under :missing."
  [source cards runs params card-id mode limit since-ms]
  (let [res (r/bind (card-query params)
                    (fn [q] (r/map-ok (read-card source cards runs card-id)
                                      #(card-find-body % params q mode limit since-ms))))]
    (if (r/ok? res)
      (tcore/mcp-json (:ok res))
      (tcore/mcp-error (err-message res)))))

;; =============================================================================
;; digest: what a ling did
;; =============================================================================

(def ^:private shell-cap 40)

(defn- digest-projection
  "Wire projection of one full digest: timestamps as ISO, shell list capped."
  [d]
  (let [shell (:shell d)]
    (cond-> (-> d
                (dissoc :started :ended)
                (assoc :shell (mapv #(update % :command ti/clip 200) (take-last shell-cap shell))))
      (> (count shell) shell-cap) (assoc :shell-omitted (- (count shell) shell-cap))
      (:started d) (assoc :started (ti/iso (:started d)) :ended (ti/iso (:ended d))))))

(defn- multi-digest?
  "A digest over many lings: a parent is given, or the agent is a glob."
  [{:keys [parent agent id]}]
  (or (not (str/blank? (str parent)))
      (boolean (re-find #"[*?]" (str (or agent id))))))

(defn- single-digest
  "The full digest of the one ling `params` names."
  [source params]
  (with-agent-id (or (:agent params) (:agent_id params) (:id params))
    (fn [aid]
      (run-query source (tq/transcript-query :query/digest {:agent-id aid})
                 (comp tcore/mcp-json digest-projection)))))

(defn- digest-results
  "[[row digest-result] ...]: one digest query per selected row."
  [source rows]
  (mapv (fn [row]
          [row (execute-query source (tq/transcript-query :query/digest {:agent-id (:agent-id row)}))])
        rows))

(defn- digest-body
  "Pure: the wire body of a many-ling digest from its `results`. A run whose
   store was not opened is listed under :skipped with its reason (run ids
   from `latest-fn`, called only then); it never fails the whole digest."
  [results latest-fn mode]
  (let [rows    (vec (keep (fn [[row res]]
                             (when (r/ok? res)
                               (assoc (ti/digest-row (:ok res) mode) :project (:project-id row))))
                           results))
        skipped (filterv (fn [[_ res]] (src/unopened? res)) results)
        latest  (if (seq skipped) (latest-fn) {})]
    (cond-> {:lings rows :count (count rows)}
      (seq skipped) (assoc :skipped (mapv (fn [[row res]] (skipped-row latest row res)) skipped)))))

(defn- max-chars-param
  "The max_chars a call names under either spelling."
  [params]
  (or (:max_chars params) (:max-chars params)))

(defn- multi-digest
  "One compact digest row per ling the listing filters of `params` select."
  [source parents runs params now-ms]
  (with-filters params now-ms
    (fn [opts]
      (with-limit (:limit params) :limit default-list-limit
        (fn [limit]
          (with-content-mode (:full params) (max-chars-param params)
            (fn [mode]
              (let [sel (r/map-ok (select-runs source parents (assoc opts :limit limit))
                                  #(digest-body (digest-results source %) (fn [] (latest-runs runs)) mode))]
                (if (r/ok? sel)
                  (tcore/mcp-json (:ok sel))
                  (tcore/mcp-error (err-message sel)))))))))))

(defn- digest-response [source parents runs params now-ms]
  (if (multi-digest? params)
    (multi-digest source parents runs params now-ms)
    (single-digest source params)))

;; =============================================================================
;; Verbs: one handler per command, (fn [ports params]) -> MCP envelope
;; =============================================================================

(defn- agent-id-param
  "The agent id a call names under any of its spellings."
  [params]
  (or (:agent-id params) (:agent_id params) (:id params)))

(defn- with-entries-render
  "Coerce the content mode of `params`, then call `f` with the entries
   renderer (fn [agent-id entries]) for that mode."
  [params f]
  (with-content-mode (:full params) (max-chars-param params)
    (fn [mode] (f #(entries-response %1 %2 mode)))))

(defn- by-agent
  "Read the named agent's entries and answer `(render agent-id entries)`."
  [{:keys [source]} params render]
  (with-agent-id (agent-id-param params)
    (fn [aid]
      (run-query source (tq/transcript-query :query/by-agent {:agent-id aid})
                 #(render aid %)))))

(defn- verb-help [_ _]
  (tcore/mcp-json help-response))

(defn- verb-list [{:keys [source parents runs cards now-ms]} params]
  (if-let [card (card-param params)]
    (card-list-response source cards runs card)
    (list-response source parents runs params (now-ms))))

(defn- verb-runs [{:keys [parents runs now-ms]} params]
  (runs-response runs parents params (now-ms)))

(defn- verb-find [{:keys [source parents runs cards now-ms]} params]
  (if-let [card (card-param params)]
    (with-content-mode (:full params) (max-chars-param params)
      (fn [mode]
        (with-limit (:limit params) :limit default-card-limit
          (fn [limit]
            (with-filters params (now-ms)
              (fn [opts]
                (card-find-response source cards runs params card mode limit (:since-ms opts))))))))
    (find-response source parents runs params (now-ms))))

(defn- verb-digest [{:keys [source parents runs now-ms]} params]
  (digest-response source parents runs params (now-ms)))

(defn- verb-query [ports params]
  (with-entries-render params #(by-agent ports params %)))

(defn- verb-stats [ports params]
  (by-agent ports params #(tcore/mcp-json (compute-stats %2 %1))))

(defn- verb-replay [ports params]
  (by-agent ports params #(tcore/mcp-json {:markdown (format-replay %2 %1) :agent-id %1})))

(defn- report-run-id
  "The run id a report call names under either spelling, trimmed, or nil."
  [params]
  (some-> (or (:run_id params) (:run-id params)) str str/trim not-empty))

(defn- wire-status
  "A report with its keyword :status as wire text that keeps the namespace:
   \"transcript/ambiguous-runs\", as list-row does."
  [report]
  (cond-> report (:status report) (update :status #(subs (str %) 1))))

(defn- verb-report [{:keys [source runs]} params]
  (with-agent-id (agent-id-param params)
    (fn [aid]
      (let [run-id (report-run-id params)]
        (run-query source
                   (tq/transcript-query :query/report
                                        (cond-> {:agent-id aid} run-id (assoc :run-id run-id)))
                   {:known-runs (known-runs-of runs aid)}
                   (comp tcore/mcp-json wire-status))))))

(defn- int-param-verb
  "A verb answering the entries of a `kind` query that takes the int param
   `param` (default `default`), passed to the query under the same key."
  [kind param default]
  (fn [{:keys [source]} params]
    (with-entries-render params
      (fn [render]
        (with-agent-id (agent-id-param params)
          (fn [aid]
            (with-int-param (get params param) param default
              (fn [v]
                (run-query source (tq/transcript-query kind {:agent-id aid param v})
                           #(render aid %))))))))))

(def ^:private verbs
  "command -> (fn [ports params]) -> MCP envelope. Aliases share a handler."
  {"help"   verb-help
   "list"   verb-list
   "runs"   verb-runs
   "find"   verb-find
   "search" verb-find
   "digest" verb-digest
   "query"  verb-query
   "stats"  verb-stats
   "replay" verb-replay
   "report" verb-report
   "final"  verb-report
   "tail"   (int-param-verb :query/tail :n 10)
   "since"  (int-param-verb :query/since :turn 0)})

(defn- dispatch [ports {:keys [command] :as params}]
  (if-let [verb (get verbs command)]
    (verb ports params)
    (tcore/mcp-error (str "Unknown transcript command: " command))))


(defn- soft-resolve [sym]
  (swallow/attempt (requiring-resolve sym)))

(defn run-row
  "A chat-point Run as the `:runs` port lists it: `summary` (the run's
   run summary from the agent addon) plus the card keys of its :run/meta,
   :kanban-task-id and :parent-id, when the run carries them (runs spawned
   on a card; older runs carry neither)."
  [summary run]
  (let [meta (:run/meta run)]
    (cond-> summary
      (and (map? meta) (some? (:kanban-task-id meta))) (assoc :kanban-task-id (:kanban-task-id meta))
      (and (map? meta) (some? (:parent-id meta)))      (assoc :parent-id (:parent-id meta)))))

(m/=> run-row [:=> [:cat [:map-of :any :any] [:maybe [:map-of :any :any]]] [:map-of :any :any]])

(defn hive-agent-runs
  "The `:runs` port over hive-agent's configured chat-point store
   (hive-agent.loop.chat-point list-runs + run-summary, newest first, each
   row carrying its card keys through `run-row`; tip-summary); an empty port
   when hive-agent is not on the classpath."
  []
  (let [store     (soft-resolve 'hive-agent.config/resolve-chat-point-store)
        list-all  (soft-resolve 'hive-agent.loop.chat-point/list-runs)
        tip       (soft-resolve 'hive-agent.loop.chat-point/tip-summary)
        ;; run-summary sits in the same chat-point namespace as tip-summary:
        ;; resolve it there.
        summary   (when (var? tip) (ns-resolve (.ns ^clojure.lang.Var tip) 'run-summary))]
    (if (and store list-all summary tip)
      {:list-runs (fn [] (r/try-effect
                          (->> (list-all (store))
                               (map #(run-row (summary %) %))
                               (sort-by #(or (:created %) 0) >)
                               vec)))
       :run-tip   (fn [run-id] (r/try-effect (tip (store) run-id)))}
      {:list-runs (constantly (r/ok []))
       :run-tip   (constantly (r/ok nil))})))

(def RunsPort
  "The `:runs` port: list-runs answers Result<[run-summary]>, run-tip answers
   Result<tip|nil> for a run id. Callable members are `ifn?`; the generator
   yields the empty port hive-agent-runs answers without hive-agent."
  [:map
   [:list-runs [:fn {:gen/elements [(constantly {:ok []})]} ifn?]]
   [:run-tip [:fn {:gen/elements [(constantly {:ok nil})]} ifn?]]])

(m/=> hive-agent-runs [:=> [:cat] RunsPort])

(defn handle-transcript
  "Route transcript MCP commands. Returns an MCP-envelope result, never throws.

   ([params])        reads `src/default-source`.
   ([ports params])  `ports` is a TranscriptSource, or a map
                     {:source TranscriptSource :parents ParentIndex
                      :runs {:list-runs (fn [] Result<[run-summary]>)
                             :run-tip   (fn [run-id] Result<{:seq :turn :ended?}|nil>)}
                      :cards (fn [card-id] Result<CardFacts>)
                      :now-ms (fn [] epoch-ms)}; absent ports take defaults.
                     A run-summary is {:run-id :agent-id :project-id :model
                     :created :parent-point}, as hive-agent.loop.chat-point
                     run-summary returns it, plus :kanban-task-id and
                     :parent-id when the run was spawned on a card.
                     CardFacts: hive-mcp.tools.memory-kanban.transcript-card/CardFacts.

   Commands:
     help                     This command list
     list   {:agent :project :parent :since :limit}
                              Transcripts newest first (default limit 25),
                              rows: agent project parent turns modified
                              ending run_id
     runs   {:agent :project :parent :since :limit}
                              Chat-point runs newest first, rows: run_id
                              agent project parent parent_point model
                              created tip ended
     find   {:query :role :tool :agent :project :parent :since :limit :runs}
                              Cross-run search; query is a substring or /re/
     list|find {:card ...}    Exactly the card's exchanges (its agents and
                              runs, coordinator entries clipped to the card's
                              window); find's query becomes optional and
                              takes :full / :max_chars (default limit 100)
     digest {:agent | :parent | agent glob}
                              What a ling did; one compact row per ling when
                              many are selected
     query  {:agent-id}       Full conversation entries
     tail   {:agent-id :n?}   Last N entries (default 10)
     since  {:agent-id :turn} Entries after turn
            query/tail/since also take :full (whole content) and
            :max_chars N (content up to N chars); default is a preview.
     report {:agent-id}       Final assistant text in full, turns, ending,
                              last tool result (alias: final)
     stats  {:agent-id}       Turn count, cost, role breakdown
     replay {:agent-id}       Formatted markdown conversation"
  ([params] (handle-transcript (src/default-source) params))
  ([ports params]
   (try
     (dispatch (merge {:parents (src/default-parent-index)
                       :runs    (hive-agent-runs)
                       :cards   (tcard/default-card-port)
                       :now-ms  #(System/currentTimeMillis)}
                      (if (satisfies? src/TranscriptSource ports) {:source ports} ports))
               params)
     (catch Throwable e
       (log/warn e "[transcript] command failed" (:command params))
       (tcore/mcp-error (str "transcript " (:command params) " failed: " (ex-message e)))))))

(m/=> handle-transcript [:function
                         [:=> [:cat [:maybe :map]] hive-mcp.tools.core/McpResponse]
                         [:=> [:cat :any [:maybe :map]] hive-mcp.tools.core/McpResponse]])
