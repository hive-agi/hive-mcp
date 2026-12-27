(ns hive-mcp.tools.memory.superseded-filter
  "Leaves superseded entries out of a ranked search answer and fills it up to
   the limit. Reads the knowledge graph and the memory store; the rules are
   `hive-mcp.tools.memory.supersession`. It never fails a search: when the
   graph or the store does not answer, the answer stays unfiltered and says so."
  (:require [hive-mcp.dns.result :as result]
            [hive-mcp.knowledge-graph.edges :as kg-edges]
            [hive-mcp.protocols.memory :as mem-proto]
            [hive-mcp.protocols.memory-read :as mread]
            [hive-mcp.tools.memory.read-outcome :as read-outcome]
            [hive-mcp.tools.memory.supersession :as supersession]
            [hive-weave.safe :as safe]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private max-widenings
  "How often the store is asked again when the filter leaves too few hits."
  2)

(def ^:private widening-factor 4)

(def ^:private max-window
  "The largest window a search is widened to."
  1000)

(def Page
  "One store read: its :entries, the :window asked for, and all :ranked hits."
  [:map
   [:window pos-int?]
   [:entries [:maybe [:sequential :any]]]
   [:ranked [:sequential [:map [:id :string]]]]])

(defn- newer-of [ids]
  (kg-edges/batch-get-sources :supersedes ids))

(defn- fetch-entries
  "IDS from the default store, the one that answered the search, as
   {:entries [..] :incomplete? bool}."
  [ids]
  (let [store (mem-proto/get-store)]
    (if (mem-proto/batch-read-store? store)
      (let [answer (mem-proto/get-entries store ids)]
        {:entries (vec answer) :incomplete? (some? (mread/incomplete answer))})
      (let [answers (mapv #(mem-proto/get-entry store %) ids)
            failed? #(some? (read-outcome/entry-read-failure %))]
        {:entries     (into [] (comp (remove nil?) (remove failed?)) answers)
         :incomplete? (boolean (some failed? answers))}))))

(defn- judge-page
  "Result of `supersession/judge` for PAGE, within TIMEOUT-MS."
  [{:keys [entries ranked]} project-ids timeout-ms]
  (safe/safe-future-call
   {:timeout-ms timeout-ms :name "memory-search/superseded"}
   #(supersession/judge {:ids         (mapv :id ranked)
                         :newer-of    newer-of
                         :known       (filterv map? entries)
                         :fetch       fetch-entries
                         :project-ids project-ids
                         :now         (java.time.Instant/now)})))

(defn- unfiltered
  "PAGE cut to LIMIT, with a report that nothing was left out and why."
  [page limit judged]
  (let [cause (or (:message judged) (some-> (:error judged) name) "unknown")]
    (log/warn "memory search: superseded entries were not left out:" cause)
    {:hits   (into [] (take limit) (:ranked page))
     :report {:status   :unavailable
              :warnings [(str "The supersedes edges could not be checked (" cause
                              "), so outdated entries may be among the results.")]}}))

(defn- short-of [limit]
  (str "Superseded entries filled the search window, so there are fewer than "
       limit " results. More may exist: narrow the query, or pass "
       "include_superseded=true."))

(def ^:private unconfirmed
  (str "The store could not read every newer entry, so some outdated entries "
       "may be among the results."))

(defn- filtered
  "PAGE without the entries VERDICT hides, cut to LIMIT. The report names the
   newer entries the caller does not see among the hits."
  [page limit {:keys [hidden newest cycles unconfirmed?]}]
  (let [{:keys [kept left-out]} (supersession/fill (:ranked page) hidden limit)
        not-shown (supersession/not-shown newest left-out (into #{} (map :id) kept) limit)]
    {:hits   kept
     :report (cond-> {:status :filtered :left-out (count left-out)}
               (seq not-shown) (assoc :newer-not-shown not-shown)
               (seq cycles) (assoc :cycles cycles)
               unconfirmed? (assoc :warnings [unconfirmed]))}))

(defn leave-out
  "The hits of :page a newer entry does not supersede, at most :limit, as
   {:hits [..] :report supersession/Report}.

   When the filter leaves fewer than :limit and the store had filled its
   window, :wider (fn of a window -> Page, or nil when the store fails) is
   asked for a larger one, at most `max-widenings` times and never above
   `max-window`. :timeout-ms bounds each check of the edges."
  [{:keys [page wider limit project-ids timeout-ms]}]
  (loop [page page, best nil, widenings max-widenings]
    (let [judged (judge-page page project-ids timeout-ms)]
      (if-not (result/ok? judged)
        (or best (unfiltered page limit judged))
        (let [{:keys [hits report] :as answer} (filtered page limit (:ok judged))
              window (:window page)
              next-window (min max-window (* widening-factor window))
              short? (and (< (count hits) limit)
                          (pos? (:left-out report))
                          (>= (count (:entries page)) window))
              answer (cond-> answer
                       short? (update-in [:report :warnings] (fnil conj []) (short-of limit)))
              page   (when (and short? (pos? widenings) (> next-window window))
                       (wider next-window))]
          (if page
            (recur page answer (dec widenings))
            answer))))))

(m/=> leave-out
      [:=> [:cat [:map
                  [:page Page]
                  [:wider [:fn {:gen/elements [(constantly nil)]} ifn?]]
                  [:limit nat-int?]
                  [:project-ids {:optional true} [:maybe [:sequential :string]]]
                  [:timeout-ms pos-int?]]]
       [:map [:hits [:vector :map]] [:report supersession/Report]]])
