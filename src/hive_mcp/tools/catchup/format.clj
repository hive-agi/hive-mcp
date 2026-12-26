(ns hive-mcp.tools.catchup.format
  "Formatting and rendering functions for catchup workflow."
  (:require [hive-mcp.project.scope :as project-scope]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-mcp.schema.type-token :as token]
            [hive-mcp.tools.catchup.outcome :as outcome]
            [hive-mcp.addons.boot-health :as boot-health]
            [hive-mcp.tools.catchup.shapes :as shapes]
            [malli.core :as m]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn entry->catchup-meta
  "Convert a memory store entry to lean catchup metadata.
   Minimal footprint: id + type + short preview. No tags (available via context-refs)."
  [entry preview-len]
  (let [content (:content entry)
        content-str (if (string? content)
                      content
                      (str content))
        preview (subs content-str 0 (min (count content-str) (or preview-len 80)))]
    {:id (:id entry)
     :T (name (or (:type entry) "note"))
     :P preview}))

(defn entry->axiom-meta
  "Convert entry to axiom metadata with full content."
  [entry]
  {:id (:id entry)
   :type "axiom"
   :tags (vec (or (:tags entry) []))
   :content (:content entry)
   :severity "INVIOLABLE"})

(def review-preview-cap
  "Max chars of a nomination shown in the review queue. Enough to judge the
   claim, short enough that a backed-up queue cannot flood the response."
  240)

(defn entry->review-meta
  "Convert a parked nomination to review-queue metadata: enough to decide,
   plus the exact call that resolves it. Preview only — never full content,
   because the queue is a to-do list, not a context lane."
  [entry]
  (let [content   (str (:content entry))
        tags      (vec (or (:tags entry) []))
        requested (or (token/requested-type-of tags) "axiom")]
    {:id        (:id entry)
     :requested requested
     :tags      (vec (remove #(str/starts-with? (str %) "scope:") tags))
     :preview   (cond-> (subs content 0 (min (count content) review-preview-cap))
                  (> (count content) review-preview-cap) (str " …"))
     :approve   (str "memory review :id " (:id entry) " :verdict approve")
     :reject    (str "memory review :id " (:id entry) " :verdict reject :as principle")}))

(defn entry->priority-meta
  "Convert entry to priority convention metadata with full content."
  [entry]
  {:id (:id entry)
   :type "convention"
   :tags (vec (or (:tags entry) []))
   :content (:content entry)})

(defn build-scopes
  "Build scope list for display, including descendant scope info."
  [project-name project-id]
  (let [in-project? (and project-id (not= project-id "global"))
        base (cond-> (if in-project? [] ["scope:global"])
               project-name (conj (str "scope:project:" project-name))
               (and project-id (not= project-id project-name) (not= project-id "global"))
               (conj (str "scope:project:" project-id)))
        descendants (when (and project-id in-project?)
                      (project-scope/descendant-scopes project-id))]
    (if (seq descendants)
      (into base (map #(str "scope:project:" %) descendants))
      base)))

(def axiom-content-cap
  "Max chars per axiom entry content."
  600)

(def block-warn-threshold
  "Log warning if a single block exceeds this char count."
  40000)

(defn cap-axiom-content
  "Cap axiom entry content at `axiom-content-cap` chars with retrieval hint."
  [axiom-entry]
  (let [content (str (:content axiom-entry))
        cap axiom-content-cap]
    (if (<= (count content) cap)
      axiom-entry
      (assoc axiom-entry :content
             (str (subs content 0 cap)
                  " [TRUNCATED - use mcp_memory_get_full " (:id axiom-entry) "]")))))

(defn cap-piggyback-entry
  "Cap non-axiom entry content for the ---MEMORY--- stream; axioms pass through uncapped.

   Entry :type may be a keyword (:axiom) or a string (\"axiom\") depending on the
   store path; `name` normalises both."
  [entry]
  (if (= "axiom" (name (or (:type entry) "")))
    entry
    (cap-axiom-content entry)))

(def wrap-preview-cap
  "Max chars of wrap-synthesis content surfaced inline in the recent-wraps block."
  240)

(defn entry->wrap-preview
  "Project a wrap entry to id + created + tags + bounded content preview."
  [entry]
  (let [content (str (:content entry))]
    {:id (:id entry)
     :created (:created entry)
     :tags (vec (or (:tags entry) []))
     :preview (subs content 0 (min (count content) wrap-preview-cap))}))

(defn trim-kg-insights
  "Trim KG insight lists to bounded sizes."
  [insights]
  (when insights
    (cond-> insights
      (:stale-files insights)
      (update :stale-files #(vec (take 5 %)))

      (get-in insights [:grounding-warnings :stale-entries])
      (update-in [:grounding-warnings :stale-entries] #(vec (take 10 %)))

      (:contradictions insights)
      (update :contradictions #(vec (take 5 %)))

      (:superseded insights)
      (update :superseded #(vec (take 5 %))))))

(defn- warn-if-oversized
  "Log warning if block text exceeds `block-warn-threshold`."
  [block-name text]
  (when (> (count text) block-warn-threshold)
    (log/warn "Catchup block" block-name "exceeds threshold:"
              (count text) "chars >" block-warn-threshold)))

(defn enforce-block-budget
  "Keep a catchup block under the UTF-8 byte ceiling. Drop whole trailing
   vector entries, then whole optional top-level fields if needed; never slice
   JSON. Report the removed byte count visibly inside the resulting block."
  ([data] (enforce-block-budget data block-warn-threshold))
  ([data ceiling]
   (let [bytes (fn [value] (alength (.getBytes (json/write-str value)
                                               java.nio.charset.StandardCharsets/UTF_8)))
         original (bytes data)
         trailing-path (fn [value]
                         (letfn [(visit [v path]
                                   (cond
                                     (map? v) (some (fn [k] (visit (get v k) (conj path k)))
                                                    (reverse (vec (keys v))))
                                     ;; The vector element is the entry. Never
                                     ;; descend into an entry's nested vectors.
                                     (vector? v) (when (seq v) path)))]
                           (visit value [])))]
     (if (<= original ceiling)
       data
       (loop [kept data]
         (let [marked (assoc kept :truncation
                             {:dropped-bytes (- original (bytes kept))
                              :reason "catchup block byte ceiling"})]
           (if (<= (bytes marked) ceiling)
             marked
             (if-let [path (trailing-path kept)]
               (recur (update-in kept path pop))
               (if-let [field (last (remove #{:_block} (keys kept)))]
                 (recur (dissoc kept field))
                 marked)))))))))

(defn- make-block
  "Build a single catchup content block with warning check.
   Enforce the UTF-8 byte backstop before serialization."
  [block-name data]
  (let [bounded (enforce-block-budget data)
        text (json/write-str bounded)]
    (when (:truncation bounded)
      (log/warn "Catchup block" block-name "truncated by"
                (get-in bounded [:truncation :dropped-bytes]) "bytes"))
    {:type "text" :text text}))

(defn block-name
  "The `_block` name for a contributed block id: `name` for a simple keyword,
   `ns/name` for a qualified one."
  [id]
  (if (keyword? id) (subs (str id) 1) (str id)))

(defn contributed-sections
  "One content block per contributed [id value] pair, in the order given.
   A nil value means the contributor has nothing to say and emits no section;
   a map value becomes {\"_block\": \"<id>\", ...value}; any other value lands
   under :value. No id is special-cased."
  [contributed]
  (into []
        (keep (fn [[id value]]
                (when (some? value)
                  (let [bname (block-name id)]
                    (make-block bname
                                (if (map? value)
                                  (merge {:_block bname} (dissoc value :_block))
                                  {:_block bname :value value}))))))
        contributed))

(def ^:private carto-ready-readiness
  "Carto readiness values that are not a degradation."
  #{:ready :ok :indexed :empty "ready" "ok" "indexed" "empty"})

(defn degraded-subsystems
  "Pure: the subsystems a catchup answered from in a degraded state, each
   {:subsystem name :status s :why text}, in header order. Memory is degraded
   when its query outcome is not :ok or carries warnings; carto when its
   readiness is outside `carto-ready-readiness` or it reports warnings."
  [memory-status carto-status]
  (let [mem-st (:status memory-status)]
    (cond-> []
      (and memory-status
           (or (not (contains? #{:ok "ok"} mem-st)) (seq (:warnings memory-status))))
      (conj {:subsystem "memory"
             :status    (some-> mem-st name)
             :why       (or (some-> (:warnings memory-status) first str)
                            "memory query outcome is not ok")})

      (and carto-status
           (or (not (contains? carto-ready-readiness (:readiness carto-status)))
               (seq (:warnings carto-status))))
      (conj {:subsystem "carto"
             :status    (some-> (:readiness carto-status) name)
             :why       (or (some-> (:warnings carto-status) first str)
                            "carto readiness is not ready")}))))

(def degraded-note
  "Header note when a subsystem is degraded."
  (str "Degraded subsystems answered this catchup: counts and blocks from them "
       "may undercount. A zero or missing count is not evidence of absence; "
       "axioms, principles and priority conventions still drain via ---MEMORY--- "
       "piggyback blocks."))

(m/=> degraded-subsystems
      [:=> [:cat [:maybe :map] [:maybe :map]]
       [:vector [:map [:subsystem :string] [:status [:maybe :string]] [:why :string]]]])

(defn carto-status-block
  "Pure: the carto-status catchup block for `carto-status`. The last known
   indexed-form count and its age (:indexed-forms-cached :cached-at
   :cached-age-ms) ride along when the provider reports them, so a session
   whose live count is slow or unanswered still sees how big the index was
   and when (friction 20261109101930-6115ab49). Absent keys stay absent."
  [carto-status]
  (merge
   {:_block "carto-status"
    :lsp-up? (:lsp-up? carto-status)
    :carto-store? (:carto-store? carto-status)
    :indexed-forms (:indexed-forms carto-status)
    :last-scan-ts (:last-scan-ts carto-status)
    :scan-status (:scan-status carto-status)
    :scan-result (:scan-result carto-status)
    :readiness (:readiness carto-status)
    :warnings (or (:warnings carto-status) [])
    :hint (or (:hint carto-status)
              "Carto readiness at-a-glance.")}
   (select-keys carto-status [:indexed-forms-cached :cached-at :cached-age-ms
                              :indexed-forms-pending? :indexed-forms-populated?])))

(m/=> carto-status-block
      [:=> [:cat [:maybe :map]]
       [:map
        [:_block [:= "carto-status"]]
        [:warnings :any]
        [:hint :any]
        [:indexed-forms-cached {:optional true} :any]
        [:cached-at {:optional true} :any]
        [:cached-age-ms {:optional true} :any]]])

(defn build-catchup-response
  [{:keys [project-name project-id scopes git-info permeation
           axioms-meta axiom-candidates-meta
           principles-meta priority-principles-meta priority-meta sessions-meta decisions-meta
           conventions-meta snippets-meta expiring-meta recent-wraps kg-insights
           project-tree-scan disc-decay carto-status contributed-blocks context-refs
           memory-status]}]
  (let [memory-status (or memory-status {:status :ok :warnings []})
        memory-available? (outcome/available? memory-status)
        total-enqueued (when memory-available?
                         (+ (count axioms-meta)
                            (count priority-principles-meta)
                            (count priority-meta)))
        counts (when memory-available?
                 {:axioms (count axioms-meta)
                  :axiom-candidates (count axiom-candidates-meta)
                  :principles (count principles-meta)
                  :priority-principles (count priority-principles-meta)
                  :priority-conventions (count priority-meta)
                  :sessions (count sessions-meta)
                  :recent-wraps (count recent-wraps)
                  :decisions (count decisions-meta)
                  :conventions (count conventions-meta)
                  :snippets (count snippets-meta)
                  :expiring (count expiring-meta)})
        piggyback (cond-> {:status (:status memory-status)
                          :note "Axioms, principles, and priority conventions drain via ---MEMORY--- blocks. Enrichment results arrive via piggyback on subsequent calls."}
                    memory-available? (assoc :enqueued total-enqueued)
                    (not memory-available?) (assoc :enqueued nil)
                    (and memory-available? (seq context-refs))
                    (assoc :context-refs context-refs
                           :ref-note "Context refs point to ephemeral context-store entries (10min TTL). Future :ref mode can send only refs instead of full content."))]
    (into
     []
     (comp (mapcat #(if (sequential? %) % [%]))
           (remove nil?))
     [(make-block
       "header"
       (cond-> {:_block "header"
                :success true
                :project (or project-name project-id "global")
                :scopes scopes
                :git git-info
                :permeation permeation
                :memory-status memory-status
                :memory-piggyback piggyback}
         memory-available? (assoc :counts counts)
         (and memory-available? (every? zero? (vals counts)))
         (assoc :counts-note (str "Every count is 0 for what this catchup's queries "
                                  "returned; that is not evidence of an empty knowledge "
                                  "base. Axioms, principles and priority conventions "
                                  "drain via ---MEMORY--- piggyback blocks independently."))
         (seq (degraded-subsystems memory-status carto-status))
         (assoc :degraded (degraded-subsystems memory-status carto-status)
                :degraded-note degraded-note)))
      ;; Review queue first after the header: a pending nomination is a
      ;; decision only the human can make, and it blocks nothing else.
      ;; Omitted entirely when the queue is empty — an empty queue is not news.
      (when (and memory-available? (seq axiom-candidates-meta))
        (make-block
         "axiom-review"
         {:_block "axiom-review"
          :awaiting-human-review (count axiom-candidates-meta)
          :candidates axiom-candidates-meta
          :note (str "These were nominated as :axiom by an agent and PARKED — "
                     "they are not in force and are not piggybacked. A human "
                     "decides: `memory review :id <id> :verdict approve` makes "
                     "it an axiom; `:verdict reject :as <type>` files it as a "
                     "principle/note/convention instead. `memory review` with "
                     "no id lists the queue. Do not self-approve a nomination "
                     "unless the user asked you to.")}))
      (make-block
       "context"
       {:_block "context"
        :context (cond-> {} memory-available? (assoc :sessions sessions-meta))
        :memory-status memory-status
        :via-piggyback "Axioms, principles, priority conventions drain via ---MEMORY--- blocks on subsequent tool calls."
        :via-context-refs "Decisions, conventions, snippets, expiring available via context-refs in header. Use context_get to deep-dive by necessity."})
      (when (and memory-available? (seq recent-wraps))
        (make-block
         "recent-wraps"
         {:_block "recent-wraps"
          :recent-wraps recent-wraps
          :hint "Last 10 wrap syntheses (id + created + tags + preview). Full body via mcp__hive__memory get :id <id>, or context_get on the recent-wraps ref."}))
      (when (some? kg-insights)
        (make-block
         "kg-insights"
         {:_block "kg-insights"
          :kg-insights (trim-kg-insights kg-insights)}))
      (make-block
       "meta"
       {:_block "meta"
        :project-tree project-tree-scan
        :disc-decay disc-decay
        :hint (if memory-available?
                "Axioms and priority conventions are being delivered via ---MEMORY--- piggyback blocks. AXIOMS are INVIOLABLE - follow them word-for-word. Entries with :kg key have Knowledge Graph relationships."
                "Memory is unavailable; no empty-memory claim or piggyback delivery was made.")})
      ;; Contributed blocks (hive-spi.catchup.registry), already in
      ;; :block/order. Each becomes its own section named after its id; the
      ;; host never names a contributor.
      (seq (contributed-sections contributed-blocks))
      (when carto-status
        (make-block "carto-status" (carto-status-block carto-status)))])))

(defn store-not-configured-error
  "Return error response when no IMemoryStore is registered."
  []
  {:type "text"
   :text (json/write-str
          (let [notice (boot-health/notice)]
            (cond-> {:success false
                     :error "Memory store not configured"
                     :message "Memory query requires a registered IMemoryStore (Milvus, Qdrant, etc.) with embedding provider"}
              notice (assoc :degraded-boot notice))))
   :isError true})

(defn catchup-error
  "Return error response for catchup failures."
  [e]
  (log/error e "native-catchup failed")
  {:type "text"
   :text (json/write-str {:success false :error (.getMessage e)})
   :isError true})

(defn format-spawn-axioms
  "Format axioms section for spawn context markdown."
  [axioms]
  (when (seq axioms)
    (let [lines (map-indexed
                 (fn [idx ax]
                   (format "%d. %s" (inc idx) (:content ax)))
                 axioms)]
      (str "### Axioms (INVIOLABLE \u2014 follow word-for-word)\n\n"
           (str/join "\n\n" lines)
           "\n\n"))))

(defn format-spawn-priorities
  "Format priority conventions section for spawn context markdown."
  [conventions]
  (when (seq conventions)
    (let [lines (map-indexed
                 (fn [idx conv]
                   (format "%d. %s" (inc idx) (:content conv)))
                 conventions)]
      (str "### Priority Conventions\n\n"
           (str/join "\n\n" lines)
           "\n\n"))))

(defn format-spawn-decisions
  "Format active decisions section for spawn context markdown."
  [decisions]
  (when (seq decisions)
    (let [lines (map (fn [d] (format "- %s" (or (:preview d) (:P d) ""))) decisions)]
      (str "### Active Decisions\n\n"
           (str/join "\n" lines)
           "\n\n"))))

(defn format-spawn-git
  "Format git status section for spawn context markdown."
  [git-info]
  (when git-info
    (str "### Git Status\n\n"
         (format "- **Branch**: %s\n" (or (:branch git-info) "unknown"))
         (when (:uncommitted git-info)
           "- **Uncommitted changes**: yes\n")
         (format "- **Last commit**: %s\n" (or (:last-commit git-info) "unknown")))))

(defn format-spawn-stale-files
  "Format stale files section for spawn context markdown."
  [stale-files]
  (when (seq stale-files)
    (let [lines (map (fn [{:keys [path score days-since-read hash-mismatch?]}]
                       (format "- `%s` (staleness: %.1f%s%s)"
                               path
                               (float score)
                               (if days-since-read
                                 (format ", last read %dd ago" days-since-read)
                                 ", never read")
                               (if hash-mismatch?
                                 ", content changed"
                                 "")))
                     stale-files)]
      (str "### Files Needing Re-Grounding (file-level)\n\n"
           (str/join "\n" lines)
           "\n\n"))))

(def max-spawn-context-chars
  "Maximum characters for spawn context injection."
  12000)

(defn serialize-spawn-context
  "Serialize spawn context data to markdown string."
  [{:keys [axioms priority-conventions decisions git-info project-name stale-files]}]
  (str "## Project Context (Auto-Injected)\n\n"
       (format "**Project**: %s\n\n" (or project-name "unknown"))
       (format-spawn-axioms axioms)
       (format-spawn-priorities priority-conventions)
       (format-spawn-decisions decisions)
       (format-spawn-stale-files stale-files)
       (format-spawn-git git-info)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def TextBlock
  "One MCP text content block."
  [:map [:type [:= "text"]] [:text :string]])

(def ErrorBlock
  "An MCP error content block."
  [:map [:type [:= "text"]] [:text :string] [:isError [:= true]]])

(def CatchupMeta
  "`entry->catchup-meta`: id, type name, preview."
  [:map {:closed true} [:id :any] [:T :string] [:P :string]])

(def AxiomMeta
  [:map {:closed true}
   [:id :any] [:type [:= "axiom"]] [:tags [:vector :any]] [:content :any]
   [:severity [:= "INVIOLABLE"]]])

(def PriorityMeta
  [:map {:closed true}
   [:id :any] [:type [:= "convention"]] [:tags [:vector :any]] [:content :any]])

(def ReviewMeta
  [:map {:closed true}
   [:id :any] [:requested :string] [:tags [:vector :any]]
   [:preview :string] [:approve :string] [:reject :string]])

(def WrapPreview
  [:map {:closed true}
   [:id :any] [:created :any] [:tags [:vector :any]] [:preview :string]])

(def ^:private JsonValue
  "A value `json/write-str` accepts; what contributed blocks carry."
  [:any {:gen/schema [:or :nil :string :int :boolean
                      [:map-of {:gen/max 3} [:enum :n :items :_block] [:or :int :string [:vector {:gen/max 3} :int]]]
                      [:vector {:gen/max 3} :string]]}])

(def ^:private JsonMap
  "A map block payload."
  [:map-of {:gen/schema [:map-of {:gen/max 4} [:enum :_block :a :items :note]
                         [:or :string :int [:vector {:gen/max 30} [:string {:gen/max 40}]]]]}
   :any :any])

(def Contributed
  "[[id value] ...] in :block/order."
  [:maybe [:sequential [:tuple [:any {:gen/schema [:enum :kanban :x/y "s"]}] JsonValue]]])

(def KgInsights
  "KG insights; open, only the listed keys are trimmed."
  [:maybe [:map
           [:stale-files {:optional true} [:maybe [:sequential :any]]]
           [:contradictions {:optional true} [:maybe [:sequential :any]]]
           [:superseded {:optional true} [:maybe [:sequential :any]]]
           [:grounding-warnings {:optional true}
            [:maybe [:map [:stale-entries {:optional true} [:maybe [:sequential :any]]]]]]]])

(def GitInfoIn
  "Git info as the spawn formatter reads it."
  [:maybe [:map
           [:branch {:optional true} [:maybe :string]]
           [:uncommitted {:optional true} :any]
           [:last-commit {:optional true} [:maybe :string]]]])

(def ContentEntries
  "Entries whose :content the spawn formatters print."
  [:maybe [:sequential [:map [:content {:optional true} :any]]]])

(def DecisionMetas
  [:maybe [:sequential [:map [:preview {:optional true} [:maybe :string]] [:P {:optional true} [:maybe :string]]]]])

(def StaleFiles
  "disc top-stale-files rows."
  [:maybe [:sequential [:map
                        [:path :any]
                        [:score number?]
                        [:days-since-read {:optional true} [:maybe :int]]
                        [:hash-mismatch? {:optional true} :any]]]])

(def ResponseIn
  "build-catchup-response input. Open: every key optional."
  [:map
   [:memory-status {:optional true} [:maybe outcome/QueryOutcome]]
   [:project-name {:optional true} [:maybe :string]]
   [:project-id {:optional true} shapes/ProjectId]
   [:scopes {:optional true} [:maybe [:sequential :string]]]
   [:kg-insights {:optional true} KgInsights]
   [:contributed-blocks {:optional true} Contributed]
   [:carto-status {:optional true} [:maybe :map]]
   [:context-refs {:optional true} [:maybe :map]]])

(def Throwable?
  [:fn {:gen/elements [(ex-info "boom" {}) (RuntimeException. "rt")]} #(instance? Throwable %)])

(m/=> entry->catchup-meta [:=> [:cat [:maybe shapes/Entry] [:maybe nat-int?]] CatchupMeta])
(m/=> entry->axiom-meta [:=> [:cat [:maybe shapes/Entry]] AxiomMeta])
(m/=> entry->review-meta [:=> [:cat [:maybe shapes/Entry]] ReviewMeta])
(m/=> entry->priority-meta [:=> [:cat [:maybe shapes/Entry]] PriorityMeta])
(m/=> build-scopes [:=> [:cat [:maybe :string] shapes/ProjectId] [:vector :string]])
(m/=> cap-axiom-content [:=> [:cat [:maybe shapes/Entry]] [:maybe shapes/Entry]])
(m/=> cap-piggyback-entry [:=> [:cat [:maybe shapes/Entry]] [:maybe shapes/Entry]])
(m/=> entry->wrap-preview [:=> [:cat [:maybe shapes/Entry]] WrapPreview])
(m/=> trim-kg-insights [:=> [:cat KgInsights] KgInsights])
(m/=> enforce-block-budget
      [:function
       [:=> [:cat JsonMap] :map]
       [:=> [:cat JsonMap nat-int?] :map]])
(m/=> block-name [:=> [:cat [:any {:gen/schema [:or :keyword :qualified-keyword :string]}]] :string])
(m/=> contributed-sections [:=> [:cat Contributed] [:vector TextBlock]])
(m/=> build-catchup-response [:=> [:cat ResponseIn] [:vector TextBlock]])
(m/=> store-not-configured-error [:=> [:cat] ErrorBlock])
(m/=> catchup-error [:=> [:cat Throwable?] ErrorBlock])
(m/=> format-spawn-axioms [:=> [:cat ContentEntries] [:maybe :string]])
(m/=> format-spawn-priorities [:=> [:cat ContentEntries] [:maybe :string]])
(m/=> format-spawn-decisions [:=> [:cat DecisionMetas] [:maybe :string]])
(m/=> format-spawn-git [:=> [:cat GitInfoIn] [:maybe :string]])
(m/=> format-spawn-stale-files [:=> [:cat StaleFiles] [:maybe :string]])
(m/=> serialize-spawn-context
      [:=> [:cat [:map
                  [:axioms {:optional true} ContentEntries]
                  [:priority-conventions {:optional true} ContentEntries]
                  [:decisions {:optional true} DecisionMetas]
                  [:git-info {:optional true} GitInfoIn]
                  [:project-name {:optional true} [:maybe :string]]
                  [:stale-files {:optional true} StaleFiles]]]
       :string])

(malli.core/=> make-block [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :map])
