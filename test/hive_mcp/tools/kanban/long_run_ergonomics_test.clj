(ns hive-mcp.tools.kanban.long-run-ergonomics-test
  "RS2-K1, kanban for long runs (card 20261206144009-4c39ddcc):

   1. `kanban list claimed_by=<owner|me>` answers only the cards whose live
      claim names that owner, composed with status, tags, fields and limit.
   2. `kanban get verbosity=compact` answers one copy of each field; the
      default shape is unchanged.
   3. The catchup kanban block lists the caller's doing/review cards first,
      then the counts and recent todos, and the byte backstop trims recent
      todos before the caller's cards.

   Boards are in-memory (`src/->seq-source` bound as `mkq/*board-source*`);
   `kanban get` reads the hive-spi atom stub registered through the memory
   port. No backend, no live server."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.protocols.memory :as proto]
            [hive-mcp.tools.catchup.block-cache :as bc]
            [hive-mcp.tools.catchup.format :as fmt]
            [hive-mcp.tools.kanban.catchup-block :as cb]
            [hive-mcp.tools.kanban.list.plan :as plan]
            [hive-mcp.tools.kanban.list.source :as src]
            [hive-mcp.tools.memory-kanban :as mk]
            [hive-mcp.tools.memory-kanban.query :as mkq]
            [hive-spi.memory.stub :as stub]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private pid "rs2-k1-test")

(defn- card
  "A kanban entry; OWNER (or nil) is the claim on its content."
  [id title status owner & {:keys [description tags]}]
  {:id         id
   :type       "note"
   :project-id pid
   :updated    (str "2026-12-06T10:00:0" (subs id (dec (count id))) "Z")
   :content    (cond-> {:task-type "kanban" :title title :status status
                        :priority "medium" :description (or description (str title " body"))}
                 owner (assoc :claim {:owner owner :since "2026-12-06T09:00:00-0300"}))
   :tags       (into ["kanban" status "priority-medium" (str "scope:project:" pid)] tags)})

(def ^:private board
  [(card "k-1" "Mine doing" "doing" "coordinator:b453dc4c")
   (card "k-2" "Mine review" "review" "coordinator:b453dc4c" :tags ["rs2"])
   (card "k-3" "Theirs doing" "doing" "coordinator:8ea42467")
   (card "k-4" "Unclaimed todo" "todo" nil)
   (card "k-5" "Ling doing" "doing" "ling-7" :tags ["rs2"])
   (card "k-6" "Todo two" "todo" nil)])

(defn- list-rows [params]
  (binding [mkq/*board-source* (src/->seq-source board)]
    (mkq/list-slim-data (merge {:project_id pid :include_descendants false
                                :include_ancestors false}
                               params))))

;; =============================================================================
;; 1. kanban list claimed_by
;; =============================================================================

(deftest claimed-by-keeps-only-the-owner's-live-claims
  (testing "an explicit owner"
    (is (= #{"k-1" "k-2"} (set (map :id (list-rows {:claimed_by "coordinator:b453dc4c"})))))
    (is (= ["k-5"] (mapv :id (list-rows {:claimed_by "ling-7"}))))
    (is (= [] (list-rows {:claimed_by "nobody"}))))
  (testing "a coordinator lane that names the session is the same owner (claim/owner-key)"
    (is (= #{"k-1" "k-2"} (set (map :id (list-rows {:claimed_by "coordinator:b453dc4c-hive"}))))))
  (testing "no claimed_by, or a blank one, filters nothing"
    (is (= 6 (count (list-rows {}))))
    (is (= 6 (count (list-rows {:claimed_by "  "})))))
  (testing "a card with no claim is never answered for an owner"
    (is (not-any? #{"k-4" "k-6"} (map :id (list-rows {:claimed_by "coordinator:b453dc4c"}))))))

(deftest claimed-by-composes-with-status-tags-fields-and-limit
  (let [me "coordinator:b453dc4c"]
    (is (= ["k-1"] (mapv :id (list-rows {:claimed_by me :status "inprogress"}))))
    (is (= ["k-2"] (mapv :id (list-rows {:claimed_by me :status "inreview"}))))
    (is (= ["k-2"] (mapv :id (list-rows {:claimed_by me :tags ["rs2"]}))))
    (is (= #{"k-2" "k-5"} (set (map :id (list-rows {:tags ["rs2"]}))))
        "the tag alone answers both owners")
    (is (= [{:id "k-1" :title "Mine doing"}]
           (list-rows {:claimed_by me :status "inprogress" :fields ["id" "title"]})))
    (is (= 1 (count (list-rows {:claimed_by me :limit 1}))))))

(deftest claimed-by-me-resolves-to-the-caller
  (testing "resolve-claimed-by is pure: me -> caller id, anything else passes"
    (is (= {:claimed_by "coordinator:x"} (mkq/resolve-claimed-by {:claimed_by "me"} "coordinator:x")))
    (is (= {:claimed_by "coordinator:x"} (mkq/resolve-claimed-by {:claimed_by " ME "} "coordinator:x")))
    (is (= {:claimed_by "ling-7"} (mkq/resolve-claimed-by {:claimed_by "ling-7"} "coordinator:x")))
    (is (= {:claimed_by "me"} (mkq/resolve-claimed-by {:claimed_by "me"} nil))
        "no caller known: me stays me"))
  (testing "through the list: me is the transport caller id"
    (is (= #{"k-1" "k-2"}
           (set (map :id (list-rows {:claimed_by "me" :_caller_id "coordinator:b453dc4c"})))))
    (binding [ctx/*request-ctx* {:agent-id "ling-7"}]
      (is (= ["k-5"] (mapv :id (list-rows {:claimed_by "me"})))
          "a ling's own agent id from the request context")))
  (testing "me with no caller at all answers empty, never the whole board"
    (binding [ctx/*request-ctx* nil]
      (with-redefs [ctx/current-session-agent-id (constantly nil)]
        (is (= [] (list-rows {:claimed_by "me"})))))))

(deftest claimed-by-predicates
  (is (= "x" (plan/claimed-by-filter " x ")))
  (is (nil? (plan/claimed-by-filter "")))
  (is (nil? (plan/claimed-by-filter nil)))
  (is (true? (plan/claimed-by? (card "a" "t" "doing" "o") nil)))
  (is (true? (plan/claimed-by? (card "a" "t" "doing" "o") "o")))
  (is (false? (plan/claimed-by? (card "a" "t" "doing" nil) "o")))
  (testing "a JSON-string content is read too"
    (is (true? (plan/claimed-by? (update (card "a" "t" "doing" "o") :content json/write-str) "o"))))
  (is (= 6 (count (plan/select-claimed-by board nil)))))

(deftest claimed-by-is-declared-in-the-tool-schema
  (let [props (get-in @(requiring-resolve 'hive-mcp.tools.consolidated.kanban/tool-def)
                      [:inputSchema :properties])]
    (is (re-find #"^\[list\]" (get-in props ["claimed_by" :description]))
        "tagged [list], so `kanban list help` lists it")
    (is (re-find #"^\[get\]" (get-in props ["verbosity" :description])))
    (is (= ["full" "compact"] (get-in props ["verbosity" :enum])))))

;; =============================================================================
;; 2. kanban get verbosity=compact
;; =============================================================================

(defn- with-store [entries f]
  (let [s        (stub/create-store)
        previous (proto/registered-stores)]
    (doseq [e entries] (proto/add-entry! s e))
    (try
      (proto/register-store! :default s)
      (proto/register-store! :kanban s)
      (f)
      (finally
        (doseq [slot [:default :kanban]]
          (proto/unregister-store! slot)
          (when-let [old (get previous slot)] (proto/register-store! slot old)))))))

(defn- get-card [params]
  (let [res (mk/handle-mem-kanban-get params)]
    (is (not (:isError res)) (pr-str res))
    (json/read-str (:text res) :key-fn keyword)))

(def ^:private long-body (apply str (repeat 400 "x")))

(deftest compact-get-answers-one-copy-of-each-field
  (with-store [(card "g-1" "Card" "doing" "coordinator:b453dc4c" :description long-body)]
    (fn []
      (let [full    (get-card {:task_id "g-1"})
            compact (get-card {:task_id "g-1" :verbosity "compact"})]
        (testing "the default shape is unchanged: fields on top AND inside content"
          (is (= long-body (:description full)))
          (is (= long-body (get-in full [:content :description])))
          (is (= "kanban" (:store full))))
        (testing "compact: the named fields, once"
          (is (= {:id "g-1" :title "Card" :status "doing" :priority "medium"
                  :description long-body
                  :claim {:owner "coordinator:b453dc4c" :since "2026-12-06T09:00:00-0300"}
                  :project pid}
                 (dissoc compact :tags :created :updated)))
          (is (= "2026-12-06T10:00:01Z" (:updated compact)) "the entry's :updated")
          (is (string? (:created compact)) "the entry's :created, as a string")
          (is (= ["kanban" "doing" "priority-medium" (str "scope:project:" pid)] (:tags compact)))
          (is (not (contains? compact :content)))
          (is (not (contains? compact :content-hash))))
        (testing "the body is carried once, so compact is about half the default"
          (let [n #(count (json/write-str %))]
            (is (< (n compact) (- (n full) (count long-body))))))))))

(deftest compact-get-carries-edge-ids-and-revisions
  (with-store [(-> (card "g-2" "Card" "todo" nil)
                   (assoc-in [:content :description-history]
                             [{:description "old" :replaced-at "t" :agent "a"}]))]
    (fn []
      (with-redefs [hive-mcp.knowledge-graph.edges/get-edges-from
                    (fn [_] [{:kg-edge/from "g-2" :kg-edge/to "plan-1" :kg-edge/relation :refines}])
                    hive-mcp.knowledge-graph.edges/get-edges-to
                    (fn [_] [{:kg-edge/from "rep-1" :kg-edge/to "g-2" :kg-edge/relation :implements}])]
        (let [c (get-card {:id "g-2" :verbosity "COMPACT"})]
          (is (= [{:to "plan-1" :relation "refines"}] (:kg_outgoing c)))
          (is (= [{:from "rep-1" :relation "implements"}] (:kg_incoming c)))
          (is (= 1 (:description_revisions c)))
          (is (not (contains? c :claim)) "an unclaimed card has no :claim key"))))))

(declare step-card step-context)

(deftest consolidated-kanban-get-compact-keeps-the-step-context
  (with-store [(step-card "s-3")
               {:id "n-1" :type "note" :project-id pid :content "plain note"
                :tags ["note" (str "scope:project:" pid)]}]
    (fn []
      (let [handle  @(requiring-resolve 'hive-mcp.tools.consolidated.kanban/handle-kanban)
            call    (fn [params]
                      (let [res (handle (assoc params :command "get"))
                            res (if (sequential? res) (first res) res)]
                        (is (not (:isError res)) (pr-str res))
                        (json/read-str (:text res) :key-fn keyword)))
            compact (call {:task_id "s-3" :verbosity "compact"})
            note    (call {:task_id "n-1" :verbosity "compact"})]
        (testing "a plan step card read compact through the consolidated tool"
          (is (= step-context (:context compact)))
          (is (= "2026-12-06T09:30:00-0300" (:created compact)))
          (is (= "2026-12-06T10:00:03Z" (:updated compact)))
          (is (not (contains? compact :content))))
        (testing "a non-kanban entry answers the full shape under verbosity=compact"
          (is (= "plain note" (:content note)))
          (is (false? (:is_kanban note))))))))

(deftest a-verbosity-of-another-type-answers-the-full-shape
  (testing "compact? is false and does not throw for true, 1, a map or a symbol"
    (doseq [v [true false 1 1.5 {} [] 'compact]]
      (is (false? (mk/compact? {:verbosity v})) (pr-str v))))
  (testing "kanban get with such a verbosity answers the full envelope"
    (with-store [(card "g-7" "Card" "doing" nil)]
      (fn []
        (doseq [v [true 1]]
          (let [full (get-card {:task_id "g-7" :verbosity v})]
            (is (= "kanban" (:store full)) (pr-str v))
            (is (map? (:content full)) (pr-str v))))))))

(def ^:private step-context
  {:plan-step-id "routed-1" :execution {:provider "openai" :model "test-model"}})

(defn- step-card
  "A plan-converted step card: its content carries :context and :created."
  [id]
  (-> (card id "Step" "todo" nil)
      (assoc-in [:content :context] step-context)
      (assoc-in [:content :created] "2026-12-06T09:30:00-0300")))

(deftest compact-view-is-pure
  (is (= {:id "x" :title "T" :status "todo" :priority "medium" :tags []
          :description "T body" :project pid :updated "2026-12-06T10:00:0xZ"}
         (update (mk/compact-view "x" (card "x" "T" "todo" nil) {}) :tags (constantly []))))
  (testing "a plan step card keeps its context and its own :created"
    (let [c (mk/compact-view "s-1" (step-card "s-1") {})]
      (is (= step-context (:context c)))
      (is (= "2026-12-06T09:30:00-0300" (:created c)))
      (is (= "2026-12-06T10:00:01Z" (:updated c)))))
  (testing "a JSON-string content is read: context, claim and fields survive"
    (let [e (-> (step-card "s-2")
                (assoc-in [:content :claim] {:owner "ling-7" :since "t"})
                (update :content json/write-str))
          c (mk/compact-view "s-2" e {})]
      (is (string? (:content e)))
      (is (= {:id "s-2" :title "Step" :status "todo" :priority "medium"
              :description "Step body" :project pid
              :context step-context :claim {:owner "ling-7" :since "t"}
              :created "2026-12-06T09:30:00-0300" :updated "2026-12-06T10:00:02Z"}
             (dissoc c :tags)))))
  (is (true? (mk/compact? {:verbosity "compact"})))
  (is (true? (mk/compact? {:verbosity :compact})))
  (is (false? (mk/compact? {:verbosity "full"})))
  (is (false? (mk/compact? {}))))

;; =============================================================================
;; 3. catchup kanban block: the caller's cards first
;; =============================================================================

(defn- summary []
  (binding [mkq/*board-source* (src/->seq-source board)]
    (cb/gather-board pid)))

(deftest held-cards-are-the-claimed-doing-and-review-cards
  (let [held (:held (summary))]
    (is (= [["k-1" "doing" "coordinator:b453dc4c"]
            ["k-3" "doing" "coordinator:8ea42467"]
            ["k-5" "doing" "ling-7"]
            ["k-2" "review" "coordinator:b453dc4c"]]
           (mapv (juxt :id :status :owner) held)))
    (is (= [{:id "k-1" :title "Mine doing" :status "doing"}
            {:id "k-2" :title "Mine review" :status "review"}]
           (cb/cards-held-by held "coordinator:b453dc4c")))
    (is (= [] (cb/cards-held-by held nil)))
    (is (= [] (cb/cards-held-by held "stranger")))))

(deftest caller-section-lists-my-cards-first
  (let [s (summary)]
    (testing "a holder sees :my-cards as the FIRST key, then counts and recent todos"
      (let [sec (cb/caller-section s "coordinator:b453dc4c")]
        (is (= :my-cards (first (keys sec))))
        (is (= ["k-1" "k-2"] (mapv :id (:my-cards sec))))
        (is (= {:todo 2 :inprogress 3 :inreview 1 :done 0} (:counts sec)))
        (is (= #{"k-4" "k-6"} (set (map :id (:recent-todos sec)))))
        (is (not (contains? sec :held)) "the board's raw :held never leaks")))
    (testing "a caller holding nothing gets exactly the old section"
      (is (= (cb/catchup-section (dissoc s :held)) (cb/caller-section s "stranger")))
      (is (= (cb/catchup-section (dissoc s :held)) (cb/caller-section s nil))))
    (testing "gather-kanban-summary keeps its old shape"
      (is (not (contains? (binding [mkq/*board-source* (src/->seq-source board)]
                            (cb/gather-kanban-summary pid))
                          :held))))))

(deftest my-cards-stays-first-only-while-the-block-has-at-most-eight-keys
  ;; caller-section builds an array-map, which keeps insertion order only up
  ;; to 8 keys. The block as emitted is {:_block ...} merged with the section
  ;; (catchup.format/contributed-sections), plus :truncation when the byte
  ;; backstop bites. A ninth summary key turns it into a hash map: :my-cards
  ;; is no longer first and the backstop no longer trims recent todos first.
  ;; This test fails then; move :my-cards to an ordered map before adding one.
  (let [sec    (cb/caller-section (summary) "coordinator:b453dc4c")
        block  (merge {:_block "kanban"} (dissoc sec :_block))
        dressed (assoc block :truncation {:dropped-bytes 1 :reason "catchup block byte ceiling"})]
    (is (<= (count dressed) 8)
        (str "the kanban block carries " (count dressed) " keys: " (vec (keys dressed))))
    (is (instance? clojure.lang.PersistentArrayMap dressed))
    (is (= [:_block :my-cards] (take 2 (keys dressed))))
    (is (= :truncation (last (keys dressed))))))

(deftest the-byte-backstop-trims-recent-todos-before-my-cards
  (let [many  (into board (for [i (range 40)]
                            (card (str "t-" (+ 10 i)) (apply str "todo " (repeat 60 "y")) "todo" nil)))
        s     (binding [mkq/*board-source* (src/->seq-source many)] (cb/gather-board pid))
        sec   (cb/caller-section s "coordinator:b453dc4c")
        block (merge {:_block "kanban"} sec)
        size  (count (json/write-str block))
        cut   (fmt/enforce-block-budget block (- size 200))]
    (is (:truncation cut) "the ceiling bit")
    (is (= ["k-1" "k-2"] (mapv :id (:my-cards cut))) "the caller's cards survive")
    (is (< (count (:recent-todos cut)) (count (:recent-todos sec))) "recent todos were trimmed")))

(def ^:private block-bound
  "Printed (JSON, UTF-8) byte bound of the kanban block for a caller holding
   ten cards with 200-character titles, two recent todos on the board: ten
   MyCards of about 125 bytes each (80-char title plus ellipsis), the counts,
   the scope tag and the hint. The raw titles alone are 2000 characters, so
   the bound fails if the title cap is removed."
  2000)

(defn- block-bytes [block]
  (alength (.getBytes ^String (json/write-str block) java.nio.charset.StandardCharsets/UTF_8)))

(deftest ten-held-cards-with-long-titles-stay-under-the-block-bound
  (let [me     "coordinator:b453dc4c"
        long-t (fn [i] (apply str "held " i " " (repeat 200 "z")))
        many   (into board (for [i (range 10)]
                             (card (str "h-" i) (subs (long-t i) 0 200) "doing" me)))
        s      (binding [mkq/*board-source* (src/->seq-source many)] (cb/gather-board pid))
        sec    (cb/caller-section s me)
        block  (merge {:_block "kanban"} sec)
        size   (block-bytes block)]
    (is (= 10 (count (:my-cards sec))) "held-cap cards listed")
    (is (every? #(= (inc cb/title-cap) (count (:title %))) (:my-cards sec))
        "each title is cut to title-cap characters plus one ellipsis")
    (is (every? #(.endsWith ^String (:title %) "…") (:my-cards sec)))
    (is (every? #(= #{:id :title} (set (keys %))) (:recent-todos sec))
        "with :my-cards present the recent todos carry no :tags")
    (is (< size block-bound) (str "printed block size " size " bytes"))
    (is (>= (reduce + (map (comp count :title :content) (filter #(= "doing" (get-in % [:content :status])) many)))
            block-bound)
        "the raw titles alone would break the bound"))
  (testing "a caller holding nothing keeps the tags on recent todos"
    (let [sec (cb/caller-section (summary) "stranger")]
      (is (every? #(contains? % :tags) (:recent-todos sec))))))

(defn- run-block-fresh
  "Run the kanban block once per CTX on the in-memory board with a clean
   block cache, restoring the cache afterwards."
  [& ctxs]
  (let [atoms (mapv var-get [#'bc/entries #'bc/refreshing #'bc/counters])
        prior (mapv deref atoms)]
    (try
      (bc/reset-cache!)
      (binding [mkq/*board-source* (src/->seq-source board)]
        (mapv #(bc/run-block cb/block (assoc % :project-id pid)) ctxs))
      (finally
        (doseq [[a v] (map vector atoms prior)] (reset! a v))))))

(deftest a-pid-suffixed-caller-sees-its-own-self-claim
  (testing "the session agent id resolves the caller (as claimed_by=me does)"
    (let [args {:_caller_id "ling-7:4242"}
          sid  (binding [ctx/*request-ctx* {:agent-id "ling-7" :caller-id "ling-7:4242"}]
                 (ctx/current-session-agent-id args))
          [sec] (run-block-fresh {:caller-id "ling-7:4242" :session-agent-id sid})]
      (is (= "ling-7" sid))
      (is (= [{:id "k-5" :title "Ling doing" :status "doing"}] (:my-cards sec)))))
  (testing "with no session agent id, the raw id minus its pid suffix is the second candidate"
    (let [[sec] (run-block-fresh {:caller-id "ling-7:4242"})]
      (is (= ["k-5"] (mapv :id (:my-cards sec))))))
  (testing "the raw id still matches when the session id is a coordinator's"
    (let [[sec] (run-block-fresh {:caller-id "coordinator:b453dc4c"
                                  :session-agent-id "coordinator:b453dc4c"})]
      (is (= ["k-1" "k-2"] (mapv :id (:my-cards sec))))))
  (testing "the bare coordinator role is never a candidate"
    (is (= ["coordinator:12345"]
           (#'cb/caller-candidates {:caller-id "coordinator:12345"})))
    (is (= ["ling-7" "ling-7:4242"]
           (#'cb/caller-candidates {:session-agent-id "ling-7" :caller-id "ling-7:4242"}))))
  (testing "a stranger with a pid suffix sees nothing"
    (let [[sec] (run-block-fresh {:caller-id "stranger:99"})]
      (is (not (contains? sec :my-cards))))))

(deftest the-block-is-keyed-by-caller-and-scans-the-board-once
  (let [scans (atom 0)
        source (reify src/IBoardSource
                 (scoped-board [_ _ _] (swap! scans inc) {:entries board :multi-project? false}))
        atoms  (mapv var-get [#'bc/entries #'bc/refreshing #'bc/counters])
        prior  (mapv deref atoms)]
    (try
      (bc/reset-cache!)
      (binding [mkq/*board-source* source]
        (let [mine   (bc/run-block cb/block {:project-id pid :caller-id "coordinator:b453dc4c"})
              theirs (bc/run-block cb/block {:project-id pid :caller-id "coordinator:8ea42467"})
              nobody (bc/run-block cb/block {:project-id pid :caller-id "stranger"})]
          (is (= ["k-1" "k-2"] (mapv :id (:my-cards mine))))
          (is (= ["k-3"] (mapv :id (:my-cards theirs))))
          (is (not (contains? nobody :my-cards)))
          (is (= 1 @scans) "three callers, one board scan")))
      (finally
        (doseq [[a v] (map vector atoms prior)] (reset! a v))))))
