(ns probes.triple-create-off-differential
  "Probe (not a test): staging's memory-kanban loaded beside the head as
   rv.stg.memory-kanban; generated create calls run through both create*
   with the shared store and ambient reads stubbed; with the card-triple
   switch off, the store writes must be identical."
  (:require [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-mcp.context.request :as ctx]
            [hive-mcp.swarm.datascript :as ds]
            [hive-mcp.tools.kanban.transitions :as kt]
            [hive-mcp.tools.kanban.triple :as triple]
            [hive-mcp.tools.memory-kanban]
            [hive-mcp.tools.memory.crud :as mem-crud]
            [hive-mcp.tools.memory.scope :as scope]
            [hive-mcp.vectordb.kanban-facade :as kanban-facade]))

(defn load-staging! [rev]
  (let [src (:out (sh/sh "git" "show" (str rev ":src/hive_mcp/tools/memory_kanban.clj")))]
    (assert (str/starts-with? src "(ns hive-mcp.tools.memory-kanban"))
    (binding [*ns* *ns*]
      (load-string (str/replace-first src "(ns hive-mcp.tools.memory-kanban" "(ns rv.stg.memory-kanban")))
    true))

(def g-ref (gen/one-of [(gen/elements ["dep" "c1" "" "20261208000000-aaaaaaaa"])
                        (gen/hash-map :check (gen/elements ["k" "j"]) :sha (gen/elements ["s" "t" nil]))
                        (gen/hash-map :card (gen/elements ["d1" "d2"]))]))
(def g-chk (gen/one-of [(gen/elements ["a" "b" "review" ""])
                        (gen/hash-map :check (gen/elements ["a" "review"]) :kind (gen/elements ["verdict" nil]))]))
(def g-opt (fn [g] (gen/one-of [(gen/return ::absent) (gen/return nil) g])))

(def g-params
  (gen/let [title       (gen/elements ["t" "Title two"])
            status      (gen/elements [nil "todo" "doing" "inprogress" "review" "inreview" "done"])
            priority    (gen/elements [nil "high" "medium" "low"])
            tags        (gen/elements [nil [] ["epic:x"] ["priority-high" "wave:1"] ["scope:project:other" "a"]])
            description (gen/elements [nil "body"])
            content     (gen/elements [nil "" "content body"])
            context     (gen/elements [nil "ctx"])
            requires    (g-opt (gen/one-of [(gen/vector g-ref 0 3) (gen/list g-ref)]))
            establishes (g-opt (gen/one-of [(gen/vector g-chk 0 3) (gen/list g-chk)]))
            sha         (g-opt (gen/elements ["" "  " "s1" "abc123"]))]
    (into {} (remove (fn [[_ v]] (= ::absent v)))
          {:title title :status status :priority priority :tags tags :description description
           :content content :context context :directory "/tmp/kanban-probe"
           :requires requires :establishes establishes :sha sha})))

(defn run-create [create-var params]
  (let [writes (atom [])]
    (with-redefs [mem-crud/handle-add          (fn [m] (swap! writes conj m) {:type "text" :text "new-id"})
                  kanban-facade/active-key     (constantly :kanban)
                  kanban-facade/query-entries  (fn [& _] [])
                  kanban-facade/get-entry-by-id (fn [_] (throw (ex-info "no read when off" {})))
                  kt/kanban-timestamp          (constantly "2026-12-08T00:00:00")
                  scope/get-current-project-id (constantly "hive-mcp")
                  ctx/current-agent-id         (constantly "agent-x")
                  ds/register-kanban-movement! (fn [_] nil)]
      (let [res (try (@create-var params) (catch Throwable t {:threw (ex-message t)}))]
        {:result res :writes @writes}))))

(defn differential [n seed]
  (let [inputs (gen/sample (gen/scale (constantly 30) g-params) n)
        _      seed
        diffs  (binding [triple/*enabled?* false]
                 (vec (keep (fn [p]
                              (let [a (run-create (resolve 'rv.stg.memory-kanban/create*) p)
                                    b (run-create #'hive-mcp.tools.memory-kanban/create* p)]
                                (when (not= a b) {:params p :staging a :head b})))
                            inputs)))
        carrying (count (filter #(some % [:requires :establishes :sha]) inputs))]
    {:inputs (count inputs) :carrying-triple-keys carrying
     :writes (count (filter #(seq (:writes (run-create #'hive-mcp.tools.memory-kanban/create* %))) (take 50 inputs)))
     :differences (count diffs) :first (first diffs)}))
