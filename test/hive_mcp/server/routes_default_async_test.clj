(ns hive-mcp.server.routes-default-async-test
  "Tests for wrap-handler-default-async-for-commands and the memory
   tool's write-commands classification. Verifies:

   - Writes in the set get :async true injected.
   - Reads pass through unchanged.
   - Explicit :async false opts out (no injection).
   - Explicit :async true is left alone (no-op).
   - Commands outside the set are untouched regardless of direction."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.server.routes :as routes]
            [hive-mcp.tools.consolidated.memory :as cmem]
            [hive-mcp.tools.composite.default-async :as default-async]))

(defn- capture-handler
  "Return [handler captured-ref] where captured-ref is an atom that
   receives the args the handler was called with. Handler returns :ok."
  []
  (let [captured (atom nil)
        handler  (fn [args]
                   (reset! captured args)
                   :ok)]
    [handler captured]))

(deftest injects-async-for-write-commands-by-default
  (testing ":add is in write-commands and has no explicit :async → :async true injected"
    (let [[h cap] (capture-handler)
          wrapped (routes/wrap-handler-default-async-for-commands h cmem/write-commands)]
      (is (= :ok (wrapped {:command "add" :content "hi"})))
      (is (true? (:async @cap)))
      (is (= "add" (:command @cap)))
      (is (= "hi" (:content @cap))))))

(deftest respects-explicit-async-false-opt-out
  (testing "caller passed :async false — shim must not overwrite"
    (let [[h cap] (capture-handler)
          wrapped (routes/wrap-handler-default-async-for-commands h cmem/write-commands)]
      (wrapped {:command "add" :async false})
      (is (false? (:async @cap))))))

(deftest respects-explicit-async-true-for-reads
  (testing "caller passed :async true on a read — shim is no-op (value left alone)"
    (let [[h cap] (capture-handler)
          wrapped (routes/wrap-handler-default-async-for-commands h cmem/write-commands)]
      (wrapped {:command "search" :async true})
      (is (true? (:async @cap))))))

(deftest async-capable-tools-declare-async-in-their-schema
  (testing "the middleware honours async:false, but an UNDECLARED boolean false is
            stripped in transit — so honouring it below the schema boundary (as the
            tests above do) proves nothing about the wire. The property must be
            declared for the opt-out to arrive at all."
    (let [tool  (routes/make-tool cmem/tool-def)
          props (:properties (:inputSchema tool))]
      (is (seq (:default-async-commands cmem/tool-def))
          "guard: this tool is async-capable, so the opt-out must be advertised")
      (is (contains? props "async"))
      (is (= "boolean" (:type (get props "async")))))))

(deftest every-tool-advertises-async-opt-in
  (testing "wrap-handler-async runs in every tool's chain, so every tool declares
            `async`; without the declaration a client can never send it and a long
            call holds the agent loop"
    (let [tool  (routes/make-tool (dissoc cmem/tool-def :default-async-commands))
          props (:properties (:inputSchema tool))]
      (is (= "boolean" (:type (get props "async"))))
      (is (re-find #"background" (:description (get props "async")))
          "a sync-by-default tool gets the opt-in wording")
      (is (= "integer" (:type (get props "async-timeout-ms")))))))

(deftest a-tool-declaring-its-own-async-keeps-it
  (let [own  {:type "boolean" :description "tool-specific"}
        tool (routes/make-tool {:name "t" :description "d"
                                :inputSchema {:type "object"
                                              :properties {"async" own}}
                                :handler (fn [_] "ok")})]
    (is (= own (get-in tool [:inputSchema :properties "async"])))))

(deftest a-contributed-default-async-verb-is-queued-by-default
  (testing "the keyword a contribution's :default-async folds to is the one the
            wrapper derives from the command string a caller sends"
    (let [commands (default-async/contributed-commands
                    {"ship" {:default-async [:land :watch]}})
          [h cap]  (capture-handler)
          wrapped  (routes/wrap-handler-default-async-for-commands h commands)]
      (wrapped {:command "ship land"})
      (is (true? (:async @cap)))
      (wrapped {:command "ship status"})
      (is (not (contains? @cap :async)) "an undeclared verb of the same command stays in-band")
      (wrapped {:command "ship land" :async false})
      (is (false? (:async @cap)) "the caller's opt-out wins"))))

(deftest leaves-read-commands-synchronous
  (testing "read commands (not in set) pass through without :async key"
    (let [[h cap] (capture-handler)
          wrapped (routes/wrap-handler-default-async-for-commands h cmem/write-commands)]
      (wrapped {:command "search" :query "q"})
      (is (not (contains? @cap :async)) "read must not get :async injected")
      (is (= "search" (:command @cap))))))

(deftest injects-for-every-classified-write
  (testing "every write command in the set gets :async true by default"
    (doseq [cmd cmem/write-commands]
      (let [[h cap] (capture-handler)
            wrapped (routes/wrap-handler-default-async-for-commands h cmem/write-commands)]
        (wrapped {:command (name cmd)})
        (is (true? (:async @cap))
            (str "expected " cmd " to default-async"))))))

(deftest leaves-reads-unclassified-as-sync
  (testing "read commands must not appear in write-commands set"
    (doseq [cmd [:query :metadata :get :search :expiring :batch-get]]
      (is (not (contains? cmem/write-commands cmd))
          (str cmd " must stay synchronous by default")))))

(deftest edit-answers-in-the-same-turn-unless-async-is-asked-for
  (testing "edit and batch-edit are not default-async: the caller reads the entry back
            right after, and an async edit left no result it could see"
    (doseq [cmd ["edit" "batch-edit"]]
      (is (not (contains? cmem/write-commands (keyword cmd))))
      (let [[h cap] (capture-handler)
            wrapped (routes/wrap-handler-default-async-for-commands h cmem/write-commands)]
        (wrapped {:command cmd :id "x"})
        (is (not (contains? @cap :async)) (str cmd " must stay in-band by default"))
        (wrapped {:command cmd :id "x" :async true})
        (is (true? (:async @cap)) "an explicit async:true still queues it")))))

(deftest command-string-coerced-to-keyword
  (testing "handler receives :command as string — shim keywordizes for membership check"
    (let [[h cap] (capture-handler)
          wrapped (routes/wrap-handler-default-async-for-commands h cmem/write-commands)]
      (wrapped {:command "batch-add"})
      (is (true? (:async @cap))))))

(deftest missing-command-passes-through-unchanged
  (testing "args without a :command key are passed through untouched"
    (let [[h cap] (capture-handler)
          wrapped (routes/wrap-handler-default-async-for-commands h cmem/write-commands)]
      (wrapped {:foo :bar})
      (is (= {:foo :bar} @cap)))))
