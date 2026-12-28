(ns hive-mcp.tools.cli-make-handler-golden-test
  "Characterization (golden) tests for `hive-mcp.tools.cli/make-cli-handler`.

   Every arm of the dispatcher is called once and its answer, together with
   the calls it made to the handlers, is compared with the literal value the
   function returned before its refactor (HIVE-DRY D6). A difference here is a
   behaviour change, not a test to update."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-mcp.tools.cli :as cli]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private calls (atom []))

(defn- spy [id]
  (fn [params]
    (swap! calls conj [id params])
    {:type "text" :text (str "ran " (name id))}))

(def ^:private nested
  (cli/make-cli-handler
   {:spawn  (spy :spawn)
    :status {:list (spy :status-list) :detail (spy :status-detail)}
    :dag    {:start (spy :dag-start) :_handler (spy :dag-default)}
    :ship   {:help (spy :ship-help) :land (spy :ship-land)}
    :carto  {:_handler (spy :carto-router)}}))

(def ^:private with-own-help
  (cli/make-cli-handler {:help (spy :own-help) :status (spy :status)}))

(def ^:private documented
  (cli/make-cli-handler
   (with-meta {:get (spy :get) :put (spy :put)}
     {::cli/tool-name    "store"
      ::cli/command-docs (constantly
                          {"get" {:summary "Read one."
                                  :params {"id" {:type "string" :description "Entry id"}}
                                  :required ["id"]
                                  :leaf? true}
                           "put" {:summary "Write one."}})})))

(def ^:private opaque-leaves
  (cli/make-cli-handler
   (with-meta {:foo (spy :foo) :bar (spy :bar)}
     {::cli/opaque-roots  #{:foo :bar}
      ::cli/command-docs (constantly {"foo" {:summary "Foo." :leaf? true}})})))

(def ^:private routed
  (cli/make-cli-handler
   (with-meta {:add (spy :add)}
     {::cli/tool-name   "memory"
      ::cli/root-oracle (constantly {:names #{"memory" "cloak"} :hidden #{"cloak"}})})))

(def ^:private broken
  (cli/make-cli-handler
   {:ok     (spy :ok)
    :broken (with-meta {} {:hive-mcp.dispatch.lazy/load-error "boom"})}))

(def ^:private coerced
  (cli/make-cli-handler {:q (spy :q)} {:max_depth [:int]}))

(def ^:private var-tree {:ping (spy :ping)})

(def ^:private by-var (cli/make-cli-handler #'var-tree))

(def ^:private cases
  "label -> [handler params]."
  {"nil command"                  [nested {}]
   "blank command"                [nested {:command ""}]
   "whitespace command"           [nested {:command "   "}]
   "number command"               [nested {:command 42}]
   "keyword command"              [nested {:command :spawn}]
   "root help"                    [nested {:command "help"}]
   "help <cmd> without docs"      [nested {:command "help status"}]
   "leaf"                         [nested {:command "spawn" :x 1}]
   "bare subdomain listing"       [nested {:command "status"}]
   "nested leaf"                  [nested {:command "status list"}]
   "nested leaf extra words"      [nested {:command "status list extra"}]
   "nested unknown verb"          [nested {:command "status bogus"}]
   "subdomain trailing help"      [nested {:command "status help"}]
   "leaf trailing help"           [nested {:command "status list help"}]
   "default handler bare"         [nested {:command "dag"}]
   "default handler help"         [nested {:command "dag help"}]
   "default handler verb"         [nested {:command "dag start"}]
   "default handler fallthrough"  [nested {:command "dag whatever"}]
   "subdomain own help bare"      [nested {:command "ship"}]
   "subdomain own help leaf"      [nested {:command "ship help"}]
   "own help subtree leaf help"   [nested {:command "ship land help"}]
   "opaque router"                [nested {:command "carto anything"}]
   "opaque router help"           [nested {:command "carto help"}]
   "auto-qualified lead"          [nested {:command "carto_callers" :x 1}]
   "auto-qualified enumerable"    [nested {:command "list"}]
   "unknown near miss"            [nested {:command "statsu"}]
   "unknown trailing help"        [nested {:command "nope help"}]
   "unknown root word"            [nested {:command "zzz"}]
   "tree help leaf: root help"    [with-own-help {:command "help"}]
   "tree help leaf: help <cmd>"   [with-own-help {:command "help status"}]
   "docs root help"               [documented {:command "help"}]
   "docs help <leaf>"             [documented {:command "help get"}]
   "docs help <non-leaf>"         [documented {:command "help put"}]
   "docs <leaf> help"             [documented {:command "get help"}]
   "docs <non-leaf> help"         [documented {:command "put help"}]
   "opaque leaf documented help"  [opaque-leaves {:command "foo help"}]
   "opaque leaf undocumented help" [opaque-leaves {:command "bar help"}]
   "opaque leaf help <cmd>"       [opaque-leaves {:command "help foo"}]
   "root route hint trailing"     [routed {:command "cloak help"}]
   "root route hint verb"         [routed {:command "cloak on"}]
   "lazy load error"              [broken {:command "broken verb"}]
   "coerce ok"                    [coerced {:command "q" :max_depth "3" :s "x"}]
   "coerce nil field dropped"     [coerced {:command "q" :max_depth nil}]
   "coerce error"                 [coerced {:command "q" :max_depth "abc"}]
   "coerce unknown command"       [coerced {:command "nope"}]
   "var root"                     [by-var {:command "ping"}]})

(defn- answer
  "What the handler returned for PARAMS, and the handler calls it made."
  [h params]
  (reset! calls [])
  (let [r (h params)]
    {:result r :calls @calls}))

(defn record
  "Every case's answer, sorted by label: how the golden value below was
   generated, against the function before its refactor."
  []
  (into (sorted-map)
        (map (fn [[label [h params]]] [label (answer h params)]))
        cases))

(def ^:private golden
  {"auto-qualified enumerable"
   {:result {:type "text", :text "ran status-list"},
    :calls [[:status-list {:command "status list"}]]},
   "auto-qualified lead"
   {:result {:type "text", :text "ran carto-router"},
    :calls [[:carto-router {:command "carto carto_callers", :x 1}]]},
   "bare subdomain listing"
   {:result
    {:type "text",
     :text "'status' commands:\n  - status detail\n  - status list"},
    :calls []},
   "blank command"
   {:result
    {:type "text",
     :text "Unknown command: . Valid: carto, dag, ship, spawn, status",
     :isError true},
    :calls []},
   "coerce error"
   {:result
    {:type "text",
     :text "Parameter error: Expected integer, got \"abc\"",
     :isError true},
    :calls []},
   "coerce nil field dropped"
   {:result {:type "text", :text "ran q"}, :calls [[:q {:command "q"}]]},
   "coerce ok"
   {:result {:type "text", :text "ran q"},
    :calls [[:q {:command "q", :max_depth 3, :s "x"}]]},
   "coerce unknown command"
   {:result
    {:type "text",
     :text "Unknown command: nope. Valid: q",
     :isError true},
    :calls []},
   "default handler bare"
   {:result {:type "text", :text "ran dag-default"},
    :calls [[:dag-default {:command "dag"}]]},
   "default handler fallthrough"
   {:result {:type "text", :text "ran dag-default"},
    :calls [[:dag-default {:command "dag whatever"}]]},
   "default handler help"
   {:result
    {:type "text",
     :text
     "'dag' commands:\n  - dag start\nBare 'dag' runs its default handler."},
    :calls []},
   "default handler verb"
   {:result {:type "text", :text "ran dag-start"},
    :calls [[:dag-start {:command "dag start"}]]},
   "docs <leaf> help"
   {:result
    {:type "text",
     :text
     "  - get: Read one.\n      id (string; required): Entry id\n      e.g. store {\"command\":\"get\",\"id\":\"<id>\"}"},
    :calls []},
   "docs <non-leaf> help"
   {:result
    {:type "text",
     :text
     "  - put: Write one.\n      (no params)\n      e.g. store {\"command\":\"put\"}"},
    :calls []},
   "docs help <leaf>"
   {:result
    {:type "text",
     :text
     "  - get: Read one.\n      id (string; required): Entry id\n      e.g. store {\"command\":\"get\",\"id\":\"<id>\"}"},
    :calls []},
   "docs help <non-leaf>"
   {:result
    {:type "text",
     :text "Unknown command: help put. Valid: get, put",
     :isError true},
    :calls []},
   "docs root help"
   {:result
    {:type "text",
     :text
     "Available commands:\n  - get: Read one.\n      id (string; required): Entry id\n      e.g. store {\"command\":\"get\",\"id\":\"<id>\"}\n  - put: Write one.\n      (no params)\n      e.g. store {\"command\":\"put\"}\n\nOne command alone: command=\"<command> help\"."},
    :calls []},
   "help <cmd> without docs"
   {:result
    {:type "text",
     :text
     "Unknown command: help status. Valid: carto, dag, ship, spawn, status",
     :isError true},
    :calls []},
   "keyword command"
   {:result {:type "text", :text "ran spawn"},
    :calls [[:spawn {:command :spawn}]]},
   "lazy load error"
   {:result
    {:type "text",
     :text
     "Subdomain 'broken' failed to load: boom. Fix the cause; a later call retries the load (no reload needed).",
     :isError true},
    :calls []},
   "leaf"
   {:result {:type "text", :text "ran spawn"},
    :calls [[:spawn {:command "spawn", :x 1}]]},
   "leaf trailing help"
   {:result
    {:type "text",
     :text
     "  - status list\n      (no params)\n      e.g. <tool> {\"command\":\"status list\"}"},
    :calls []},
   "nested leaf"
   {:result {:type "text", :text "ran status-list"},
    :calls [[:status-list {:command "status list"}]]},
   "nested leaf extra words"
   {:result {:type "text", :text "ran status-list"},
    :calls [[:status-list {:command "status list extra"}]]},
   "nested unknown verb"
   {:result
    {:type "text",
     :text
     "Unknown command: status bogus. Valid: carto, dag, ship, spawn, status. 'status' routes: status detail, status list",
     :isError true},
    :calls []},
   "nil command"
   {:result
    {:type "text",
     :text "Unknown command: . Valid: carto, dag, ship, spawn, status",
     :isError true},
    :calls []},
   "number command"
   {:result
    {:type "text",
     :text "Unknown command: 42. Valid: carto, dag, ship, spawn, status",
     :isError true},
    :calls []},
   "opaque leaf documented help"
   {:result
    {:type "text",
     :text
     "  - foo: Foo.\n      (no params)\n      e.g. <tool> {\"command\":\"foo\"}"},
    :calls []},
   "opaque leaf help <cmd>"
   {:result
    {:type "text",
     :text
     "  - foo: Foo.\n      (no params)\n      e.g. <tool> {\"command\":\"foo\"}"},
    :calls []},
   "opaque leaf undocumented help"
   {:result {:type "text", :text "ran bar"},
    :calls [[:bar {:command "bar help"}]]},
   "opaque router"
   {:result {:type "text", :text "ran carto-router"},
    :calls [[:carto-router {:command "carto anything"}]]},
   "opaque router help"
   {:result {:type "text", :text "ran carto-router"},
    :calls [[:carto-router {:command "carto help"}]]},
   "own help subtree leaf help"
   {:result
    {:type "text",
     :text
     "  - ship land\n      (no params)\n      e.g. <tool> {\"command\":\"ship land\"}"},
    :calls []},
   "root help"
   {:result
    {:type "text",
     :text
     "Available commands:\n  - carto\n  - dag\n  - dag start\n  - ship help\n  - ship land\n  - spawn\n  - status detail\n  - status list"},
    :calls []},
   "root route hint trailing"
   {:result
    {:type "text",
     :text
     "`cloak` is a tool of its own, not a `memory` command: call the `cloak` tool with command=\"help\" (hidden from tools/list on this install; add \"cloak\" to [:tool-roots :visible] in config.edn to list it). Unknown command: cloak help. Valid: add",
     :isError true},
    :calls []},
   "root route hint verb"
   {:result
    {:type "text",
     :text
     "`cloak` is a tool of its own, not a `memory` command: call the `cloak` tool with command=\"on\" (hidden from tools/list on this install; add \"cloak\" to [:tool-roots :visible] in config.edn to list it). Unknown command: cloak on. Valid: add",
     :isError true},
    :calls []},
   "subdomain own help bare"
   {:result {:type "text", :text "ran ship-help"},
    :calls [[:ship-help {:command "ship help"}]]},
   "subdomain own help leaf"
   {:result {:type "text", :text "ran ship-help"},
    :calls [[:ship-help {:command "ship help"}]]},
   "subdomain trailing help"
   {:result
    {:type "text",
     :text "'status' commands:\n  - status detail\n  - status list"},
    :calls []},
   "tree help leaf: help <cmd>"
   {:result {:type "text", :text "ran own-help"},
    :calls [[:own-help {:command "help status"}]]},
   "tree help leaf: root help"
   {:result
    {:type "text", :text "Available commands:\n  - help\n  - status"},
    :calls []},
   "unknown near miss"
   {:result
    {:type "text",
     :text
     "Unknown command: statsu. Valid: carto, dag, ship, spawn, status",
     :isError true},
    :calls []},
   "unknown root word"
   {:result
    {:type "text",
     :text
     "Unknown command: zzz. Valid: carto, dag, ship, spawn, status",
     :isError true},
    :calls []},
   "unknown trailing help"
   {:result
    {:type "text",
     :text
     "Unknown command: nope help. Valid: carto, dag, ship, spawn, status",
     :isError true},
    :calls []},
   "var root"
   {:result {:type "text", :text "ran ping"},
    :calls [[:ping {:command "ping"}]]},
   "whitespace command"
   {:result
    {:type "text",
     :text
     "Unknown command:    . Valid: carto, dag, ship, spawn, status",
     :isError true},
    :calls []}})

(deftest make-cli-handler-answers-match-the-golden-record
  (doseq [[label [h params]] (sort-by key cases)]
    (testing label
      (is (contains? golden label) "case has no golden value")
      (is (= (get golden label) (answer h params))))))

(deftest a-throwing-handler-propagates
  (let [h (cli/make-cli-handler {:boom (fn [_] (throw (ex-info "kaboom" {:k 1})))})]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"kaboom" (h {:command "boom"})))))

(deftest an-error-result-passes-through-unchanged
  (let [err {:type "text" :text "nope" :isError true}
        h   (cli/make-cli-handler {:fail (fn [_] err)})]
    (is (identical? err (h {:command "fail"})))))
