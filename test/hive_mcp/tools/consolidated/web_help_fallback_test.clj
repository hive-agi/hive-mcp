(ns hive-mcp.tools.consolidated.web-help-fallback-test
  "The `web` root's documented help and its addon -> core search fallback.

   Help is drawn from the data the schema is built from: the core
   `command-specs` and each addon contribution's :summary/:params. The
   fallback answers `web search` through the core delegate when an addon's
   search backend fails, and says so. Stubs go through the real ports (the
   command contribution registry and the dynamic tool registry), never
   with-redefs."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.tools.cli :as cli]
            [hive-mcp.tools.composite :as composite]
            [hive-mcp.tools.consolidated.web :as web]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private addon :web-help-fallback-test-addon)

(defn- stub-tool
  "A standalone tool NM answering with F, registered for the call of BODY-FN."
  [nm f body-fn]
  (ext/register-tool! {:name nm :description (str nm " stub")
                       :inputSchema {:type "object" :properties {}}
                       :handler f})
  (try (body-fn) (finally (ext/deregister-tool! nm))))

(defn- with-contributions [cmds f]
  (ext/contribute-commands! "web" addon cmds)
  (try (f) (finally (ext/retract-commands! "web" addon))))

(defn- web! [params] (web/handle-web params))

(defn- text [r] (composite/response-text r))

(def ^:private scrape-contribution
  {"scrape" {:handler (fn [p] {:type "text" :text (str "SCRAPED " (:url p))})
             :description "Scrape one page to Markdown."
             :params {"url" {:type "string" :maxLength 2048 :description "Public HTTP(S) URL"}}}})

(defn- addon-search [answer]
  {"search" {:handler (fn [_] answer)
             :description "Search the web through the test addon."
             :params {"query" {:type "string" :maxLength 400 :description "Search query"}
                      "max_results" {:type "integer" :minimum 1 :maximum 10 :default 5
                                     :description "Results to return"}}}})

;; =============================================================================
;; Help
;; =============================================================================

(deftest root-help-documents-every-core-command
  (let [t (text (web! {:command "help"}))]
    (testing "each command with its purpose"
      (is (str/includes? t "  - fetch: Retrieve the contents of a URL"))
      (is (str/includes? t "  - search: Run a web search query")))
    (testing "each param with type, bounds, default and requiredness"
      (is (str/includes? t "url (string; required): Absolute http(s) URL to retrieve"))
      (is (str/includes? t "timeout_ms (integer; min 1; default 30000)"))
      (is (str/includes? t "max_results (integer; min 1; default 10)"))
      (is (str/includes? t "allowed_domains (array of string)")))
    (testing "one example call per command"
      (is (str/includes? t "e.g. web {\"command\":\"fetch\",\"url\":\"<url>\"}"))
      (is (str/includes? t "e.g. web {\"command\":\"search\",\"query\":\"<query>\"}")))))

(deftest root-help-documents-addon-contributions-from-their-spec
  (with-contributions (merge scrape-contribution
                             (addon-search {:type "text" :text "ok"}))
    (fn []
      (let [t (text (web! {:command "help"}))]
        (is (str/includes? t "  - scrape: Scrape one page to Markdown. [addon web-help-fallback-test-addon]"))
        (is (str/includes? t "url (string; max length 2048): Public HTTP(S) URL"))
        (is (str/includes? t "e.g. web {\"command\":\"scrape\",\"url\":\"<url>\"}"))
        (testing "an addon command that overrides a core one says so, with its own params"
          (is (str/includes? t "search: Search the web through the test addon. [addon web-help-fallback-test-addon; replaces the core search]"))
          (is (str/includes? t "max_results (integer; min 1; max 10; default 5)")))))))

(deftest one-command-help-in-either-spelling
  (with-contributions scrape-contribution
    (fn []
      (doseq [cmd ["help search" "search help"]]
        (let [t (text (web! {:command cmd}))]
          (is (str/starts-with? t "  - search: Run a web search query") cmd)
          (is (not (str/includes? t "fetch")) cmd)))
      (is (str/includes? (text (web! {:command "scrape help"})) "url (string; max length 2048)")
          "an addon leaf answers `<command> help` from its spec without being invoked"))))

(deftest schema-and-help-share-one-source
  (let [props (get-in web/tool-def [:inputSchema :properties])]
    (is (= ["fetch" "search" "help"] (get-in props ["command" :enum])))
    (is (every? #(contains? props %) (mapcat (comp keys :params val) web/command-specs)))
    (is (str/starts-with? (get-in props ["url" :description]) "[fetch] "))
    (is (str/starts-with? (get-in props ["query" :description]) "[search] "))
    (is (= 10 (get-in props ["max_results" :default])))
    (testing "the `command` property and the leading order are the ones web advertised before"
      (is (= "Web operation to perform" (get-in props ["command" :description])))
      (is (= ["command" "url" "query" "prompt" "max_results"] (take 5 (keys props)))))))

(deftest a-tool-without-command-specs-keeps-the-bare-listing
  (let [h (composite/build-merged-handler "web-help-fallback-test-bare" {:a (fn [_] nil)})]
    (is (= "Available commands:\n  - a" (:text (h {:command "help"})))
        "documented help is opt-in through ::command-specs")))

(deftest a-tree-without-docs-keeps-the-bare-listing
  (let [h (cli/make-cli-handler {:a (fn [_] nil) :b {:c (fn [_] nil)}})]
    (is (= "Available commands:\n  - a\n  - b c" (:text (h {:command "help"}))))))

(deftest param-line-states-every-bound
  (is (= "      q (string; min length 1; max length 400; required): Query"
         (cli/param-line "q" {:type "string" :minLength 1 :maxLength 400 :description "Query"} true)))
  (is (= "      mode (string; one of a, b; default \"a\")"
         (cli/param-line "mode" {:type "string" :enum ["a" "b"] :default "a"} false)))
  (is (= "      n (integer|string)"
         (cli/param-line "n" {:anyOf [{:type "integer"} {:type "string"}]} false))))

(deftest param-line-states-array-item-enum-and-bounds
  (is (= (str "      categories (array of string; max items 10; item max length 253; "
              "items one of github, pdf): Narrow")
         (cli/param-line "categories" {:type "array" :maxItems 10
                                       :items {:type "string" :maxLength 253 :enum ["github" "pdf"]}
                                       :description "Narrow"} false)))
  (is (= "      d (array of string)"
         (cli/param-line "d" {:type "array" :items {:type "string"}} false))
      "items with no bound and no enum add nothing"))

(def ^:private constrained-search
  {"search" {:handler (fn [_] {:type "text" :text "ok"})
             :description "Search with constraints."
             :params {"query" {:type "string" :description "Search query"}
                      "max_results" {:type "integer" :minimum 1 :maximum 10}
                      "scrape_results" {:type "boolean" :default false}
                      "allowed_domains" {:type "array" :items {:type "string"}}
                      "blocked_domains" {:type "array" :items {:type "string"}}}
             :required ["query"]
             :exclusive [["allowed_domains" "blocked_domains"]]
             :conditional [{:param "max_results" :when {"scrape_results" true} :maximum 3
                            :note "each hit is a page scrape"}]
             :examples ["web {\"command\": \"search\", \"query\": \"malli\"}"
                        "web {\"command\": \"search\", \"query\": \"malli\", \"scrape_results\": true, \"max_results\": 3}"]}})

(deftest a-contribution-states-exclusion-conditional-bounds-and-examples
  (with-contributions constrained-search
    (fn []
      (doseq [t [(text (web! {:command "help"})) (text (web! {:command "search help"}))]]
        (is (str/includes? t "      not together: allowed_domains, blocked_domains"))
        (is (str/includes? t "      max_results: max 3 when scrape_results=true (each hit is a page scrape)"))
        (is (str/includes? t "e.g. web {\"command\": \"search\", \"query\": \"malli\"}"))
        (is (str/includes? t "\"scrape_results\": true, \"max_results\": 3}"))
        (is (not (str/includes? t "\"query\":\"<query>\"")) "examples replace the synthesized call")))))

(deftest a-doc-without-constraints-renders-as-before
  (is (= (str "  - c: C\n      q (string)\n      e.g. t {\"command\":\"c\",\"q\":\"<q>\"}")
         (cli/format-command-help "t" "c" {:summary "C" :params {"q" {:type "string"}}}))))

;; =============================================================================
;; Fallback
;; =============================================================================

(def ^:private empty-backend
  {:isError true
   :content [{:type "text"
              :text "Firecrawl search failed on egress mullvad (web/search-empty-backend, HTTP 200). No result set."}]})

(deftest a-failed-addon-backend-is-answered-by-the-core-delegate
  (let [calls (atom 0)]
    (stub-tool "web_search" (fn [p] (swap! calls inc) {:content [{:type "text" :text (str "CORE HITS " (:query p))}]})
      (fn []
        (with-contributions (addon-search empty-backend)
          (fn []
            (let [r (web! {:command "search" :query "clojure"})
                  t (text r)]
              (is (not (:isError r)))
              (is (= 1 @calls))
              (is (str/includes? t "[fallback] The addon search backend failed"))
              (is (str/includes? t "web/search-empty-backend") "names what failed")
              (is (str/includes? t "Answered by the core web_search backend") "names who served")
              (is (str/includes? t "CORE HITS clojure")))))))))

(deftest both-backends-failing-is-one-actionable-error
  (stub-tool "web_search" (fn [_] (throw (ex-info "No handler registered for event: :web-search/done" {})))
    (fn []
      (with-contributions (addon-search empty-backend)
        (fn []
          (let [r (web! {:command "search" :query "clojure"})
                t (text r)]
            (is (:isError r))
            (is (str/includes? t "failed on every backend"))
            (is (str/includes? t "egress mullvad (web/search-empty-backend"))
            (is (str/includes? t "No core web search backend on this host")
                "the dead :web-search/done delegate is named as what it is")
            (is (not (str/includes? t ":web-search/done")))
            (is (str/includes? t "web scrape url=<url>") "says what to do instead")))))))

(deftest no-core-delegate-is-also-reported
  (with-contributions (addon-search empty-backend)
    (fn []
      (let [t (text (web! {:command "search" :query "clojure"}))]
        (is (str/includes? t "No core web search backend on this host"))
        (is (str/includes? t "web/search-empty-backend"))))))

(deftest without-any-search-backend-the-core-answers-one-actionable-error
  (doseq [[label answer] [["NullWebSearcher" (fn [_] {:isError true :content [{:type "text" :text "No web search backend configured. Install a provider downstream and call basic-tools-mcp.web.api/set-default-searcher!."}]})]
                          ["missing done handler" (fn [_] (throw (ex-info "No handler registered for event: :web-search/done" {})))]]]
    (stub-tool "web_search" answer
      (fn []
        (let [r (web! {:command "search" :query "q"})
              t (text r)]
          (is (:isError r) label)
          (is (str/includes? t "No core web search backend on this host") label)
          (is (str/includes? t "hive-ingestor-firecrawl") label)
          (is (str/includes? t "web fetch url=<url>") label)))))
  (testing "with no web_search tool at all"
    (is (str/includes? (text (web! {:command "search" :query "q"}))
                       "No core web search backend on this host")))
  (testing "help says so"
    (is (str/includes? (text (web! {:command "search help"})) "the core has no search backend of its own"))))

(deftest addon-success-and-input-errors-pass-through-untouched
  (let [calls (atom 0)]
    (stub-tool "web_search" (fn [_] (swap! calls inc) {:content [{:type "text" :text "CORE"}]})
      (fn []
        (with-contributions (addon-search {:content [{:type "text" :text "ADDON HITS"}]})
          #(is (= "ADDON HITS" (text (web! {:command "search" :query "q"})))))
        (let [bad {:isError true :content [{:type "text" :text "Query must be 1-400 characters."}]}]
          (with-contributions (addon-search bad)
            #(is (= bad (web! {:command "search" :query ""})))))
        (is (zero? @calls) "the core is asked only when the addon backend failed")))))

(deftest without-an-addon-search-the-core-answers-directly
  (stub-tool "web_search" (fn [_] {:content [{:type "text" :text "CORE"}]})
    #(is (= "CORE" (text (web! {:command "search" :query "q"}))))))
