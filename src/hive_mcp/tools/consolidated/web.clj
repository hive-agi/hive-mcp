(ns hive-mcp.tools.consolidated.web
  "Consolidated web tool — fetch (retrieve a URL) + search (web query).

   Folds the standalone `web_fetch` / `web_search` addon tools into a
   single command-dispatch root. Their handlers are resolved at call
   time from the extension registry, so hive-mcp core stays ignorant of
   which addon provides them (DIP) and there is no compile-time coupling.

   Commands: fetch, search"
  (:require [hive-mcp.tools.composite :as composite]
            [hive-mcp.tools.core :refer [mcp-error]]
            [hive-mcp.extensions.registry :as ext]
            [malli.core :as m]
            [hive-spi.tool.contract :as tool-contract]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Delegation to standalone addon tools (resolved at call time — DIP)
;; =============================================================================

(defn delegate-to-standalone
  "Return a handler that forwards params to a standalone registered addon
   tool's handler, resolved by name from the extension registry on each
   call (hot-reload safe). Returns an mcp-error when the tool is absent."
  [tool-name]
  (fn [params]
    (if-let [h (->> (ext/get-registered-tools)
                    (some (fn [t] (when (= tool-name (:name t)) (:handler t)))))]
      (h params)
      (mcp-error (str tool-name " tool not available (addon not loaded)")))))

(m/=> delegate-to-standalone [:=> [:cat :string] hive-mcp.tools.core/ToolHandler])

;; =============================================================================
;; Canonical Handlers (core — addons can override via contribute-commands!)
;; =============================================================================

(def command-specs
  "The core `web` commands as data: purpose, params (JSON schema) and the
   params a call needs. The ONE source of both the advertised inputSchema
   (`composite/specs->input-schema`) and `web help`
   (`composite/command-docs`). Params mirror what the standalone tools
   delegated to read (basic-tools-mcp web_fetch / web_search)."
  {"fetch"  {:summary  "Retrieve the contents of a URL (direct HTTP from the host, HTML stripped to text by default)."
             :params   {"url"        {:type "string" :description "Absolute http(s) URL to retrieve"}
                        "timeout_ms" {:type "integer" :minimum 1 :default 30000
                                      :description "Read timeout in ms"}
                        "as_text"    {:type "boolean" :default true
                                      :description "Strip HTML to plain text; false returns the raw body"}
                        "prompt"     {:type "string"
                                      :description "Optional extraction prompt (the basic-tools fetcher ignores it)"}}
             :required ["url"]}
   "search" {:summary  (str "Run a web search query. An addon that contributes `search` (hive-ingestor-firecrawl) answers it; "
                            "the core has no search backend of its own (basic-tools-mcp NullWebSearcher), so without "
                            "that addon it answers one error naming what to use instead.")
             :params   {"query"           {:type "string" :minLength 1 :description "Search query"}
                        "max_results"     {:type "integer" :minimum 1 :default 10
                                           :description "Max results to return"}
                        "allowed_domains" {:type "array" :items {:type "string"}
                                           :description "Restrict results to these hosts"}
                        "blocked_domains" {:type "array" :items {:type "string"}
                                           :description "Exclude these hosts"}}
             :required ["query"]}})

(def addon-backend-failure
  "Error texts that say an addon's search BACKEND could not answer, as opposed
   to a refused input: the categories hive-ingestor-firecrawl names
   (:web/search-empty-backend, :web/search-failed,
   :web/search-unrecognized-response), an exhausted egress, an uninitialized
   addon, and its fixed generic request failure. An input error (bad query,
   unexpected param) is not matched: the core backend would refuse it too."
  #"(?i)web/search-(empty-backend|failed|unrecognized-response)|no egress route|request failed|not initialized|backend.{0,40}unavailable")

(defn addon-search-failed?
  "True when RESULT, an addon's `web search` answer, is an error whose text
   names a backend failure (`addon-backend-failure`)."
  [result]
  (boolean (and (map? result) (:isError result)
                (re-find addon-backend-failure (composite/response-text result)))))

(m/=> addon-search-failed? [:=> [:cat :any] :boolean])

(def search-fallback
  "How `web search` falls back when an addon answers it and its backend
   fails: the core delegate (standalone web_search) is asked, and the answer
   says which backend failed and which served."
  {:addon-failed? addon-search-failed?
   :backend       "addon search backend"
   :core-backend  "core web_search backend (basic-tools-mcp IWebSearcher)"
   :next-steps    (str "read a page you already know with `web scrape url=<url>` (Firecrawl egress) "
                       "or `web fetch url=<url>` (direct), list a site's pages with `web map url=<site>`, "
                       "or retry the search later / narrow it with allowed_domains.")})

(def ^:private no-core-backend
  "What the core delegate answers when the host has no search backend: the
   standalone tool is absent, basic-tools-mcp's NullWebSearcher refuses
   (:web/no-searcher), or its emitter has no :web-search/done handler."
  #"(?i)web_search tool not available|no web search backend configured|web/no-searcher|no handler registered for event: :web-search")

(def ^:private no-core-backend-message
  (str "No core web search backend on this host: basic-tools-mcp's default searcher is "
       "NullWebSearcher and nothing installs a real one. `web search` is answered by an addon "
       "that contributes it (hive-ingestor-firecrawl). Mount that addon, or read a known page "
       "with `web fetch url=<url>` (or `web scrape url=<url>` when the addon is mounted)."))

(defn- core-search
  "The core `web search`: the standalone web_search delegate, its dead-backend
   answers (`no-core-backend`), thrown or returned, replaced by ONE actionable
   error. A host that installs a real searcher is answered by it unchanged."
  [params]
  (let [result (try ((delegate-to-standalone "web_search") params)
                    (catch Exception e (mcp-error (str "web_search threw: " (ex-message e)))))]
    (if (and (composite/response-error? result)
             (re-find no-core-backend (composite/response-text result)))
      (mcp-error no-core-backend-message)
      result)))

(def canonical-handlers
  ^{::composite/command-specs #'command-specs
    ::composite/fallback      {:search #'search-fallback}}
  {:fetch  (delegate-to-standalone "web_fetch")
   :search #'core-search})

(def handlers canonical-handlers)

;; =============================================================================
;; Tool Definition
;; =============================================================================

(def handle-web
  "Routes the core `web` commands plus whatever addons contribute under
   \"web\". Named, so the tool-def can register it BY VAR: a handler folded
   into the tool map by value never sees a reload of its own namespace
   (20260817195749-0d407e9c)."
  (composite/build-merged-handler "web" #'canonical-handlers))

(def tool-def
  {:name         "web"
   :consolidated true
   :description  "Web operations: fetch (retrieve the contents of a URL), search (run a web search query). `web help` lists every command with its params, bounds, defaults and an example; `web help <command>` (or `<command> help`) shows one."
   ;; The `command` description and the leading property order are the ones
   ;; `web` advertised before its schema was built from command-specs.
   :inputSchema  (composite/specs->input-schema
                  command-specs
                  {:command-description "Web operation to perform"
                   :property-order      ["url" "query" "prompt" "max_results"]})
   :handler      #'handle-web})

(defmethod tool-contract/tool-presentation "web" [_]
  ;; fetch and search read the network and change nothing here.
  {:title "Web fetch and search"
   :annotations {:destructiveHint false :openWorldHint true}})

(def tools [tool-def])
