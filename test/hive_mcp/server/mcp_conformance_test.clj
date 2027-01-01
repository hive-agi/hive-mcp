(ns hive-mcp.server.mcp-conformance-test
  "Every advertised tool and every tool result, held to the MCP wire schemas of
   propolis (propolis.mcp.schema, propolis 0.1.5, the version :deps pins).

   The tool universe is READ from the registry (`routes/build-server-spec`, the
   one advertised surface boot and every transport install), never listed by
   hand: a tool added tomorrow is checked tomorrow.

   Three layers, each validated against the propolis contract of every
   revision it applies to:
     1. tools/list   each made tool's advertised def (`Tool`), its inputSchema
                     against propolis `InputSchema` AND the JSON Schema 2020-12
                     metaschema (a property over generated tool defs too), and
                     the tools/list result the SDK method answers
                     (`ListToolsResult`).
     2. the chain    for EVERY advertised tool, its own 11-layer middleware
                     chain (its name, schema and default-async commands) around
                     a success handler and an error handler (`mcp-error`), the
                     output read as the CallToolResult the SDK sends.
     3. the wire     tools/call through the SDK method table (the method the
                     stdio and HTTP transports both dispatch into), result read
                     off the JSON-RPC answer.

   One contract, two providers (axiom 20260729111910-400b5763): the stub tool
   shape the rest of this test tree builds (`stub-provider`) and the real
   registry (`real-provider`) are put through the SAME `tool-violations` and
   `result-violations`, so a stub that drifts from the wire fails here.

   A case the server does not meet is a FINDING, not a bent test: it is kept as
   a known-failing expectation that names the finding id. It asserts the
   current (non-conformant) behaviour, so it turns red the day the server is
   fixed, and the fix then flips it to the conformant assertion."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [malli.error :as me]
            [propolis.mcp.revisions :as rev]
            [propolis.mcp.schema :as ps]
            [io.modelcontext.clojure-sdk.server :as sdk]
            [io.modelcontext.clojure-sdk.specs :as sdk-specs]
            [hive-mcp.channel.async-result :as async-buf]
            [hive-mcp.channel.piggyback :as piggyback]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.server.registration :as registration]
            [hive-mcp.server.routes :as routes]
            [hive-mcp.server.routes.middleware :as mw]
            [hive-mcp.tools.core :as tc]
            [hive-mcp.transport.mcp-http :as mcp-http])
  (:import [com.fasterxml.jackson.databind ObjectMapper]
           [com.networknt.schema JsonSchemaFactory SpecVersion$VersionFlag]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Findings this suite pins (memory command=finding)
;; =============================================================================

(def iserror-on-content-item
  "A tool error built by `mcp-error` (or any refusal of the chain) carries
   isError on the CONTENT ITEM; no layer lifts it to the CallToolResult, so a
   client reads the call as a success at the protocol level."
  "finding-17a61e43459c")

(def nil-message-error-text
  "`mcp-error` with a nil message yields a text block whose :text is nil;
   ContentBlock requires a string."
  "finding-0af541300b10")

(def sdk-drops-result-iserror
  "The SDK (mcp-clojure-sdk server.clj coerce-tool-response) rebuilds the
   result from :content and drops a result-level isError the chain returns."
  "finding-d458db4edcf2")

;; =============================================================================
;; The contract, as propolis states it
;; =============================================================================

(def sdk-revisions
  "The revisions the SDK the transports ride on negotiates (it answers one of
   these to any initialize)."
  sdk-specs/supported-protocol-versions)

(def legacy-revisions
  "Every initialize-era revision propolis models: hive-mcp speaks initialize."
  (filterv #(= :legacy (rev/era %)) rev/ordered))

(defn- explain [schema value]
  (some-> (m/explain schema value) me/humanize))

(defn tool-violations
  "{revision humanized-error} for every revision whose Tool contract the
   advertised def TOOL does not meet. Empty when it conforms."
  [tool]
  (into {}
        (keep (fn [r] (when-let [e (explain (ps/schema-for :tool r) tool)] [r e])))
        rev/ordered))

(defn result-violations
  "{revision humanized-error} for every SDK revision whose CallToolResult
   contract RESULT does not meet. Empty when it conforms."
  [result]
  (into {}
        (keep (fn [r] (when-let [e (explain (ps/schema-for :call-tool-result r) result)] [r e])))
        sdk-revisions))

(def ^:private metaschema-2020-12
  (delay (.getSchema (JsonSchemaFactory/getInstance SpecVersion$VersionFlag/V202012)
                     (java.net.URI. "https://json-schema.org/draft/2020-12/schema"))))

(def ^:private object-mapper (ObjectMapper.))

(defn json-schema-violations
  "The JSON Schema 2020-12 metaschema's messages for SCHEMA (Clojure data, as
   it goes on the wire). Empty when SCHEMA is a valid 2020-12 schema."
  [schema]
  (mapv str (.validate @metaschema-2020-12
                       (.readTree ^ObjectMapper object-mapper ^String (json/write-str schema)))))

;; =============================================================================
;; Providers: the stub shape the test tree builds, and the real registry
;; =============================================================================

(defn- stub-def
  "The tool def the rest of this test tree hand-builds (tools_list_order_test,
   routes_async_false_test): name, description, an object inputSchema and a
   handler returning one text item."
  [n]
  {:name n :description (str "stub " n)
   :inputSchema {:type "object"
                 :properties {"command" {:type "string" :description "op"}}}
   :handler (fn [_] (tc/mcp-success (str "stub " n)))})

(def ^:private stub-names ["alpha" "beta" "gamma"])

(defn stub-provider
  "Made tools (make-tool output) of the stub shape."
  []
  (mapv (comp routes/make-tool stub-def) stub-names))

(defn real-provider
  "Made tools of the advertised surface, as the server spec carries them."
  []
  (:tools (routes/build-server-spec)))

(def providers {:stub stub-provider :real real-provider})

(defn- defs-of
  "Raw defs of provider PID, for re-chaining with a side-effect-free handler."
  [pid]
  (case pid
    :stub (mapv stub-def stub-names)
    :real (vec (routes/advertised-tool-defs))))

(defn- advertised [made] (dissoc made :handler))

;; =============================================================================
;; Calling a chain without the live channels
;; =============================================================================

(defmacro ^:private quietly
  "BODY with the hivemind and async journals stubbed, as
   routes_async_false_test does."
  [& body]
  `(with-redefs [piggyback/get-messages       (fn [& _#] nil)
                 async-buf/record-submission! (fn [& _#] true)
                 async-buf/enqueue-result!    (fn [& _#] nil)]
     ~@body))

(defn- rechained
  "TOOL-DEF's own made tool (name, schema, default-async commands, the whole
   chain) with its raw handler replaced by RAW."
  [tool-def raw]
  (routes/make-tool (assoc tool-def :handler raw)))

(defn- success-raw [_] (tc/mcp-success "ok"))
(defn- error-raw [_] (tc/mcp-error "boom"))

(def ^:private probe-args {"command" "probe" "async" false "_caller_id" "mcp-conformance-test"})

(defn- chain-result
  "The CallToolResult hive-mcp's chain hands the SDK for MADE called on ARGS:
   the made handler's own output, read BEFORE the SDK touches it, so a fix in
   the middleware shows here even while the SDK still loses it (layer 3)."
  [made args]
  (quietly ((:handler made) args)))

(defn- context-of [made]
  (doto (sdk/create-context! {:name "conformance" :version "0" :tools []})
    (-> :tools (reset! (routes/tool-table made)))))

(defn- sdk-call
  "tools/call through the SDK method table over a context holding MADE, the way
   the transports dispatch it; returns the JSON-RPC answer's :result."
  [made tool-name]
  (quietly
   (-> (mcp-http/answer (mcp-http/sdk-dispatch (context-of made))
                        {:jsonrpc "2.0" :id 1 :method "tools/call"
                         :params {:name tool-name
                                  :arguments (update-keys probe-args keyword)}})
       :body :result)))

;; =============================================================================
;; 1. tools/list
;; =============================================================================

(deftest the-universe-comes-from-the-registry
  (let [made (real-provider)]
    (is (seq made))
    (is (= (map :name (routes/advertised-tool-defs)) (map :name made))
        "the advertised surface is the registry's, not a hand list")
    (is (= (count made) (count (distinct (map :name made)))) "every name once")
    (is (every? (comp fn? :handler) made))))

(deftest every-advertised-tool-is-a-propolis-tool
  (doseq [[pid provider] providers
          made (provider)
          :let [tool (advertised made)]]
    (testing (str (name pid) " " (:name tool))
      (is (= {} (tool-violations tool))
          "the advertised def meets Tool on every revision propolis models")
      (is (m/validate ps/InputSchema (:inputSchema tool)))
      (is (= [] (json-schema-violations (:inputSchema tool)))
          "the inputSchema is a valid JSON Schema 2020-12 schema"))))

(deftest tools-list-is-a-propolis-list-tools-result
  (doseq [[pid provider] providers
          :let [result (registration/receive-tools-list nil (context-of (provider)) nil)]
          r legacy-revisions]
    (testing (str (name pid) " " r)
      (is (seq (:tools result)))
      (is (nil? (explain (ps/schema-for :list-tools-result r) result))))))

(def ^:private gen-prop-name
  "Property names an addon may declare, provider-illegal spellings included
   (`preview?`, a space, a dot): make-tool must advertise a legal schema anyway."
  (gen/one-of [(gen/fmap #(str "p" %) gen/nat)
               (gen/elements ["preview?" "dry run" "a.b" "x/y" "café" "_meta" "command"])]))

(def ^:private gen-prop-schema
  (gen/one-of [(gen/elements [{:type "string"} {:type "integer"} {:type "boolean"}
                              {:type "number" :minimum 0}
                              {:type "string" :enum ["a" "b"]}
                              {:type "array" :items {:type "string"}}
                              {:type "object" :additionalProperties true}])
               (gen/fmap (fn [d] {:type "string" :description d}) gen/string-alphanumeric)]))

(def ^:private gen-tool-def
  (gen/let [n     (gen/fmap #(str "gen-tool-" %) gen/nat)
            props (gen/map gen-prop-name gen-prop-schema {:max-elements 6})
            req   (gen/vector-distinct (gen/elements (cons "command" (keys props))) {:max-elements 3})]
    {:name n :description (str "generated " n)
     :inputSchema (cond-> {:type "object"
                           :properties (assoc props "command" {:type "string" :description "op"})}
                    (seq req) (assoc :required req))
     :handler success-raw}))

(defspec any-made-tool-is-a-propolis-tool-with-a-2020-12-input-schema 100
  (prop/for-all [tool-def gen-tool-def]
    (let [tool (advertised (routes/make-tool tool-def))]
      (and (= {} (tool-violations tool))
           (= [] (json-schema-violations (:inputSchema tool)))))))

;; =============================================================================
;; 2. the chain: every tool's own chain, success and error
;; =============================================================================

(deftest every-chain-answers-a-propolis-call-tool-result
  (doseq [pid (keys providers)
          tool-def (defs-of pid)
          [kind raw] [[:success success-raw] [:error error-raw]]
          :let [result (chain-result (rechained tool-def raw) probe-args)]]
    (testing (str (name pid) " " (:name tool-def) " " (name kind))
      (is (vector? (:content result)))
      (is (= {} (result-violations result))
          "the chain's output meets CallToolResult on every SDK revision"))))

(deftest a-success-result-is-not-an-error
  (doseq [pid (keys providers)
          tool-def (defs-of pid)
          :let [result (chain-result (rechained tool-def success-raw) probe-args)]]
    (testing (str (name pid) " " (:name tool-def))
      (is (not (true? (:isError result))))
      (is (not-any? :isError (:content result))))))

(deftest known-failing-error-results-carry-no-result-level-isError
  (testing (str "KNOWN-FAILING " iserror-on-content-item
                ": MCP puts a tool error on CallToolResult.isError; hive-mcp leaves it"
                " on the content item. When fixed, flip both assertions.")
    (doseq [pid (keys providers)
            tool-def (defs-of pid)
            :let [result (chain-result (rechained tool-def error-raw) probe-args)]]
      (testing (str (name pid) " " (:name tool-def))
        (is (nil? (:isError result))
            (str iserror-on-content-item ": conformant is (true? (:isError result))"))
        (is (true? (:isError (first (:content result))))
            (str iserror-on-content-item ": the error flag sits on the content item"))))))

(deftest known-failing-a-guard-refusal-is-flagged-on-the-item
  (testing (str "KNOWN-FAILING " iserror-on-content-item
                ": a refusal made by the chain itself (the guard layer) lands the same way")
    (try
      (ext/register! :guard/decide (fn [_ _] {:guard/verdict :deny :guard/reason "conformance"}))
      (doseq [pid (keys providers)
              tool-def (defs-of pid)
              :let [result (chain-result (rechained tool-def success-raw) probe-args)]]
        (testing (str (name pid) " " (:name tool-def))
          (is (= {} (result-violations result)))
          (is (nil? (:isError result)) iserror-on-content-item)
          (is (true? (:isError (first (:content result)))))))
      (finally (ext/deregister! :guard/decide)
               (mw/reset-guard-floor!)))))

(deftest known-failing-nil-message-error-is-not-a-text-block
  (testing (str "KNOWN-FAILING " nil-message-error-text
                ": (mcp-error nil) carries :text nil; ContentBlock text is a string."
                " When fixed, flip to (= {} violations).")
    (let [result (chain-result (rechained (stub-def "nil-error") (fn [_] (tc/mcp-error nil)))
                               probe-args)]
      (is (nil? (:text (first (:content result)))))
      (is (= (set sdk-revisions) (set (keys (result-violations result))))
          nil-message-error-text))))

;; =============================================================================
;; 3. the wire: tools/call through the SDK method table
;; =============================================================================

(deftest wire-success-is-a-propolis-call-tool-result
  (doseq [pid (keys providers)
          tool-def (defs-of pid)
          :let [result (sdk-call [(rechained tool-def success-raw)] (:name tool-def))]]
    (testing (str (name pid) " " (:name tool-def))
      (is (= {} (result-violations result)))
      (is (not (true? (:isError result)))))))

(deftest known-failing-wire-error-is-a-success-at-the-protocol-level
  (testing (str "KNOWN-FAILING " iserror-on-content-item)
    (doseq [pid (keys providers)
            tool-def (defs-of pid)
            :let [result (sdk-call [(rechained tool-def error-raw)] (:name tool-def))]]
      (testing (str (name pid) " " (:name tool-def))
        (is (= {} (result-violations result)) "the shape itself is valid")
        (is (nil? (:isError result))
            (str iserror-on-content-item ": conformant is (true? (:isError result))"))
        (is (true? (:isError (first (:content result)))))))))

(deftest known-failing-the-sdk-drops-a-result-level-isError
  (testing (str "KNOWN-FAILING " sdk-drops-result-iserror
                ": a chain that DID put isError on the result would still lose it in"
                " sdk/coerce-tool-response. When fixed, flip to (true? ...).")
    (let [conformant {:content [{:type "text" :text "boom"}] :isError true}]
      (is (= {} (result-violations conformant)) "the input is a conformant error result")
      (is (nil? (:isError (sdk/coerce-tool-response {} conformant)))
          sdk-drops-result-iserror)
      (is (nil? (:isError (sdk-call [(rechained (stub-def "conformant-error") (fn [_] conformant))]
                                    "conformant-error")))
          sdk-drops-result-iserror))))

(deftest a-thrown-handler-error-does-reach-the-result
  (testing "the one path that sets CallToolResult.isError: the SDK's catch of a throw"
    (let [made   (rechained (stub-def "conformance-throw") (fn [_] (throw (ex-info "thrown" {}))))
          result (sdk-call [made] "conformance-throw")]
      (is (= {} (result-violations result)))
      (is (true? (:isError result))))))
