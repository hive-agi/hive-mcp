(ns hive-mcp.transport.jsonrpc-envelopes-golden-test
  "Wire bytes of every JSON-RPC envelope the MCP HTTP transport and the
   WebSocket transport build: answered requests, accepted notifications, each
   error arm with its code and id echo (null id included), and the refused
   batch. The bodies are pinned as the exact JSON text the transport writes,
   so a change of key order, of a null field or of an echoed id shows."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is]]
            [hive-mcp.transport.mcp-http :as mh]
            [hive-mcp.transport.websocket :as ws]
            [hive-test.golden :refer [deftest-golden-fn]]
            [manifold.stream :as ms]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defrecord EchoDispatch [notes]
  mh/IRpcDispatch
  (request! [_ method params]
    (case method
      "ping"         {}
      "tools/list"   {:tools [{:name "echo" :description "Echo"}]}
      "echo"         {:params params}
      "nil"          nil
      "rpc.discover" {:reserved true}
      "boom"         (throw (ex-info "boom" {:secret "do-not-leak"}))
      :method-not-found))
  (notify! [_ method params]
    (swap! notes conj [method params])
    nil))

(def bodies
  "Label and POST body, one per arm of parse-message and answer."
  [[:request-int-id          "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}"]
   [:request-string-id       "{\"jsonrpc\":\"2.0\",\"id\":\"a\",\"method\":\"tools/list\"}"]
   [:request-zero-id         "{\"jsonrpc\":\"2.0\",\"id\":0,\"method\":\"ping\"}"]
   [:request-negative-id     "{\"jsonrpc\":\"2.0\",\"id\":-7,\"method\":\"ping\"}"]
   [:request-big-id          "{\"jsonrpc\":\"2.0\",\"id\":9007199254740993,\"method\":\"ping\"}"]
   [:params-object           "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"echo\",\"params\":{\"text\":\"hi\",\"n\":[1,2]}}"]
   [:params-array            "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"echo\",\"params\":[1,\"two\",null]}"]
   [:params-null             "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"echo\",\"params\":null}"]
   [:params-string           "{\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"echo\",\"params\":\"x\"}"]
   [:result-null             "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"nil\"}"]
   [:reserved-rpc-method     "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"rpc.discover\"}"]
   [:unknown-method          "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"no/such\"}"]
   [:handler-throws          "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"boom\"}"]
   [:notification            "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}"]
   [:notification-params     "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/progress\",\"params\":{\"n\":1}}"]
   [:notification-params-null "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/x\",\"params\":null}"]
   [:not-json                "{nope"]
   [:empty-body              ""]
   [:json-string             "\"ping\""]
   [:json-number             "42"]
   [:batch                   "[{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"},{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"ping\"}]"]
   [:empty-batch             "[]"]
   [:wrong-version           "{\"jsonrpc\":\"1.0\",\"id\":2,\"method\":\"ping\"}"]
   [:missing-version         "{\"id\":4,\"method\":\"ping\"}"]
   [:missing-method          "{\"jsonrpc\":\"2.0\",\"id\":3}"]
   [:response-posted         "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}"]
   [:method-not-string       "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":7}"]
   [:null-id                 "{\"jsonrpc\":\"2.0\",\"id\":null,\"method\":\"ping\"}"]
   [:float-id                "{\"jsonrpc\":\"2.0\",\"id\":1.5,\"method\":\"ping\"}"]
   [:object-id               "{\"jsonrpc\":\"2.0\",\"id\":{\"a\":1},\"method\":\"ping\"}"]
   [:array-id                "{\"jsonrpc\":\"2.0\",\"id\":[1],\"method\":\"ping\"}"]
   [:bool-id                 "{\"jsonrpc\":\"2.0\",\"id\":true,\"method\":\"ping\"}"]])

(defn- post [handler body]
  (select-keys (handler {:request-method :post :uri "/mcp" :headers {} :body body})
               [:status :body]))

(defn mcp-http-wire
  "Status and exact response text for every body, plus the notifications the
   dispatch port received, in order."
  []
  (let [notes   (atom [])
        handler (mh/make-handler (->EchoDispatch notes) nil)]
    {:replies   (mapv (fn [[label body]] [label (post handler body)]) bodies)
     :delivered @notes}))

(deftest-golden-fn mcp-http-wire-golden
  "test/golden/transport/envelopes/mcp-http-wire.edn"
  mcp-http-wire)

(def ^:private kinds [:parse-error :invalid-request :method-not-found :internal-error])

(defn constructor-wire
  "JSON text of rpc-error over every kind, id shape and message presence, and
   of rpc-result over every id shape and result shape."
  []
  {:rpc-error  (vec (for [kind kinds id [nil "a" 7] msg [nil "m"]]
                      [[id kind msg] (json/write-str (mh/rpc-error id kind msg))]))
   :rpc-result (vec (for [id [nil "a" 7] v [nil {} [1] "s" {:k {:n 1}}]]
                      [[id v] (json/write-str (mh/rpc-result id v))]))})

(deftest-golden-fn mcp-http-constructors-golden
  "test/golden/transport/envelopes/mcp-http-constructors.edn"
  constructor-wire)

(def ^:private clients-atom @(resolve 'hive-mcp.transport.websocket/clients))

(defn ws-notify-wire
  "Exact text one connected WebSocket client receives from notify! for each
   method and params shape."
  []
  (let [sink (ms/stream 16)
        prev @clients-atom]
    (reset! clients-atom #{sink})
    (try
      (vec (for [[method params] [["notifications/progress" {:n 1 :total 2}]
                                  ["notifications/tools/list_changed" nil]
                                  ["swarm/taskCompleted" {:task-id "123" :status "done"}]
                                  ["x" [1 "two"]]
                                  ["x" "s"]
                                  ["x" {:nested {:a [1 {:b nil}]}}]]]
             (do (ws/notify! method params)
                 [[method params] @(ms/try-take! sink nil 1000 ::timeout)])))
      (finally (reset! clients-atom prev)))))

(deftest-golden-fn websocket-notify-wire-golden
  "test/golden/transport/envelopes/websocket-notify-wire.edn"
  ws-notify-wire)

(deftest every-body-is-answered
  (is (= (count bodies) (count (:replies (mcp-http-wire)))))
  (is (not-any? #(= ::timeout (second %)) (ws-notify-wire))))

(deftest wire-fix-refused-message-echoes-only-a-valid-id
  ;; JSON-RPC 2.0 ids are a string, a number or null, and RpcErrorBody pins
  ;; string or integer; before propolis the refusal echoed any id verbatim.
  (let [h (mh/make-handler (->EchoDispatch (atom [])) nil)
        id-of #(get (json/read-str (:body (post h %)) :key-fn keyword) :id ::absent)]
    (doseq [bad ["{\"jsonrpc\":\"2.0\",\"id\":1.5,\"method\":\"ping\"}"
                 "{\"jsonrpc\":\"2.0\",\"id\":{\"a\":1},\"method\":\"ping\"}"
                 "{\"jsonrpc\":\"2.0\",\"id\":[1],\"method\":\"ping\"}"
                 "{\"jsonrpc\":\"2.0\",\"id\":true,\"method\":\"ping\"}"]]
      (is (nil? (id-of bad)) bad))
    (is (= 2 (id-of "{\"jsonrpc\":\"1.0\",\"id\":2,\"method\":\"ping\"}")))
    (is (= "s" (id-of "{\"jsonrpc\":\"1.0\",\"id\":\"s\",\"method\":\"ping\"}")))))

(deftest wire-fix-notify-omits-nil-params
  ;; JSON-RPC 2.0 params, when present, is a structured value; null is not one.
  (let [frames (into {} (ws-notify-wire))]
    (is (= "{\"jsonrpc\":\"2.0\",\"method\":\"notifications\\/tools\\/list_changed\"}"
           (frames ["notifications/tools/list_changed" nil])))))
