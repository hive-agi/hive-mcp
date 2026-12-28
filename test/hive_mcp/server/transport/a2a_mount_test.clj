(ns hive-mcp.server.transport.a2a-mount-test
  "The A2A seam of hive-mcp.

   1. The pre-1.0 gateway is gone: its namespaces are off the classpath and no
      source file names them.
   2. The port: hive-mcp reaches A2A only through hive-addon's IAddon, under
      addon id hive.a2a. One conformance suite runs against the stub below
      AND, when io.github.hive-agi/hive-a2a is on the classpath (the
      :a2a-module alias), against the real addon.
   3. The agent card: with the real addon, the card is the A2A 1.0 shape
      propolis defines, at /.well-known/agent-card.json, and the pre-1.0 path
      answers 404."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as proto]
            [hive-mcp.server.transport.a2a-mount :as mount]
            [malli.core :as m])
  (:import (java.net URI)
           (java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers)))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;;; ---------------------------------------------------------------------------
;;; 1. legacy gateway gone and unreferenced
;;; ---------------------------------------------------------------------------

(def ^:private legacy-nses
  '[hive-mcp.transport.a2a hive-mcp.transport.a2a.handlers
    hive-mcp.transport.a2a.schema hive-mcp.server.transport.a2a-gateway])

(defn- ns->resource [sym]
  (str (-> (name sym) (str/replace "-" "_") (str/replace "." "/")) ".clj"))

(deftest legacy-gateway-namespaces-are-gone
  (doseq [sym legacy-nses]
    (is (nil? (io/resource (ns->resource sym))) (str sym " is still on the classpath"))))

(deftest no-source-names-the-legacy-gateway
  (let [needles (into (mapv str legacy-nses) ["/.well-known/agent.json" "start-a2a-gateway!"])
        files   (->> ["src" "dev" "test"]
                     (map io/file)
                     (filter #(.isDirectory ^java.io.File %))
                     (mapcat file-seq)
                     (filter #(re-find #"\.clj[cs]?$" (.getName ^java.io.File %)))
                     (remove #(= "a2a_mount_test.clj" (.getName ^java.io.File %))))
        hits    (for [f files
                      :let [text (slurp f)]
                      n needles
                      :when (str/includes? text n)]
                  [(str f) n])]
    (is (pos? (count files)))
    (is (empty? hits) (pr-str (vec hits)))))

;;; ---------------------------------------------------------------------------
;;; 2. the port, against the stub and the real addon
;;; ---------------------------------------------------------------------------

(defrecord StubA2A [state]
  proto/IAddon
  (addon-id [_] mount/addon-id)
  (addon-type [_] :native)
  (capabilities [_] #{:tools :health-reporting})
  (initialize! [_ _config]
    (swap! state assoc :running {:url "http://127.0.0.1:0" :mode :stub})
    {:success? true :errors [] :metadata (:running @state)})
  (shutdown! [_] (swap! state dissoc :running) nil)
  (tools [_]
    [{:name "a2a"
      :description "stub"
      :inputSchema {:type "object" :properties {"command" {:type "string" :enum ["status"]}}}
      :handler (fn [_] {:content [{:type "text" :text (pr-str {:running? (boolean (:running @state))})}]})}])
  (schema-extensions [_] {})
  (health [_] {:status (if (:running @state) :ok :down) :details (or (:running @state) {})})
  (excluded-tools [_] #{})
  (hooks [_] {}))

(defn- stub-provider [] (->StubA2A (atom {})))

(defn- real-provider
  "The real hive.a2a addon when its manifest is on the classpath, else nil.
   Resolved by symbol: hive-mcp never requires an A2A implementation."
  []
  (when (io/resource "META-INF/hive-addons/hive-a2a.edn")
    (when-let [ctor (requiring-resolve 'hive-a2a.addon/addon-ctor)]
      (ctor))))

(defn- providers []
  (cond-> [[:stub (stub-provider)]]
    (real-provider) (conj [:real (real-provider)])))

(def ^:private init-config
  {:addon/id mount/addon-id :addon/config {:a2a/port 0 :a2a/host "127.0.0.1"}})

(defn- status-through-port [addon state]
  (mount/a2a-status (constantly {:addon addon :state state}) #(proto/health (:addon %))))

(defn- conformance [label addon]
  (testing (str "provider " label)
    (is (= mount/addon-id (proto/addon-id addon)))
    (is (every? (set (proto/capabilities addon)) [:tools :health-reporting]))
    (is (= :not-mounted (:status (status-through-port addon :registered)))
        "registered but not initialized is not mounted")
    (try
      (let [res (proto/initialize! addon init-config)]
        (is (true? (:success? res)) (pr-str res))
        (let [h (proto/health addon)]
          (is (= :ok (:status h)))
          (is (map? (:details h))))
        (let [st (status-through-port addon :active)]
          (is (m/validate mount/A2AStatus st))
          (is (= :mounted (:status st))))
        (let [tool (some #(when (= "a2a" (:name %)) %) (proto/tools addon))]
          (is (some? tool) "the addon contributes the a2a tool")
          (is (str/includes? (get-in ((:handler tool) {"command" "status"}) [:content 0 :text])
                             ":running? true"))))
      (finally (proto/shutdown! addon)))
    (is (not= :ok (:status (proto/health addon))) "shutdown stops it")))

(deftest the-a2a-port-conforms
  (doseq [[label addon] (providers)]
    (conformance label addon)))

(deftest the-real-adapter-is-checked-when-present
  (testing "a classpath with the module runs the suite against it"
    (is (= (some? (io/resource "META-INF/hive-addons/hive-a2a.edn"))
           (boolean (some #(= :real (first %)) (providers)))))))

(deftest absent-module-answers-not-mounted
  (let [st (mount/a2a-status (constantly nil) (constantly nil))]
    (is (m/validate mount/A2AStatus st))
    (is (= {:status :not-mounted :addon "hive.a2a" :reason mount/not-mounted-reason} st))
    (is (str/starts-with? (:reason st) "A2A not mounted"))))

(deftest a-throwing-port-is-not-mounted-never-a-throw
  (is (= :not-mounted (:status (mount/a2a-status #(throw (ex-info "boom" {})) (constantly {}))))))

(deftest status-of-arms
  (is (= :mounted (:status (mount/status-of {:state :active} {:status :ok}))))
  (is (= {:status :not-mounted :addon "hive.a2a" :reason mount/not-mounted-reason :state :error}
         (mount/status-of {:state :error} nil)))
  (is (= :not-mounted (:status (mount/status-of {:state :active} nil)))
      "an active entry that reports no health is not mounted"))

(deftest the-host-registry-default-answers-a-status
  (is (m/validate mount/A2AStatus (mount/a2a-status))))

;;; ---------------------------------------------------------------------------
;;; 3. agent card: the A2A 1.0 shape from propolis
;;; ---------------------------------------------------------------------------

(defn- http-get [url]
  (let [resp (.send (HttpClient/newHttpClient)
                    (.build (HttpRequest/newBuilder (URI/create url)))
                    (HttpResponse$BodyHandlers/ofString))]
    {:status (.statusCode resp) :body (.body resp)}))

(deftest agent-card-is-the-a2a-1-0-shape
  (if-let [addon (real-provider)]
    (try
      (is (:success? (proto/initialize! addon init-config)))
      (let [url  (get-in (proto/health addon) [:details :url])
            resp (http-get (str url "/.well-known/agent-card.json"))
            card (json/read-str (:body resp) :key-fn keyword)
            ifc  (first (:supportedInterfaces card))]
        (is (= 200 (:status resp)))
        (is (= "JSONRPC" (:protocolBinding ifc)))
        (is (= "1.0" (:protocolVersion ifc)))
        (is (string? (:url ifc)))
        (is (not (contains? card :url)) "1.0 moved url into supportedInterfaces")
        (is (not (contains? card :authentication)) "1.0 uses securitySchemes")
        (is (not (contains? (:capabilities card) :stateTransitionHistory)))
        (is (seq (:skills card)))
        (when-let [->card (requiring-resolve 'propolis.a2a.sdk.codec/->agent-card)]
          (is (some? (->card (json/read-str (:body resp) :key-fn keyword)))
              "propolis's codec reads the card"))
        (is (= 404 (:status (http-get (str url "/.well-known/agent.json"))))
            "the pre-1.0 card path is a plain 404"))
      (finally (proto/shutdown! addon)))
    (testing "without the module, hive-mcp serves no card of its own"
      (is (nil? (io/resource (ns->resource 'hive-mcp.transport.a2a)))))))
