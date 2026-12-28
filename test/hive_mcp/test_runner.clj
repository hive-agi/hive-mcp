(ns hive-mcp.test-runner
  "Entry point of the default test tier (:test, :test-unit): cognitect's
   test-runner with the network tripwire (hive-mcp.test-support.net-guard)
   installed first. Every option is cognitect's own.

   The default-tier UNIVERSE lives here, not in the alias :main-opts. That is
   the whole point: cognitect.test-runner UNIONS -n with -r (a namespace runs
   when it is named OR matches a regex), so an alias that carried the
   whole-suite -r turned a focused `-n <ns>` into the entire suite. The runner
   now applies the default-tier regex ONLY when the caller named no namespace
   selector (-n, -r or -v), so:

     clojure -M:test-unit                 ; the whole unit tier
     clojure -M:test-unit -n hive-mcp.x-test   ; just that namespace
     clojure -M:test-unit -v hive-mcp.x-test/some-test  ; just that var
     clojure -M:test-unit -r 'hive-mcp.addons\\..*'     ; the caller's regex

   After the run, any refused connect (a non-loopback host, or a loopback
   live-service port such as Chroma :8000 or the serving hive-mcp :7911)
   is printed with the frames that made it and the run exits non-zero, even
   when every assertion passed: the default tier does not reach live
   resources, so reaching one is a red run."
  (:require [cognitect.test-runner :as runner]
            [clojure.tools.cli :as cli]
            [hive-mcp.test-support.net-guard :as guard]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def default-tier-ns-regex
  "The default-tier namespace universe: every -test namespace under hive-mcp
   except the backend-coupled suites, which live behind :test-backends. Applied
   only when the caller gave no namespace selector — see `selection`."
  #"^hive-mcp\.(?!backends\.).*-test$")

(defn selection
  "Cognitect options with the default-tier universe applied.

   - a caller who named namespaces (-n and/or -r) gets EXACTLY those: the
     default regex is not added, so `-n one-test` runs one namespace;
   - a caller who named only vars (-v) gets the namespaces those vars live in,
     so a one-var run does not load (or require) the whole unit tree;
   - a caller who named nothing gets the default-tier regex.

   Every other option (-d, -e, -i, -v) passes through untouched."
  [opts]
  (let [named-ns   (get opts :namespace)
        named-re   (get opts :namespace-regex)
        named-var  (get opts :var)]
    (cond
      (seq named-ns)
      opts

      (seq named-re)
      opts

      (seq named-var)
      (let [unqualified (remove #(some? (clojure.core/namespace %)) named-var)]
        (when (seq unqualified)
          (throw (ex-info (str "-v needs a QUALIFIED var symbol (ns/var); got "
                               (pr-str (vec unqualified)))
                          {:error :unqualified-var
                           :vars (vec unqualified)})))
        (assoc opts :namespace
               (into #{} (map #(symbol (clojure.core/namespace %))) named-var)))

      :else
      (assoc opts :namespace-regex #{default-tier-ns-regex}))))

(defn- report-violations! [vs]
  (println)
  (println (str "NETWORK TRIPWIRE: the default tier reached " (count vs)
                " live or non-loopback target(s). Move the test onto a stub, or"
                " tag it ^:e2e under test-e2e/ with an explicit sandbox."))
  (doseq [[uri group] (group-by :uri vs)]
    (println (str "  " uri " " (:reason (first group)) " x" (count group)))
    (doseq [f (:frames (first group))] (println (str "      at " f)))))

(defn -main
  "cognitect.test-runner/-main, plus the default-tier universe and the tripwire
   verdict."
  [& args]
  (guard/install!)
  (let [parsed (cli/parse-opts args runner/cli-options)]
    (when (:errors parsed)
      (run! println (:errors parsed))
      (System/exit 1))
    (when (get-in parsed [:options :test-help])
      (println (:summary parsed))
      (System/exit 0))
    (let [opts   (try
                   (selection (:options parsed))
                   (catch clojure.lang.ExceptionInfo e
                     (if (= :unqualified-var (:error (ex-data e)))
                       (do (println (str "hive-mcp.test-runner: " (.getMessage e)))
                           (System/exit 1))
                       (throw e))))
          result (runner/test opts)
          vs     (guard/violations-seen)]
      (when (seq vs) (report-violations! vs))
      (shutdown-agents)
      (System/exit (if (and (zero? (+ (:fail result 0) (:error result 0)))
                            (empty? vs))
                     0 1)))))
