;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-mcp.extensions.soft
  "Late binding for the host namespaces a swarm adapter delegates to.

   The adapters sit in the kernel (segment `swarm` in
   resources/hive-mcp/kernel.edn), while several host functions they wrap
   live in namespaces the census marks for extraction (hive-memory,
   hive-workflows, hive-observability, hive-agent). A static require from an
   adapter to one of those is a kernel -> extract edge, and it breaks the
   adapter the day the namespace leaves. So an adapter names such a function
   by symbol and resolves it on each call:

   - the namespace loads     -> the host function runs, and whatever it
                                returns or throws reaches the caller unchanged;
   - the namespace is absent -> the adapter answers what the port's own Noop
                                answers, so a kernel-only build degrades the
                                same way a process with no adapter does.

   Kernel namespaces (events.core, hooks.core, agent.context, ...) stay
   ordinary static requires."
  (:require [malli.core :as m]))

(def ^:dynamic *resolve*
  "How a host symbol becomes something callable. `requiring-resolve` in a
   running host. A test binds it to see an adapter on a classpath the host
   namespace has already left (answer nil), or to stand a stub in for the
   host function, without redefining any host var."
  requiring-resolve)

(defn resolve-soft
  "The var (or fn) SYM names when its namespace loads, else nil."
  [sym]
  (try (*resolve* sym) (catch Throwable _ nil)))

(m/=> resolve-soft [:=> [:cat :symbol] [:maybe ifn?]])

(def ^:private miss-retry-ms
  "How long `resolve-cached` remembers a miss before it tries the symbol again."
  10000)

(defonce ^:private cache (atom {}))

(defn resolve-cached
  "As `resolve-soft`, remembered per symbol and resolver. A hit is kept: the
   var follows reloads of its namespace. A miss is tried again only after
   `miss-retry-ms`, so a namespace that loads later is still found. For a
   per-request path, where an absent namespace would otherwise cost a failed
   load on every call."
  [sym]
  (let [k   [*resolve* sym]
        now (System/currentTimeMillis)
        {:keys [hit retry-at]} (get @cache k)]
    (if (or hit (and retry-at (< now (long retry-at))))
      hit
      (let [v (resolve-soft sym)]
        (swap! cache assoc k (if v {:hit v} {:retry-at (+ now miss-retry-ms)}))
        v))))

(m/=> resolve-cached [:=> [:cat :symbol] [:maybe ifn?]])

(defn host-or
  "Call the host function SYM with ARGS when its namespace loads; otherwise
   call FALLBACK with no arguments. Only the resolution is guarded: a throw
   from the host function propagates."
  [sym fallback & args]
  (if-let [f (resolve-soft sym)]
    (apply f args)
    (fallback)))

(m/=> host-or [:=> [:cat :symbol ifn? [:* :any]] :any])
