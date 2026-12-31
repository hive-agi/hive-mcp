(ns hive-mcp.tools.consolidated.hivemind-param-tags-test
  "Hivemind params that belong to one verb carry the `[verb]` tag. The tag is
   what `<verb> help` lists as the verb's own params, and what a compact or
   lean tool schema leaves out of the always-sent list."
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [hive-mcp.tools.consolidated.hivemind :as hivemind]
            [hive-mcp.tools.consolidated.swarm :as swarm]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private verb-params
  {"shout"   ["to" "broadcast" "broadcast_reason"]
   "ask"     ["question" "context" "expects" "options" "cc" "timeout_ms"]
   "status"  ["summary" "message_limit"]
   "respond" ["ask_id" "answer" "decision"]})

(defn- prop-description [param]
  (get-in hivemind/tool-def [:inputSchema :properties param :description]))

(deftest verb-only-params-carry-their-verb-tag
  (doseq [[verb params] verb-params
          param params]
    (is (str/starts-with? (str (prop-description param)) (str "[" verb "]"))
        (str param " is tagged [" verb "]"))))

(deftest verb-help-lists-the-tagged-params
  ;; hivemind is served as a swarm subdomain; swarm's help reads its props.
  (doseq [[verb params] verb-params]
    (let [text (str (:text ((:handler swarm/tool-def) {:command (str "hivemind " verb " help")})))]
      (doseq [param params]
        (is (str/includes? text (str param " "))
            (str verb " help lists " param))))))
