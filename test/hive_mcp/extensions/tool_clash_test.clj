(ns hive-mcp.extensions.tool-clash-test
  "TWO OWNERS, ONE MCP TOOL NAME (card 20261214155609-09657dc4, friction
   20261214121319-2d502239).

   A live reload of hive-agent registered its own `transcript` tool over
   hive-mcp's consolidated one, with no log line naming either owner, and
   `multi tool=transcript command=report` then answered unknown-command. The
   tool slot is now owner-aware: a name has ONE owner unless both owners are
   consolidated command tools, in which case their commands MERGE. Every
   clash logs both owners."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.extensions.tool-clash :as tc]
            [hive-mcp.test.stub.log-capture :refer [with-captured-logs]]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- isolate [f]
  (ext/clear-all-tools!)
  (try (f) (finally (ext/clear-all-tools!))))

(use-fixtures :each isolate)

(defn- plain
  "A tool-def that is NOT a command router."
  [nm & {:keys [description]}]
  {:name nm :description (or description (str nm " tool"))
   :inputSchema {:type "object" :properties {"arg" {:type "string"}}}
   :handler (fn [_] :plain)})

(defn- command-tool
  "A consolidated COMMAND tool: a `command` property with an enum."
  [nm cmds h]
  {:name nm :description (str nm " commands " (vec cmds))
   :consolidated true
   :inputSchema {:type "object"
                 :properties {"command" {:type "string" :enum (vec cmds)}
                              "limit" {:type "integer"}}
                 :required ["command"]}
   :handler h})

(defn- by-name [nm]
  (first (filter #(= nm (:name %)) (ext/get-registered-tools))))

(defn- with-core-owner
  "Run BODY with the `multi` core-owner port answering OWNER for every name."
  [owner f]
  (binding [ext/*core-owner-fn* (constantly owner)] (f)))

;; =============================================================================
;; Pure policy
;; =============================================================================

(deftest command-router-recognises-only-an-enum-command
  (is (tc/command-router? (command-tool "t" ["a" "b"] identity)))
  (is (not (tc/command-router? (plain "t"))))
  (testing "a free-string command (basic-tools' `clojure`) is not a command tool"
    (is (not (tc/command-router?
              {:name "clojure" :description "d"
               :inputSchema {:type "object" :properties {"command" {:type "string"}}}
               :handler identity})))))

(deftest admit-keeps-the-first-owner-and-names-both
  (let [c {:owner :a :def (assoc (plain "n") :description "first")}
        r (tc/admit [c] :b (assoc (plain "n") :description "second"))]
    (is (= :conflict (:outcome r)))
    (is (= [c] (:claims r)) "the first owner's claim stands verbatim")
    (is (= "first" (:description (:def (first (:claims r))))))
    (is (= {:tool "n" :kept-owner :a :rejected-owner :b :resolution :kept-first}
           (:clash r)))))

(deftest admit-replaces-the-same-owners-own-claim
  (let [r (tc/admit [{:owner :a :def (plain "n")}] :a (assoc (plain "n") :description "v2"))]
    (is (= :replaced (:outcome r)))
    (is (nil? (:clash r)) "a reload of the same owner is not a clash")
    (is (= "v2" (:description (:def (first (:claims r))))))))

(deftest admit-refuses-the-name-a-core-tool-holds
  (let [r (tc/admit [] "hive.agent" (command-tool "transcript" ["get"] identity)
                    {:core-owner :multi/core})]
    (is (= :conflict (:outcome r)))
    (is (empty? (:claims r)) "nothing is installed")
    (is (= {:tool "transcript" :kept-owner :multi/core :rejected-owner "hive.agent"
            :resolution :core-kept}
           (:clash r)))))

(deftest admit-merges-two-command-tools
  (let [a (command-tool "transcript" ["report" "find"] (fn [_] :core))
        b (command-tool "transcript" ["get" "list"] (fn [_] :agent))
        r (tc/admit [{:owner :core :def a}] "hive.agent" b)]
    (is (= :merged (:outcome r)))
    (is (= [{:tool "transcript" :kept-owner :core :rejected-owner "hive.agent"
             :resolution :merged-commands}]
           [(:clash r)]))
    (is (= 2 (count (:claims r))))
    (let [d (tc/effective-def (:claims r))]
      (is (= #{"report" "find" "get" "list"}
             (tc/command-enum d)))
      (is (= :core ((:handler d) {:command "report"})))
      (is (= :agent ((:handler d) {:command "get"}))))))

(deftest merge-lets-the-first-owner-keep-a-shared-command
  (let [d (tc/merge-command-tools (command-tool "t" ["help" "a"] (fn [_] :first))
                                  (command-tool "t" ["help" "b"] (fn [_] :second)))]
    (is (= :first ((:handler d) {:command "help"})))
    (is (= :second ((:handler d) {:command "b"})))))

(deftest host-may-take-a-name-and-an-addon-may-not-take-the-hosts
  (let [r (tc/admit [{:owner "hive.agent" :def (plain "n")}] tc/host-owner (plain "n"))]
    (is (= :replaced (:outcome r)))
    (is (= :host-override (get-in r [:clash :resolution])))
    (is (= [tc/host-owner] (map :owner (:claims r)))))
  (let [r (tc/admit [{:owner tc/host-owner :def (plain "n")}] "hive.agent" (plain "n"))]
    (is (= :conflict (:outcome r)))
    (is (= [tc/host-owner] (map :owner (:claims r))))))

(deftest withdraw-removes-only-one-owner
  (let [claims [{:owner :a :def (plain "n")} {:owner :b :def (plain "n")}]]
    (is (= [:b] (map :owner (tc/withdraw claims :a))))
    (is (empty? (tc/withdraw claims nil)) "a name-only deregister withdraws every claim")))

;; =============================================================================
;; The slot
;; =============================================================================

(deftest a-second-owner-never-displaces-the-first
  (with-captured-logs logs
    (ext/register-tool! "hive.mcp" (assoc (plain "solo") :description "first"))
    (ext/register-tool! "hive.agent" (assoc (plain "solo") :description "second"))
    (testing "one entry, the first owner's"
      (is (= ["hive.mcp"] (ext/tool-owners "solo")))
      (is (= "first" (:description (by-name "solo")))))
    (testing "the clash is logged naming BOTH owners"
      (is (some (fn [e]
                  (let [d (second (:vargs e))]
                    (and (= :warn (:level e))
                         (= "solo" (:tool d))
                         (= "hive.mcp" (:kept-owner d))
                         (= "hive.agent" (:rejected-owner d)))))
                @logs)))))

(deftest a-reload-of-the-same-owner-replaces
  (ext/register-tool! "hive.agent" (assoc (plain "reload") :description "v1"))
  (ext/register-tool! "hive.agent" (assoc (plain "reload") :description "v2"))
  (is (= ["hive.agent"] (ext/tool-owners "reload")))
  (is (= "v2" (:description (by-name "reload")))))

(deftest a-core-owned-name-is-refused-and-logged
  (with-captured-logs logs
    (with-core-owner :multi/core
      (fn []
        (ext/register-tool! "hive.agent"
                            (command-tool "transcript" ["get" "list" "stats" "runs" "run" "search"] identity))))
    (is (empty? (ext/tool-claims "transcript")) "the addon's tool is not installed")
    (is (nil? (by-name "transcript")))
    (is (some (fn [e]
                (let [d (second (:vargs e))]
                  (and (= "transcript" (:tool d))
                       (= :multi/core (:kept-owner d))
                       (= "hive.agent" (:rejected-owner d)))))
              @logs))))

(deftest two-command-tools-merge-in-the-slot
  (with-core-owner nil
    (fn []
      (ext/register-tool! "hive.mcp" (command-tool "transcript" ["report" "find" "digest"] (fn [_] :core)))
      (ext/register-tool! "hive.agent" (command-tool "transcript" ["get" "list" "search" "stats"] (fn [_] :agent)))))
  (let [t (by-name "transcript")]
    (is (= ["hive.mcp" "hive.agent"] (ext/tool-owners "transcript")))
    (is (= #{"report" "find" "digest" "get" "list" "search" "stats"}
           (set (get-in t [:inputSchema :properties "command" :enum]))))
    (testing "each command routes to the owner whose enum lists it"
      (is (= :core ((:handler t) {:command "report"})))
      (is (= :agent ((:handler t) {:command "get"}))))))

(deftest withdrawing-one-owner-leaves-the-partner
  (with-core-owner nil
    (fn []
      (ext/register-tool! "hive.mcp" (command-tool "transcript" ["report"] (fn [_] :core)))
      (ext/register-tool! "hive.agent" (command-tool "transcript" ["get"] (fn [_] :agent)))))
  (ext/deregister-tool! "hive.agent" "transcript")
  (testing "the core half survives its partner's teardown, and only its own commands remain"
    (is (= ["hive.mcp"] (ext/tool-owners "transcript")))
    (is (= ["report"] (get-in (by-name "transcript") [:inputSchema :properties "command" :enum])))
    (is (= :core ((:handler (by-name "transcript")) {:command "report"}))))
  (ext/deregister-tool! "hive.mcp" "transcript")
  (is (nil? (by-name "transcript")) "a name left with no claim disappears"))

(deftest the-host-may-replace-an-addons-tool
  (ext/register-tool! "hive.agent" (assoc (plain "hosted") :description "addon"))
  (ext/register-tool! (assoc (plain "hosted") :description "host"))
  (is (= [tc/host-owner] (ext/tool-owners "hosted")))
  (is (= "host" (:description (by-name "hosted")))))
