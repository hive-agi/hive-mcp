(ns hive-mcp.channel.piggyback-tap-blocks-test
  "RS2-I1c: contributed `:block/*` emitters on the headless lane.

   The tap (`piggyback-tap/drain-all!`, the drain of hive-agent's bridge and
   of `executor/execute-tool-calls`) renders the emitters through the SAME
   `blocks/render` and budget as the MCP middleware, keyed by the ling's own
   id, bounded in time, and never repeats a block the MCP lane delivered.
   Caller ids are unique per test, so no state leaks between them."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.agent.executor :as executor]
            [hive-mcp.agent.registry :as registry]
            [hive-mcp.channel.blocks :as blocks]
            [hive-mcp.channel.conversation-inbox :as inbox]
            [hive-mcp.channel.piggyback-tap :as tap]
            [hive-mcp.extensions.registry :as ext]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- isolate
  "Run f with no block emitter and no catchup drain but the ones it registers."
  [f]
  (let [prior (into {} (map (juxt identity ext/get-extension)) (blocks/emitter-keys))
        catchup (ext/get-extension :cu/piggyback-drain)]
    (run! ext/deregister! (keys prior))
    (ext/deregister! :cu/piggyback-drain)
    (try (f)
         (finally
           (run! ext/deregister! (blocks/emitter-keys))
           (doseq [[k v] prior] (ext/register! k v))
           (when catchup (ext/register! :cu/piggyback-drain catchup))))))

(use-fixtures :each isolate)

(defn- occurrences [^String s ^String sub]
  (count (re-seq (re-pattern (java.util.regex.Pattern/quote sub)) (or s ""))))

(defn- tell! [agent-id]
  (inbox/push! agent-id {:event-type :conversation/tell :from "coord" :message "hi"}))

(deftest a-no-emitter-or-a-nil-body-leaves-the-drain-byte-identical
  (testing "no emitter registered: the inbox text, and nil when nothing is pending"
    (tell! "i1c-a-1")
    (let [base (tap/drain-all! "i1c-a-1" "i1c-proj")]
      (tell! "i1c-a-2")
      (ext/register! :block/silent (constantly nil))
      (is (= (str/replace base "i1c-a-1" "i1c-a-2")
             (tap/drain-all! "i1c-a-2" "i1c-proj"))
          "an emitter answering nil changes no byte")
      (is (nil? (tap/drain-all! "i1c-a-3" nil)) "nothing pending stays nil")
      (ext/register! :block/blank (constantly "   "))
      (is (nil? (tap/drain-all! "i1c-a-4" nil nil)) "a blank body renders nothing"))))

(deftest b-a-block-reaches-a-headless-tool-answer-once-with-the-ling-id
  (let [seen (atom [])
        tool "i1c-echo"]
    (ext/register! :block/workspace (fn [{:keys [caller-id]}]
                                      (swap! seen conj caller-id)
                                      (str "{:ws \"card\" :for \"" caller-id "\"}")))
    (registry/register! [{:name tool :handler (fn [_] {:text "echoed"})}])
    (try
      (let [[msg] (executor/execute-tool-calls
                   "ling-i1c-b" [{:id "c1" :name tool :arguments {}}] [:auto-approve]
                   {:project-id "i1c-proj"})
            content (:content msg)]
        (is (str/starts-with? content "echoed"))
        (is (= 1 (occurrences content "---WORKSPACE---")) "under its tag, once")
        (is (= 1 (occurrences content "{:ws \"card\" :for \"ling-i1c-b\"}")))
        (is (= ["ling-i1c-b"] @seen) "the emitter got the ling's own id, not \"coordinator\""))
      (testing "the bridge's 2-arity drain (no ctx) also carries it"
        (is (= 1 (occurrences (tap/drain-all! "ling-i1c-b2" nil) "---WORKSPACE---")))
        (is (= "ling-i1c-b2" (last @seen))))
      (finally (swap! registry/registry dissoc tool)))))

(deftest c-the-blocks-stay-inside-the-lane-budget-and-cut-nothing-else
  (let [big (apply str (repeat 3900 "b"))]
    (ext/register! :block/aaa (constantly big))
    (ext/register! :block/bbb (constantly (str "second " big)))
    (tell! "ling-i1c-c")
    (let [first-out (tap/drain-all! "ling-i1c-c" nil)
          block-chars (fn [s] (reduce + (map count (re-seq #"(?s)---(?:AAA|BBB)---.*?---/(?:AAA|BBB)---" s))))]
      (testing "the other sections are not cut because of the blocks"
        (is (str/includes? first-out "---INBOX---"))
        (is (str/includes? first-out ":message \"hi\"")))
      (testing "the blocks spend at most blocks/max-response-chars, by render's strict rule"
        (is (= 1 (occurrences first-out "---AAA---")))
        (is (zero? (occurrences first-out "---BBB---")) "the second does not fit: deferred")
        (is (<= (block-chars first-out) blocks/max-response-chars)))
      (testing "the deferred block is retained for the ling's next answer, as on the MCP lane"
        (ext/deregister! :block/aaa)
        (ext/register! :block/bbb (constantly nil))
        (let [second-out (tap/drain-all! "ling-i1c-c" nil)]
          (is (= 1 (occurrences second-out "---BBB---")))
          (is (str/includes? second-out "second b")))))))

(deftest d-a-throwing-or-slow-emitter-neither-breaks-nor-stalls-the-answer
  (testing "a throwing emitter costs its own block only"
    (ext/register! :block/boom (fn [_] (throw (ex-info "down" {}))))
    (ext/register! :block/fine (constantly "fine body"))
    (let [out (tap/drain-all! "ling-i1c-d1" nil)]
      (is (= 1 (occurrences out "---FINE---")))
      (is (zero? (occurrences out "---BOOM---")))))
  (testing "a slow emitter: the answer waits at most lane-deadline-ms, the block comes next call"
    (run! ext/deregister! (blocks/emitter-keys))
    (let [gate (promise)]
      (ext/register! :block/slow (fn [_] @gate "slow body"))
      (tell! "ling-i1c-d2")
      (let [t0 (System/nanoTime)
            out (tap/drain-all! "ling-i1c-d2" nil)
            ms (quot (- (System/nanoTime) t0) 1000000)]
        (is (= 200 blocks/lane-deadline-ms) "the activation seam's bound")
        (is (< ms (+ blocks/lane-deadline-ms 800)) (str "answered in " ms " ms"))
        (is (str/includes? out "---INBOX---") "the rest of the answer is there")
        (is (zero? (occurrences out "---SLOW---")))
        (testing "no second render starts while one is in flight"
          (is (nil? (tap/drain-all! "ling-i1c-d2" nil))))
        (deliver gate :go)
        (Thread/sleep 300)
        (is (= 1 (occurrences (tap/drain-all! "ling-i1c-d2" nil) "---SLOW---"))
            "the late block is delivered on the ling's next call")))))

(deftest e-a-block-is-not-rendered-twice-across-the-two-lanes
  (let [calls (atom 0)]
    (ext/register! :block/workspace (fn [_] (swap! calls inc) "same body"))
    (testing "the MCP lane delivered it: the headless lane for the same caller skips it"
      (is (= [["WORKSPACE" "same body"]] (blocks/render {:caller-id "ling-i1c-e"} 6000)))
      (is (nil? (tap/drain-all! "ling-i1c-e" nil))))
    (testing "a new body after that is delivered on the headless lane"
      (ext/register! :block/workspace (fn [_] (swap! calls inc) "new body"))
      (is (= 1 (occurrences (tap/drain-all! "ling-i1c-e" nil) "---WORKSPACE---"))))
    (testing "another caller is not affected by the first caller's MCP delivery"
      (ext/register! :block/workspace (constantly "same body"))
      (is (= 1 (occurrences (tap/drain-all! "ling-i1c-e2" nil) "---WORKSPACE---"))))
    (testing "the headless lane's own repeat is the emitter's business, not suppressed"
      (is (= 1 (occurrences (tap/drain-all! "ling-i1c-e2" nil) "---WORKSPACE---"))))))
