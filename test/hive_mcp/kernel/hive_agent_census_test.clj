(ns hive-mcp.kernel.hive-agent-census-test
  "hive-agent census gate (HAD-0). Every form under src/ is read with the
   reader and every mention of hive-agent is counted per file in two tiers
   (see hive-mcp.kernel.census/mention-tier):

     :code   a hive-agent.* symbol or namespace string, a keyword whose name
             starts with hive-agent, the string literal \"hive-agent\"
     :prose  docstrings, other strings that mention it, (comment ...) forms

   resources/hive-mcp/kernel.edn holds the dated, shrink-only waivers:
   :hive-agent/waivers (code tier) and :hive-agent/prose-waivers, each
   {file count}. A file missing from a map, or a count above its waiver,
   fails. A waiver above the live count fails too: lower it or delete the
   row. No waiver may exceed the frozen 2026-12-06 baseline golden. The
   plan's last step asserts :hive-agent/waivers is empty."
  (:require [clojure.pprint :as pp]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.kernel.census :as census]
            [hive-test.golden :as golden]))
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private needle "hive-agent")

(def ^:private src-root "src")

(def ^:private baseline-golden
  "Frozen baseline: the waiver maps as first recorded. Never regenerated."
  "test/golden/hive-mcp/kernel/hive-agent-census-baseline.edn")

(defn- live-census [] (census/reference-census needle src-root))

(defn- fmt-rows [rows]
  (str/join "\n" (map (fn [{:keys [file count waived]}]
                        (str "  " file " " count " (waived " waived ")"))
                      rows)))

(defn- as-edn [m] (with-out-str (pp/pprint (into (sorted-map) m))))

(deftest census-reads-every-source-file
  (testing "a file the reader cannot read fails the gate instead of being skipped"
    (is (seq (census/source-files src-root)))
    (doseq [f (census/source-files src-root)]
      (is (vector? (census/read-forms f)) (str "unreadable: " f))))
  (testing "the census is not vacuous"
    (is (< 40 (count (live-census))))))

(deftest the-tiers-classify-what-the-card-names
  (let [refs #(census/form-references needle %)]
    (is (= {:code 1 :prose 0} (refs '(require 'hive-agent.loop.core))))
    (is (= {:code 1 :prose 0} (refs '(hive-agent.llm.router/route x))))
    (is (= {:code 1 :prose 0} (refs '(requiring-resolve "hive-agent.loop/run"))))
    (is (= {:code 1 :prose 0} (refs '{:hive-agent-swarm true})))
    (is (= {:code 1 :prose 0} (refs '(def addon "hive-agent"))))
    (is (= {:code 0 :prose 1} (refs '(defn f "Needs hive-agent." [] 1))))
    (is (= {:code 0 :prose 1} (refs '(throw (ex-info "hive-agent is not loaded" {})))))
    (is (= {:code 0 :prose 1} (refs '(comment (hive-agent.core/run)))))
    (is (= {:code 0 :prose 0} (refs '(defn agent-hive [] :agent))))))

(defn- check-tier [waivers-key tier]
  (let [waivers (get (census/load-allowlist) waivers-key)
        counts (census/tier-counts (live-census) tier)]
    (is (map? waivers) (str waivers-key " must be recorded in kernel.edn"))
    (testing "no file outside the map mentions hive-agent, and no count grows"
      (let [bad (census/ratchet-violations waivers counts)]
        (is (empty? bad)
            (str "hive-agent " (name tier) " mentions above their " waivers-key " row:\n"
                 (fmt-rows bad) "\nlive " (name tier) "-tier counts:\n" (as-edn counts)))))
    (testing "waivers only shrink: a waiver above its live count is lowered"
      (let [loose (census/loose-waivers waivers counts)]
        (is (empty? loose)
            (str "lower or delete these " waivers-key " rows:\n" (fmt-rows loose)))))))

(deftest no-new-hive-agent-reference-in-code
  (check-tier :hive-agent/waivers :code))

(deftest no-new-hive-agent-mention-in-prose
  (check-tier :hive-agent/prose-waivers :prose))

(deftest waivers-are-dated
  (is (re-matches #"\d{4}-\d{2}-\d{2}"
                  (str (:hive-agent/waivers-since (census/load-allowlist))))
      ":hive-agent/waivers-since names the baseline date"))

(deftest waivers-never-exceed-the-baseline-golden
  (let [al (census/load-allowlist)
        baseline (golden/read-golden
                  (golden/anchor 'hive-mcp.kernel.hive-agent-census-test baseline-golden))]
    (is (map? baseline) (str "baseline golden missing: " baseline-golden))
    (is (= (:since baseline) (:hive-agent/waivers-since al)))
    (doseq [[tier k] [[:code :hive-agent/waivers] [:prose :hive-agent/prose-waivers]]]
      (let [raised (census/ratchet-violations (get baseline tier {}) (get al k {}))]
        (is (empty? raised)
            (str k " raised above the " (:since baseline) " baseline:\n" (fmt-rows raised)))))))
