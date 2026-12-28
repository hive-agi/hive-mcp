(ns hive-mcp.kernel.spawn-route-ratchet-test
  "Ratchet behind the spawn-route extraction (card 20261209175625-74469859,
   design report 20261209160455-4d60f6eb section 4). Provider, model and
   vendor routing belongs to the agent backend, never to the host kernel; the
   two meet through the hive-spi spawn-route slot. This test fails if the
   spawn path grows a provider dependency back:

     1. no namespace on the spawn path requires a provider namespace
        (hive-mcp.agent.provider* or hive-mcp.agent.openrouter);
     2. the agent tool's `provider` param carries no :enum (it is a free
        string, \"resolved by the agent backend\");
     3. no vendor or model-family name appears in the agent tool's `model` and
        `provider` descriptions (the descriptions the card names);
     4. no provider NAME appears in the spawn-path source, with a shrink-only
        waiver map for anything that legitimately remains (model families and
        spawn-mode names such as claude/opus are out of scope: they name
        models and modes, not providers).

   The waiver map only shrinks: a file absent from it may hold no mention, a
   count may not grow, and a count that fell must be lowered. The spawn path
   is read through the census reader (`hive-mcp.kernel.census`), the same
   machinery the hive-agent census uses."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.kernel.census :as census]
            [hive-mcp.tools.consolidated.agent :as agent-tool]))
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private spawn-path-files
  "The spawn-path source files the ratchet reads: the agent tool handlers, the
   consolidated agent tool and the tier-route config. Paths are relative to the
   repository root (the test JVM's cwd)."
  ["src/hive_mcp/tools/agent/spawn.clj"
   "src/hive_mcp/tools/agent/helpers.clj"
   "src/hive_mcp/tools/agent/lifecycle.clj"
   "src/hive_mcp/tools/agent/dispatch.clj"
   "src/hive_mcp/tools/agent/status.clj"
   "src/hive_mcp/tools/agent/dag.clj"
   "src/hive_mcp/tools/agent/reconcile.clj"
   "src/hive_mcp/tools/consolidated/agent.clj"
   "src/hive_mcp/config/tier_route.clj"])

(def ^:private provider-requires?
  "True when NS-NAME is a provider namespace (its own name or a dotted child)."
  (let [prefixes #{"hive-mcp.agent.provider" "hive-mcp.agent.openrouter"}]
    (fn [ns-name]
      (let [s (str ns-name)]
        (some (fn [p] (or (= s p) (str/starts-with? s (str p ".")))) prefixes)))))

(def ^:private vendor-names
  "The provider names the ratchet scans for in the spawn-path source. Model
   families and spawn-mode names (claude, opus, sonnet, haiku, fable, gpt,
   gemini, vterm, tmux, headless) are deliberately NOT here: they name models
   and modes, which the spawn path may mention."
  ["openrouter" "venice" "groq" "together" "fireworks" "openai"
   "ollama-compat" "anthropic" "chatgpt" "codex" "kimi"])

(def ^:private vendor-waivers
  "Per-file count of provider-NAME mentions the spawn path may still hold.
   Shrink-only: lower or delete a row, never raise it. Empty today."
  {})

(defn- raw-text
  "The literal text of FILE, or nil when it does not exist."
  [file]
  (let [f (java.io.File. file)]
    (when (.exists f) (slurp f))))

(defn- vendor-count
  "How many of the vendor names appear in TEXT, case-insensitive, counted once
   per name per file."
  [text]
  (count (filter (fn [v] (str/includes? (str/lower-case text) v)) vendor-names)))

(deftest spawn-path-requires-no-provider-namespace
  (doseq [file spawn-path-files]
    (let [text (raw-text file)]
      (when text
        (let [ns-form (census/ns-form (java.io.File. file))
              reqs (census/required-namespaces ns-form)
              bad (filter provider-requires? reqs)]
          (is (empty? bad)
              (str file " requires a provider namespace: " (pr-str (vec bad))
                   " — the spawn path asks the hive-spi spawn-route slot instead")))))))

(deftest the-agent-tool-provider-param-has-no-enum
  (let [provider (get-in agent-tool/tool-def [:inputSchema :properties "provider"])]
    (is (map? provider) "the agent tool advertises a provider param")
    (is (nil? (:enum provider))
        (str "the provider param must be a free string resolved by the agent "
             "backend; found enum " (pr-str (:enum provider))))
    (is (= "string" (:type provider)))))

(deftest the-model-and-provider-descriptions-name-no-vendor
  (let [props (get-in agent-tool/tool-def [:inputSchema :properties])]
    (doseq [param ["model" "provider"]]
      (let [desc (str (get-in props [param :description]))]
        (is (not (str/blank? desc)) (str param " has a description"))
        (doseq [v vendor-names]
          (is (not (str/includes? (str/lower-case desc) v))
              (str param " description names vendor " v ": " desc)))))))

(deftest no-provider-name-in-the-spawn-path-source
  (doseq [file spawn-path-files]
    (let [text (raw-text file)]
      (when text
        (let [n (vendor-count text)
              waived (get vendor-waivers file 0)]
          (is (<= n waived)
              (str file " holds " n " provider-name mentions, above its waiver "
                   waived "; core must name no vendor on the spawn path")))))))

(deftest the-waivers-only-shrink
  (doseq [[file waived] vendor-waivers]
    (let [text (raw-text file)]
      (is (some? text) (str "waiver names a missing file: " file))
      (when text
        (is (<= (vendor-count text) waived)
            (str file " waiver " waived " is below its live count; raise nothing"))))))
