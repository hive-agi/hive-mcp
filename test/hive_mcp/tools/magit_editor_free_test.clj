(ns hive-mcp.tools.magit-editor-free-test
  "The git tool is editor-free: Emacs is a vessel, never a requirement.

   Every core verb (status, stage, commit, push, branches, log, diff, pull,
   fetch) runs on the plain-git backend through the :git-editor chain with no
   Emacs daemon, and an Emacs that is not there is never waited on: the
   editor adapter answers :unavailable from a socket stat, never by spawning
   emacsclient. With an Emacs daemon answering, Magit stays an optional
   enhancement. `git local stage|commit|push` and the magit verbs share one
   guard path (hive-git.commit-verbs), so a refusal is the same on both.

   The editor is stubbed: either a recording :vessel capability that would
   count an emacsclient spawn, or *emacs-daemon-up?* bound false/true."
  (:require [clojure.data.json :as json]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.tools.magit :as magit]
            [hive-mcp.tools.consolidated.git :as git-tool]
            [hive-mcp.tools.consolidated.magit :as consolidated-magit]
            [hive-mcp.transport.registry :as reg]
            [hive-spi.editor.services :as svc]))
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private shipped
  "The shipped :git-editor chain: plain git first, the editor an enhancement."
  {:defaults {:retry {:attempts 1 :backoff-ms [0]} :probe-interval-ms 0}
   :git-editor {:chain [:hive-git :emacs]}})

(use-fixtures :each
  (fn [t]
    (let [prior (get (svc/registered) :vessel)
          sink  (reg/set-switch-sink! (fn [_]))]
      (svc/unregister-services! :vessel)
      (reg/clear!)
      (reg/rebind! shipped)
      (try (t)
           (finally
             (reg/clear!)
             (reg/set-switch-sink! sink)
             ;; Always drop the stub a test registered, even when no vessel
             ;; was there before: a leaked stub :vessel answers every later
             ;; test's editor dispatch (e.g. the :repl chain's :emacs-cider).
             (svc/unregister-services! :vessel)
             (when (seq prior) (svc/register-services! :vessel prior)))))))

(defn- temp-repo [& files]
  (let [dir (str (java.nio.file.Files/createTempDirectory
                  "magit-editor-free" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (doseq [args [["init" "-q"] ["config" "user.name" "test"]
                  ["config" "user.email" "test@example.invalid"]
                  ["config" "commit.gpgsign" "false"]]]
      (apply sh/sh "git" (concat args [:dir dir])))
    (doseq [f (or (seq files) ["a.txt"])] (spit (str dir "/" f) "a\n"))
    dir))

(defn- git-out [dir & args]
  (str/trim (:out (apply sh/sh "git" (concat args [:dir dir])))))

(def ^:private counted-vessel
  "A vessel that answers as the editor would and counts every emacsclient
   hand-off it received. Zero calls proves the editor was never asked."
  (fn [calls]
    {:dispatch (fn [op t]
                 (swap! calls inc)
                 {:success true :timed-out false :result "{}"})}))

(deftest every-core-verb-works-with-no-emacs-daemon
  (let [calls (atom 0)
        dir   (temp-repo "a.txt" "b.txt")]
    (svc/register-services! :vessel (counted-vessel calls))
    (binding [magit/*emacs-daemon-up?* (constantly false)]
      (testing "status"
        (let [r (magit/handle-magit-status {:directory dir})
              body (json/read-str (:text r) :key-fn keyword)]
          (is (nil? (:isError r)) (:text r))
          (is (= "git-cli" (:backend body)))
          (is (= ["a.txt" "b.txt"] (:untracked body)))))
      (testing "stage"
        (let [r (magit/handle-magit-stage {:directory dir :files ["a.txt"]})]
          (is (nil? (:isError r)) (:text r))
          (is (= "a.txt" (git-out dir "diff" "--cached" "--name-only")))))
      (testing "commit"
        (let [r (magit/handle-magit-commit {:directory dir :message "first" :files ["a.txt"]})]
          (is (nil? (:isError r)) (:text r))
          (is (= "first" (git-out dir "log" "-1" "--format=%s")))))
      (testing "branches and log"
        (is (nil? (:isError (magit/handle-magit-branches {:directory dir}))))
        (is (= "first" (:subject (first (json/read-str
                                         (:text (magit/handle-magit-log {:directory dir :count 1}))
                                         :key-fn keyword))))))
      (testing "diff"
        (spit (str dir "/a.txt") "changed\n")
        (let [r (magit/handle-magit-diff {:directory dir :target "all"})]
          (is (nil? (:isError r)) (:text r))
          (is (str/includes? (:text r) "changed"))))
      (testing "pull and fetch run on plain git and never the editor"
        (magit/handle-magit-fetch {:directory dir :remote "  "})
        (magit/handle-magit-pull {:directory dir})))
    (is (zero? @calls) "not one emacsclient hand-off with no Emacs daemon")))

(deftest an-absent-editor-is-never-waited-on
  (let [dir (temp-repo)
        calls (atom 0)
        slow-vessel (fn [_ _] (swap! calls inc) (Thread/sleep 5000)
                      {:success true :result "{}" :timed-out false})]
    (svc/register-services! :vessel {:dispatch slow-vessel})
    (binding [magit/*emacs-daemon-up?* (constantly false)]
      (let [t0 (System/currentTimeMillis)
            r  (magit/handle-magit-status {:directory dir})]
        (is (nil? (:isError r)) (:text r))
        (is (< (- (System/currentTimeMillis) t0) 2000)
            "an absent daemon costs a stat, not an emacsclient budget")
        (is (zero? @calls) "the editor vessel was never invoked")))
    (testing "the editor adapter itself answers :unavailable, not a hang"
      (binding [magit/*emacs-daemon-up?* (constantly false)]
        (let [r (#'magit/emacs-adapter-call
                 {:op {:op :magit/status :directory dir} :timeout-ms 5000})]
          (is (= :unavailable (:error/kind r)) (pr-str r)))))))

(deftest the-daemon-check-is-a-stat-not-an-emacsclient-call
  (let [p (#'magit/emacs-socket-path)]
    (is (or (nil? p) (str/includes? p "/emacs/") (str/includes? p "/emacs"))
        "the socket path is the one emacsclient would connect to")
    (testing "it answers a boolean from filesystem state alone"
      (is (boolean? (#'magit/emacs-daemon-present?))))))

(deftest with-an-answering-editor-magit-is-used-as-an-enhancement
  (let [dir (temp-repo)
        calls (atom 0)]
    (svc/register-services!
     :vessel {:dispatch (fn [op _]
                          (swap! calls inc)
                          (when (= :magit/status (:op op))
                            {:success true :timed-out false
                             :result (json/write-str {:branch "from-editor"})}))})
    (binding [magit/*emacs-daemon-up?* (constantly true)]
      (reg/rebind! {:defaults (:defaults shipped) :git-editor {:chain [:emacs]}})
      (let [r (magit/handle-magit-status {:directory dir})]
        (is (nil? (:isError r)) (:text r))
        (is (str/includes? (:text r) "from-editor")))
      (is (pos? @calls) "the editor was asked when the daemon answered"))))

(deftest guard-refusals-are-identical-across-the-magit-verbs
  ;; The write verbs route through hive-git.commit-verbs when that addon is on
  ;; the classpath. Stubbing the resolved guard verbs proves the wiring: the
  ;; magit verbs pass the same params and map hive-git's refusals to the same
  ;; :magit/* categories as `git local`.
  (let [dir (temp-repo)
        seen (atom nil)
        guard (fn [category]
                (fn [params]
                  (reset! seen params)
                  {:error category :message (str category " - refused by hive-git")
                   :error/kind :addressing}))]
    (binding [magit/*repo-port* nil]
      (with-redefs [magit/hive-git-guards
                    (constantly {:stage (guard :git/path-not-found)
                                 :commit (guard :git/ai-attribution)
                                 :push (guard :git/detached-head)})]
        (testing "stage routes through the guard path with backend git-cli"
          (let [r (magit/handle-magit-stage {:directory dir :files ["a.txt"]})]
            (is (true? (:isError r)))
            (is (str/includes? (:text r) ":magit/path-not-found") (:text r))
            (is (= "git-cli" (:backend @seen)))
            (is (= ["a.txt"] (:files @seen)))))
        (testing "commit's AI-attribution refusal is a :magit/commit-failed error"
          (let [r (magit/handle-magit-commit {:directory dir :message "m" :all true})]
            (is (true? (:isError r)))
            (is (str/includes? (:text r) ":magit/commit-failed") (:text r))
            (is (true? (:all @seen)))))
        (testing "push refusal is :magit/push-failed"
          (let [r (magit/handle-magit-push {:directory dir})]
            (is (true? (:isError r)))
            (is (str/includes? (:text r) ":magit/push-failed") (:text r))))))))

(deftest a-broken-guard-refuses-and-never-runs-the-plain-git-twin
  ;; Regression (review of #869): a guard that THROWS used to make guard-op
  ;; answer nil, and cli-op then ran the UNGUARDED plain-git twin, so an
  ;; AI-attributed commit landed. A present but broken guard must refuse,
  ;; naming the failure; only an ABSENT hive-git falls through to the twin.
  (let [dir      (temp-repo)
        twin     (atom [])
        counted  (into {} (map (fn [[op f]]
                                 [op (fn [m t] (swap! twin conj op) (f m t))]))
                       @#'magit/cli-op-table)
        head     (fn [] (git-out dir "rev-parse" "--verify" "-q" "HEAD"))
        boom     (fn [_] (throw (ex-info "guard exploded" {})))
        verbs    {:stage boom :commit boom :push boom}
        attributed "fix thing\n\nCo-Authored-By: Claude <noreply@anthropic.com>"]
    (binding [magit/*repo-port* nil
              magit/*emacs-daemon-up?* (constantly false)]
      (with-redefs [magit/cli-op-table counted]
        (testing "a throwing guard refuses every write verb with :magit/guard-failed"
          (with-redefs [magit/hive-git-guards (constantly verbs)]
            (let [st (magit/handle-magit-stage {:directory dir :files ["a.txt"]})
                  cm (magit/handle-magit-commit {:directory dir :message attributed :all true})
                  pu (magit/handle-magit-push {:directory dir})]
              (doseq [[label r] [["stage" st] ["commit" cm] ["push" pu]]]
                (is (true? (:isError r)) (str label ": " (:text r)))
                (is (str/includes? (:text r) ":magit/guard-failed") (str label ": " (:text r)))
                (is (str/includes? (:text r) "guard exploded")
                    (str label " names the guard failure: " (:text r)))))
            (is (= "" (head)) "nothing was committed")
            (is (= "" (git-out dir "diff" "--cached" "--name-only")) "nothing was staged")))
        (testing "a guard answering no Result refuses too"
          (with-redefs [magit/hive-git-guards (constantly {:stage (constantly nil)
                                                           :commit (constantly :weird)
                                                           :push (constantly nil)})]
            (let [r (magit/handle-magit-commit {:directory dir :message attributed :all true})]
              (is (str/includes? (:text r) ":magit/guard-failed") (:text r)))
            (is (= "" (head)))))
        (testing "a hive-git that is present but did not load refuses"
          (with-redefs [magit/hive-git-guards (constantly {:broken "CompilerException: boom"})]
            (let [r (magit/handle-magit-commit {:directory dir :message attributed :all true})]
              (is (str/includes? (:text r) ":magit/guard-failed") (:text r))
              (is (str/includes? (:text r) "CompilerException: boom") (:text r)))
            (is (= "" (head)))))
        (is (not-any? #{:magit/stage :magit/commit :magit/push} @twin)
            (str "the unguarded plain-git twin was never called: " (pr-str @twin)))
        (testing "an ABSENT hive-git still serves the verbs on the plain-git twin"
          (reset! twin [])
          (with-redefs [magit/hive-git-guards (constantly nil)]
            (let [r (magit/handle-magit-commit {:directory dir :message "plain" :files ["a.txt"]})]
              (is (nil? (:isError r)) (:text r))
              (is (= "plain" (git-out dir "log" "-1" "--format=%s")))
              (is (some #{:magit/commit} @twin)))))))))

(deftest the-git-tool-description-says-it-needs-no-editor
  (doseq [[label {:keys [description]}] [["git" git-tool/tool-def]
                                          ["magit" consolidated-magit/tool-def]]]
    (testing label
      (is (str/includes? description "without an editor"))
      (is (str/includes? description "never waits on Emacs"))
      (is (not (str/includes? description "via Magit"))))))

(deftest an-invalid-op-is-refused-without-an-editor-and-without-degrading
  (let [calls (atom 0)]
    (svc/register-services! :vessel (counted-vessel calls))
    (binding [magit/*emacs-daemon-up?* (constantly true)]
      (let [r (reg/call! :git-editor {:op {:op :magit/nope :directory "/x"} :timeout-ms nil})]
        (is (= :magit/invalid-op (:error r)) (pr-str r))
        (is (= :addressing (:error/kind r)))
        (is (zero? @calls) "the editor was not asked to run a malformed op")
        (is (not= :degraded (get-in (reg/status) [:ports :git-editor :adapters :hive-git :status])))))))
