(ns hive-mcp.crystal.wrap-scope-test
  "Whom a wrap may speak for: its caller and what descends from it, and another
   session only once that one has ended."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-mcp.channel.lineage :as lineage]
            [hive-mcp.crystal.wrap-scope :as wrap-scope]
            [hive-mcp.swarm.datascript :as ds]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private spawns
  [{:id "ling-a" :parent "coordinator:A" :at 0}
   {:id "ling-a2" :parent "ling-a" :at 0}
   {:id "ling-b" :parent "coordinator:B" :at 0}])

(defn- ask
  "The verdict on CALLER asking for ASKED, everybody running but the DEAD."
  [caller asked & {:keys [dead spawns same-session?]
                   :or   {dead #{} spawns spawns same-session? (constantly false)}}]
  (wrap-scope/verdict {:asked asked :caller caller :agents #{} :spawns spawns
                       :live? (complement dead) :same-session? same-session?}))

(defn- refuses
  "Whether VERDICT refuses, naming each of IDS."
  [verdict & ids]
  (and (nil? (:roots verdict))
       (every? #(str/includes? (:refused verdict) %) ids)))

(deftest a-caller-wraps-itself-and-what-descends-from-it
  (doseq [asked [nil "" "coordinator" "coordinator:A"]]
    (is (= {:roots ["coordinator:A"]} (ask "coordinator:A" asked)) (pr-str asked)))
  (doseq [asked ["ling-a" "ling-a2"]]
    (is (= {:roots [asked]} (ask "coordinator:A" asked))))
  (is (= {:roots ["label" "coordinator:A"]} (ask "coordinator:A" "label"))
      "a name no agent has is a label on the caller's own work"))

(deftest another-session-is-refused-until-it-has-ended
  (is (refuses (ask "coordinator:A" "coordinator:B") "coordinator:A" "coordinator:B"))
  (is (refuses (ask "coordinator:A" "ling-b") "coordinator:A" "ling-b"))
  (is (refuses (ask "ling-a" "coordinator:A") "ling-a" "coordinator:A") "nor does a ling wrap what is above it")
  (testing "a ling that ended is still its running session's to wrap"
    (is (refuses (ask "coordinator:A" "ling-b" :dead #{"ling-b"}) "coordinator:A" "ling-b" "coordinator:B")))
  (testing "nobody is left who would"
    (is (= {:roots ["ling-b"]} (ask "coordinator:A" "ling-b" :dead #{"ling-b" "coordinator:B"})))
    (is (= {:roots ["coordinator:B"]} (ask "coordinator:A" "coordinator:B" :dead #{"coordinator:B"})))))

(deftest the-role-every-coordinator-shares-keeps-nobody-from-being-closed
  (let [below-role [{:id "ling-c" :parent "coordinator" :at 0}
                    {:id "ling-c2" :parent "ling-c" :at 0}]
        ask        (fn [asked & dead] (ask "coordinator:A" asked :spawns below-role :dead (set dead)))]
    (is (= {:roots ["ling-c"]} (ask "ling-c" "ling-c")))
    (is (= {:roots ["ling-c2"]} (ask "ling-c2" "ling-c" "ling-c2")))
    (testing "a ling that runs, itself or above, still does"
      (is (refuses (ask "ling-c") "coordinator:A" "ling-c"))
      (is (refuses (ask "ling-c2" "ling-c2") "coordinator:A" "ling-c2" "ling-c,"))))
  (testing "the server registers a row under the role, which never ends"
    (with-redefs [lineage/spawn-journal (atom [])
                  ds/get-all-slaves     (constantly
                                         [{:slave/id "coordinator" :slave/status :idle}
                                          {:slave/id "ended" :slave/parent "coordinator" :slave/status :terminated}
                                          {:slave/id "below" :slave/parent "ended" :slave/status :terminated}
                                          {:slave/id "runs" :slave/parent "coordinator" :slave/status :working}])]
      (is (= ["ended"] (:roots (wrap-scope/caller-scope "ended" "coordinator:A"))))
      (is (= ["below"] (:roots (wrap-scope/caller-scope "below" "coordinator:A"))))
      (is (refuses (wrap-scope/caller-scope "runs" "coordinator:A") "coordinator:A" "runs")))))

(deftest one-session-under-two-names-is-itself
  (testing "a session that moved to another process"
    (is (= {:roots ["coordinator:A0" "coordinator:A"]}
           (ask "coordinator:A" "coordinator:A0" :same-session? #(= #{%1 %2} #{"coordinator:A" "coordinator:A0"})))))
  (testing "a process of a ling"
    (is (= {:roots ["ling-a:77" "ling-a"]} (ask "ling-a:77" nil)))
    (is (= {:roots ["ling-a" "ling-a:77"]} (ask "ling-a:77" "ling-a")))
    (is (= {:roots ["ling-a2"]} (ask "ling-a:77" "ling-a2")))
    (is (refuses (ask "ling-a:77" "coordinator:A") "ling-a:77" "coordinator:A")))
  (testing "a process of the ling that had the name before is not the present one"
    (let [reused [{:id "x" :parent "coordinator:A" :at 10}
                  {:id "x:77" :parent "x" :at 20}
                  {:id "x" :parent "coordinator:B" :at 30}]]
      (is (= {:roots ["x:77"]} (ask "x:77" nil :spawns reused)))
      (is (refuses (ask "x:77" "x" :spawns reused) "x:77")))))

(deftest a-caller-without-an-id-is-taken-at-its-word
  (doseq [caller [nil "" "coordinator"]]
    (is (= {:roots ["ling-b"]} (ask caller "ling-b")))
    (is (= {:roots []} (ask caller nil)))))

(deftest what-the-registry-does-not-say-counts-as-running
  (with-redefs [lineage/spawn-journal (atom [])]
    (lineage/remember-spawn! "ling-z" "coordinator:999999999")
    (let [scope (fn [rows] (with-redefs [ds/get-all-slaves (fn [& _] (rows))]
                             (wrap-scope/caller-scope "ling-z" "coordinator:A")))]
      (is (refuses (scope #(throw (ex-info "registry down" {}))) "coordinator:A" "ling-z"))
      (is (= ["ling-z"] (:roots (scope (constantly []))))
          "a readable registry without the ling: it was killed, and its session has ended"))))

(deftest a-coordinator-takes-what-the-processes-of-its-lings-wrote
  (with-redefs [lineage/spawn-journal (atom [])
                ds/get-all-slaves     (constantly [])]
    (lineage/remember-spawn! "ling-a" "coordinator:A")
    (lineage/remember-spawn! "ling-a:77" "ling-a")
    (is (= #{"coordinator:A" "ling-a" "ling-a:77"}
           (:lineage (wrap-scope/caller-scope nil "coordinator:A"))))))
