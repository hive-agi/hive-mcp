(ns hive-mcp.presence.domain-test
  "Schema-driven tests for the presence domain: generators come from the
   PresenceCard schema, and every m/=> contract is checked against its function."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-mcp.presence.domain :as d]))

(def ^:private t0 #inst "2026-12-01T12:00:00.000-00:00")

(defn- at [offset-ms] (java.util.Date. (+ (inst-ms t0) offset-ms)))

(defn- mk [inbox & {:as kvs}]
  (merge {:inbox inbox
          :agent-id (str "coordinator:" inbox)
          :title nil
          :owns []
          :cwd "/work"
          :updated-at t0}
         kvs))

;; -----------------------------------------------------------------------------
;; Schema
;; -----------------------------------------------------------------------------

(deftest presence-card-schema
  (testing "a well-formed card is valid"
    (is (m/validate d/PresenceCard (mk "inbox-a" :title "Working on presence" :owns ["hive-mcp"]))))
  (testing "title may be nil but not longer than 120 chars"
    (is (m/validate d/PresenceCard (mk "a" :title nil)))
    (is (m/validate d/PresenceCard (mk "a" :title (apply str (repeat 120 "x")))))
    (is (not (m/validate d/PresenceCard (mk "a" :title (apply str (repeat 121 "x")))))))
  (testing "required keys and types"
    (is (not (m/validate d/PresenceCard (dissoc (mk "a") :inbox))))
    (is (not (m/validate d/PresenceCard (mk "" :title nil))))
    (is (not (m/validate d/PresenceCard (mk "a" :owns "hive-mcp"))))
    (is (not (m/validate d/PresenceCard (mk "a" :updated-at "yesterday"))))))

;; -----------------------------------------------------------------------------
;; card
;; -----------------------------------------------------------------------------

(deftest card-normalises
  (testing "title is trimmed and flattened to one line"
    (is (= "work in progress" (:title (d/card (mk "a" :title "  work\nin progress  ")))))
    (is (= "work on second line" (:title (d/card (mk "a" :title "work\r\non second line"))))))
  (testing "blank or absent title is nil"
    (is (nil? (:title (d/card (mk "a" :title "   ")))))
    (is (nil? (:title (d/card (dissoc (mk "a") :title))))))
  (testing "overlong title is cut to the cap and stays valid"
    (let [c (d/card (mk "a" :title (apply str (repeat 300 "y"))))]
      (is (= d/title-max-length (count (:title c))))
      (is (m/validate d/PresenceCard c))))
  (testing "owns values are canonical scope tags, trimmed, de-blanked, de-duplicated"
    (is (= ["scope:project:b" "scope:project:a"]
           (:owns (d/card (mk "x" :owns [" b" "" "scope:project:a" "b "]))))))
  (testing "absent owns and cwd get defaults"
    (let [c (d/card (dissoc (mk "x") :owns :cwd))]
      (is (= [] (:owns c)))
      (is (= "" (:cwd c)))))
  (testing "cwd is trimmed and unknown keys are dropped"
    (is (= "/work" (:cwd (d/card (mk "x" :cwd " /work ")))))
    (is (not (contains? (d/card (assoc (mk "x") :junk 1)) :junk)))))

(deftest card-is-idempotent-for-generated-input
  (doseq [input (mg/sample d/CardInput {:size 100 :seed 7})]
    (let [c (d/card input)]
      (is (m/validate d/PresenceCard c) (pr-str input))
      (is (= c (d/card c)))))
  (testing "title normalization is idempotent after line folding"
    (is (= "work in progress"
           (:title (d/card (mk "a" :title (str " work" \u2028 "in progress ")))))
        "Unicode line separator is a line break too")))

;; -----------------------------------------------------------------------------
;; live?
;; -----------------------------------------------------------------------------

(deftest live-by-ttl
  (let [c (mk "a")]
    (is (d/live? c t0 1000))
    (is (d/live? c (at 1000) 1000) "exactly ttl old is still live")
    (is (not (d/live? c (at 1001) 1000)))
    (is (d/live? c (at -5000) 1000) "a card from the future is live")
    (is (not (d/live? c (at 1) 0)))))

;; -----------------------------------------------------------------------------
;; matches?
;; -----------------------------------------------------------------------------

(deftest matching
  (let [c (mk "Inbox-Alpha" :title "Fixing ClojureWasm regex" :owns ["scope:project:cljw" "scope:project:hive-mcp"])]
    (testing "empty filter matches everything"
      (is (d/matches? c {}))
      (is (d/matches? c {:project nil :query nil}))
      (is (d/matches? c {:project "" :query "  "})))
    (testing "project input is canonicalized before exact membership in owns"
      (is (d/matches? c {:project "cljw"}))
      (is (d/matches? c {:project "scope:project:cljw"}))
      (is (not (d/matches? c {:project "cl"})))
      (is (not (d/matches? c {:project "other"}))))
    (testing "query is a case-insensitive substring over title, owns and inbox"
      (is (d/matches? c {:query "clojurewasm"}))
      (is (d/matches? c {:query "HIVE"}))
      (is (d/matches? c {:query "alpha"}))
      (is (not (d/matches? c {:query "nope"}))))
    (testing "project and query both must hold"
      (is (d/matches? c {:project "cljw" :query "regex"}))
      (is (not (d/matches? c {:project "cljw" :query "nope"}))))
    (testing "nil title does not break query"
      (is (not (d/matches? (mk "a") {:query "zzz"})))
      (is (d/matches? (mk "a") {:query "A"})))))

;; -----------------------------------------------------------------------------
;; owners-of / roster
;; -----------------------------------------------------------------------------

(deftest owners-lookup
  (let [old (mk "old" :owns ["scope:project:p"] :updated-at (at -2000))
        new (mk "new" :owns ["scope:project:p" "scope:project:q"] :updated-at (at -10))
        oth (mk "oth" :owns ["scope:project:q"])]
    (is (= ["new" "old"] (map :inbox (d/owners-of [old oth new] "p"))))
    (is (= ["new" "old"] (map :inbox (d/owners-of [old oth new] "scope:project:p"))))
    (is (= [] (d/owners-of [old oth new] "zzz")))
    (is (= [] (d/owners-of [] "p")))
    (testing "owners-of ignores liveness; roster applies it"
      (is (= ["new" "old"] (map :inbox (d/owners-of [old new] "p")))))))

(deftest roster-live-filtered-newest-first
  (let [a (mk "a" :owns ["scope:project:p"] :updated-at (at -100))
        b (mk "b" :owns ["scope:project:p"] :updated-at (at -10) :title "Presence")
        c (mk "c" :owns ["scope:project:q"] :updated-at (at -50))
        stale (mk "stale" :owns ["scope:project:p"] :updated-at (at -100000))
        cards [a stale c b]]
    (is (= ["b" "c" "a"] (map :inbox (d/roster cards t0 1000 {}))))
    (is (= ["b" "a"] (map :inbox (d/roster cards t0 1000 {:project "p"}))))
    (is (= ["b" "a"] (map :inbox (d/roster cards t0 1000 {:project "scope:project:p"}))))
    (is (= ["b"] (map :inbox (d/roster cards t0 1000 {:query "presence"}))))
    (is (= ["b" "c" "a" "stale"] (map :inbox (d/roster cards t0 1000000 {}))))
    (is (= [] (d/roster [] t0 1000 {})))))

(deftest roster-order-is-stable-on-ties
  (let [cards [(mk "z") (mk "a") (mk "m")]]
    (is (= ["a" "m" "z"] (map :inbox (d/roster cards t0 1000 {}))))))

;; -----------------------------------------------------------------------------
;; Contracts: every m/=> checked against its function
;; -----------------------------------------------------------------------------

(deftest function-contracts-hold
  (doseq [sym '[card live? matches? owners-of roster]]
    (let [schema (get-in (m/function-schemas) ['hive-mcp.presence.domain sym :schema])
          v (ns-resolve 'hive-mcp.presence.domain sym)]
      (is (some? schema) (str sym " has an m/=> contract"))
      (is (nil? (mg/check schema @v {:size 20 :seed 11 :num 50}))
          (str sym " satisfies its contract")))))
