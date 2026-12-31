(ns hive-mcp.await.lineage
  "Pure naming of a woken ling's lineage: the ROOT ling id plus a GENERATION.

   A ling that parks is resumed under a new name. The name used to append
   -w-<awaiter 8>-<attempt> to the parked id, so it grew on every wake. It is
   now <root>-wg<generation>, with a<k> appended when a re-driven wake needs
   a distinct name (<root>-wg3a2). The older shapes (-w-<awaiter>-<n>, and a
   respawn's -r<n> after one) are still read, so ids minted before this
   change keep matching.

   A bare -r<n> is NOT a lineage marker on its own: lander-r3 and lander-r4
   can be different lings. The root of an id is what precedes its first -w-
   or -wg marker; an id with no such marker is its own root, generation 0.

   The headless agent backend keeps its own copy of the matcher, because it
   cannot depend on hive-mcp."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private token
  "One suffix token: an await wake (old shape), a generation, a respawn."
  "(?:-w-[A-Za-z0-9]{1,8}-\\d+|-wg\\d+(?:a\\d+)?|-r\\d+)")

(def ^:private lineage-re
  ;; root, then a first -w-/-wg marker, then any further suffix tokens
  (re-pattern (str "(.+?)((?:-w-[A-Za-z0-9]{1,8}-\\d+|-wg\\d+(?:a\\d+)?)" token "*)")))

(def ^:private token-re (re-pattern token))

(def ^:private tokens-re (re-pattern (str token "+")))

(defn- generation-of-tail
  "The generation a suffix tail names: a -wg<N> token sets it to N, every
   other token adds one."
  [tail]
  (reduce (fn [g t]
            (if-let [[_ n] (re-matches #"-wg(\d+)(?:a\d+)?" t)]
              (Long/parseLong n)
              (inc g)))
          0
          (re-seq token-re tail)))

(defn parse
  "{:root r :generation n} of ling id `id`. An id with no -w-/-wg marker is
   its own root at generation 0; nil for a blank id. Pure."
  [id]
  (let [s (some-> id str)]
    (when-not (str/blank? s)
      (if-let [[_ root tail] (re-matches lineage-re s)]
        {:root root :generation (generation-of-tail tail)}
        {:root s :generation 0}))))

(defn root-of
  "The root ling id of `id`, or nil when blank. Pure."
  [id]
  (:root (parse id)))

(defn successor-id
  "The id a ling `id` is woken under on `attempt` (default 1): its root plus
   the next generation, plus a<k> from the second attempt on. Pure."
  ([id] (successor-id id 1))
  ([id attempt]
   (let [{:keys [root generation]} (parse id)
         k (long (or attempt 1))]
     (str root "-wg" (inc (long generation)) (when (> k 1) (str "a" k))))))

(defn same-ling?
  "True when ling id `current` is the ling that owns awaiters of ling id
   `owner`: the same id; or a resume of it by the older prefix rule (`owner`
   followed by resume suffixes); or the same ROOT at the same or a later
   generation (so an awaiter made under X-w-a-1 is the caller's when X-w-b-1
   parks). A mere string prefix, a blank id, and an EARLIER generation are
   not. Pure."
  [owner current]
  (let [o (some-> owner str) c (some-> current str)]
    (boolean
     (and (not (str/blank? o)) (not (str/blank? c))
          (or (= o c)
              (and (> (count c) (count o))
                   (str/starts-with? c o)
                   (re-matches tokens-re (subs c (count o))))
              (let [po (parse o) pc (parse c)]
                (and (= (:root po) (:root pc))
                     (pos? (:generation po))
                     (>= (:generation pc) (:generation po)))))))))

(defn succeeds?
  "True when ling id `successor` continues the runs of ling id `earlier`: one
   ROOT, and `earlier` at an earlier generation. Unlike `same-ling?` it does not
   read a bare -r<n> as a resume, so lander-r3-wg1 does not succeed lander. Pure."
  [successor earlier]
  (let [s (parse successor) e (parse earlier)]
    (boolean (and s e
                  (= (:root s) (:root e))
                  (< (:generation e) (:generation s))))))

(defn- attempt-of
  "The wake attempt that named ling id `id`: k of a trailing -wg<n>a<k>, else 1."
  [id]
  (or (some-> (re-find #"-wg\d+a(\d+)$" (str id)) second parse-long) 1))

(defn retries?
  "True when ling id `successor` is a later attempt of the wake that named ling id
   `earlier`: one ROOT, one generation, a higher attempt (lander-wg1a2 after
   lander-wg1). Says nothing about whether `earlier` ever started. Pure."
  [successor earlier]
  (let [s (parse successor) e (parse earlier)]
    (boolean (and s e
                  (pos? (:generation s))
                  (= s e)
                  (< (attempt-of earlier) (attempt-of successor))))))

(m/=> parse [:=> [:cat :any] [:maybe [:map [:root :string] [:generation :int]]]])
(m/=> root-of [:=> [:cat :any] [:maybe :string]])
(m/=> successor-id [:function [:=> [:cat :any] :string] [:=> [:cat :any :any] :string]])
(m/=> succeeds? [:=> [:cat :any :any] :boolean])
(m/=> retries? [:=> [:cat :any :any] :boolean])
(m/=> same-ling? [:=> [:cat [:maybe :any] [:maybe :any]] :boolean])
