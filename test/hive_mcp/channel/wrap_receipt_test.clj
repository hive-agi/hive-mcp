(ns hive-mcp.channel.wrap-receipt-test
  "TEMPORARY-JOURNAL fixtures for the pure wrap receipt projector and journal.

   Design 20261128022024-433bd72c + Deltas 20261128022332-45c11773.

   Every case binds `journal-core/*journal-path*` to a throwaway file under a
   temp dir, so nothing here touches the real receipt journal, no queue is
   consumed, and no JVM or live wrap is required.

   Rows that must carry a FOREIGN instance (a dead process, a live sibling)
   are written with `append-raw!` rather than through `record-accepted!`,
   because production acceptance deliberately stamps THIS jvm's identity and
   must not be given a way to nominate someone else's.

   The six properties this card is answerable on:
     1 trusted owner only      (Delta 1: owner never comes from the payload)
     2 monotone terminal       (a terminal state is never demoted)
     3 repeated non-consuming  (polling consumes and advances nothing)
     4 sibling unknown         (another owner's job is invisible, not shared)
     5 torn tail               (a half-written last line is dropped, not fatal)
     6 conscious live sibling  (Delta 4: pid + start time, PID-reuse aware)"
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.channel.journal-core :as jc]
            [hive-mcp.channel.wrap-receipt :as wr]
            [hive-mcp.channel.wrap-receipt-journal :as wj]))

;; ---------------------------------------------------------------- temp journal

(def ^:dynamic *tmp-dir* nil)

(defn- with-temp-journal [f]
  (let [dir (io/file (System/getProperty "java.io.tmpdir")
                     (str "wrap-receipt-" (random-uuid)))
        journal (io/file dir "journal.edn")]
    (io/make-parents (io/file dir "x"))
    (binding [*tmp-dir* dir
              jc/*journal-path* (str journal)]
      (try (f) (finally (.delete journal) (.delete dir))))))

(use-fixtures :each with-temp-journal)

(defn- records [] (wj/read-records))

(def ^:private now-ms #(System/currentTimeMillis))

(defn- append-raw!
  "Write one record straight to the temp journal, bypassing the domain ops so a
   fixture can carry a foreign instance or an old :at."
  [m]
  (jc/append! wj/default-path-sub m))

(defn- this-pid [] (long (.pid (java.lang.ProcessHandle/current))))

(defn- this-start-time []
  (-> (java.lang.management.ManagementFactory/getRuntimeMXBean) (.getStartTime)))

;; ---------------------------------------------------------------- 1. trusted owner

(deftest owner-comes-from-the-journal-not-the-request
  (testing "Delta 1: the receipt is keyed on the recorded owner"
    (wj/record-accepted! "session-A" "job-1" {:directory "/tmp"})
    (wj/record-completed! "session-A" "job-1" {:summary-id "s-1"})
    (is (= :completed (:state (wr/lookup "session-A" "job-1")))))
  (testing "another owner cannot read it by claiming the same job id"
    (is (nil? (wr/lookup "session-B" "job-1")))))

(deftest record-accepted-is-idempotent-for-the-same-owner-and-job
  (let [first-answer  (wr/record-accepted! "session-A" "job-1" {:directory "/tmp"})
        second-answer (wr/record-accepted! "session-A" "job-1" {:directory "/tmp"})]
    (is (true? (:durable? first-answer)))
    (is (false? (:already-accepted? first-answer)))
    (is (true? (:already-accepted? second-answer)))
    (testing "the second acceptance appended nothing"
      (is (= 1 (count (filter #(= :accepted (:op %)) (records))))))))

(deftest acceptance-stamps-this-instance-not-a-supplied-one
  (wj/record-accepted! "o" "j" {:instance {:pid 1 :started-at 1}})
  (let [inst (:instance (first (records)))]
    (testing "production acceptance authoritatively stamps THIS jvm"
      (is (= (this-pid) (:pid inst)))
      (is (not= 1 (:pid inst))))
    (testing "the instance carries a real start time and a real session id"
      (is (some? (:started-at inst)))
      (is (string? (:session-id inst)))
      (is (not (re-find #"^\d+$" (:session-id inst)))))))

(deftest a-false-append-is-always-a-typed-degraded-answer
  (testing "Delta 3: a degraded acceptance always carries a reason"
    (binding [jc/*append!* (fn [_ _] false)]
      (let [answer (wr/record-accepted! "o" "j" {})]
        (is (false? (:durable? answer)))
        (testing "the reason is never nil"
          (is (string? (:degraded answer))))))))

(deftest an-unwritable-journal-still-yields-the-work-and-a-typed-reason
  (testing "acceptance reports degraded; the caller still runs the work"
    (let [dir (io/file (System/getProperty "java.io.tmpdir") (str "wr-unw-" (random-uuid)))]
      (io/make-parents (io/file dir "x"))
      (binding [jc/*journal-path* (str dir)]
        (let [answer (wr/record-accepted! "o" "j" {})]
          (is (false? (:durable? answer)))
          (is (string? (:degraded answer))))))))

;; ---------------------------------------------------------------- 2. monotone terminal

(deftest terminal-state-is-never-demoted
  (testing "a stage record after :completed cannot un-complete the job"
    (wj/record-accepted! "o" "j" {})
    (wj/record-completed! "o" "j" {:summary-id "s"})
    (wj/record-stage! "o" "j" :harvest)
    (is (= :completed (:state (wr/lookup "o" "j")))))
  (testing "a stage record after :failed cannot un-fail the job"
    (wj/record-accepted! "o" "j2" {})
    (wj/record-failed! "o" "j2" {:stage :crystallize :error "boom"})
    (wj/record-stage! "o" "j2" :harvest)
    (is (= :failed (:state (wr/lookup "o" "j2"))))))

(deftest completed-with-partial-failures-is-its-own-state
  (wj/record-accepted! "o" "jp" {})
  (wj/record-completed! "o" "jp" {:summary-id "s" :partial-failures [{:step :notify}]})
  (is (= :completed-partial (:state (wr/lookup "o" "jp")))))

(deftest process-dropped-projects-as-interrupted
  (append-raw! {:op :accepted :owner "o" :job-id "jd" :started-at (now-ms)
                :instance {:pid 7 :started-at 1}})
  (append-raw! {:op :failed :owner "o" :job-id "jd" :stage :process-dropped
                :error "gone" :at (now-ms)})
  (let [r (wr/lookup "o" "jd")]
    (is (= :interrupted (:state r)))
    (is (= :process-dropped (:failed-stage r)))))

(deftest accepted-at-is-the-acceptance-time-not-the-latest-stage
  (let [accepted-at (now-ms)]
    (append-raw! {:op :accepted :owner "o" :job-id "j" :started-at accepted-at
                  :instance {:pid 8 :started-at 1}})
    (Thread/sleep 5)
    (append-raw! {:op :stage :owner "o" :job-id "j" :stage :crystallize
                  :at (+ accepted-at 50)})
    (let [r (wr/lookup "o" "j")]
      (testing "the start time stays stable while the job advances"
        (is (= accepted-at (:accepted-at r))))
      (testing "the updated time does advance"
        (is (> (:updated-at r) accepted-at))))))

;; ---------------------------------------------------------------- 3. repeated non-consuming read

(deftest lookup-is-repeatable-and-consumes-nothing
  (wj/record-accepted! "o" "j" {})
  (wj/record-stage! "o" "j" :crystallize)
  (let [before (count (records))
        runs   (vec (repeatedly 5 #(wr/lookup "o" "j")))]
    (testing "every read answers the same receipt"
      (is (apply = runs))
      (is (= :pending-crystallize (:state (first runs)))))
    (testing "the journal is unchanged by reading"
      (is (= before (count (records))))
      (is (not (.exists (java.io.File. (str jc/*journal-path* ".compacting"))))))))

;; ---------------------------------------------------------------- 4. sibling unknown

(deftest an-unknown-job-is-unknown-and-a-sibling-job-is-not-mine
  (append-raw! {:op :accepted :owner "other-session" :job-id "their-job"
                :started-at (now-ms) :instance {:pid 9 :started-at 1}})
  (testing "no record at all -> nil (the caller answers :unknown)"
    (is (nil? (wr/lookup "other-session" "no-such-job"))))
  (testing "another session's real job is invisible to this owner"
    (is (nil? (wr/lookup "my-session" "their-job"))))
  (testing "but it is visible to its own owner"
    (is (= :accepted (:state (wr/lookup "other-session" "their-job"))))))

;; ---------------------------------------------------------------- 5. torn tail

(deftest a-torn-trailing-line-is-dropped-not-fatal
  (wj/record-accepted! "o" "j" {})
  (testing "a half-written final record, the normal shape after a crash"
    (with-open [w (io/writer (str jc/*journal-path*) :append true)]
      (.write w "{:op :completed :owner \"o\" :job-id \"j\" :summ"))
    (testing "the complete record still reads"
      (is (= :accepted (:state (wr/lookup "o" "j")))))
    (testing "the torn line is not returned as a record"
      (is (= 1 (count (records)))))))

(deftest a-missing-journal-reads-as-empty
  (is (= [] (records)))
  (is (nil? (wr/lookup "o" "j"))))

(deftest a-failed-append-is-visible-per-path-and-does-not-degrade-a-sibling
  (testing "the degraded latch is keyed by journal, not process-wide"
    (let [dir (io/file (System/getProperty "java.io.tmpdir") (str "wr-bad-" (random-uuid)))
          unwritable (io/file dir)]
      (io/make-parents (io/file dir "x"))
      ;; binding the path to a DIRECTORY makes the append fail
      (binding [jc/*journal-path* (str unwritable)]
        (is (false? (jc/append! wj/default-path-sub {:op :accepted}))))
      (testing "the failing journal reports degraded"
        (binding [jc/*journal-path* (str unwritable)]
          (is (string? (:degraded (jc/status wj/default-path-sub))))))
      (testing "a healthy journal still reports clean"
        (is (nil? (:degraded (jc/status wj/default-path-sub))))))))

;; ---------------------------------------------------------------- 6. live sibling / PID reuse

(deftest this-instances-own-row-is-never-buried
  (wj/record-accepted! "o" "j" {})
  (testing "a row written by THIS process is left alone"
    (is (zero? (wr/recover!)))
    (is (= :accepted (:state (wr/lookup "o" "j"))))))

(deftest a-live-sibling-is-not-buried
  (append-raw! {:op :accepted :owner "o" :job-id "j" :started-at (now-ms)
                :instance {:pid 424242 :started-at 1000000}})
  (binding [wr/*pid-alive* (constantly true)]
    (is (zero? (wr/recover!)))
    (is (= :accepted (:state (wr/lookup "o" "j"))))))

(deftest a-dead-instance-is-buried-exactly-once
  (append-raw! {:op :accepted :owner "o" :job-id "j" :started-at (now-ms)
                :instance {:pid 424243 :started-at 1000000}})
  (binding [wr/*pid-alive* (constantly false)]
    (is (= 1 (wr/recover!)))
    (is (= :interrupted (:state (wr/lookup "o" "j"))))
    (testing "idempotent: the second pass appends nothing"
      (is (zero? (wr/recover!)))
      (is (= 1 (count (filter #(= :process-dropped (:stage %)) (records))))))))

(deftest an-unreadable-os-answer-never-fabricates-a-death
  (append-raw! {:op :accepted :owner "o" :job-id "j" :started-at (now-ms)
                :instance {:pid 424244 :started-at 1000000}})
  (testing "the port throwing is classified as alive"
    (binding [wr/*pid-alive* (fn [_] (throw (java.io.IOException. "no /proc")))]
      (is (true? (wr/pid-alive? {:pid 424244 :started-at 1000000})))
      (is (zero? (wr/recover!)))
      (is (= :accepted (:state (wr/lookup "o" "j")))))))

(deftest a-reused-pid-is-not-the-same-process
  (testing "same pid with a wildly different start time is a DIFFERENT process"
    (is (false? (wr/pid-alive? {:pid (this-pid) :started-at 1})))
    (is (false? (wr/pid-alive? {:pid (this-pid) :started-at (+ 10000 (this-start-time))})))))

(deftest a-killed-but-reused-pid-is-buried
  (testing "a job whose pid was reused by an unrelated process is dead for us"
    (append-raw! {:op :accepted :owner "o" :job-id "j" :started-at (now-ms)
                  :instance {:pid (this-pid) :started-at 1}})
    ;; Not this instance (start times differ), so it is a candidate rather
    ;; than skipped by pid equality; the real port then says "different
    ;; process", so recover! buries it.
    (is (= 1 (wr/recover!)))
    (is (= :interrupted (:state (wr/lookup "o" "j"))))))

;; ---------------------------------------------------------------- compaction

(deftest compaction-keeps-non-terminal-and-recent-terminal
  (wj/record-accepted! "o" "live" {})
  (append-raw! {:op :accepted :owner "o" :job-id "old" :started-at 1
                :instance {:pid 10 :started-at 1}})
  (append-raw! {:op :completed :owner "o" :job-id "old" :summary-id "s"
                :at (- (now-ms) (* 30 24 3600 1000))})
  (wr/compact! 7)
  (testing "a terminal receipt past the retention window is dropped"
    (is (nil? (wr/lookup "o" "old"))))
  (testing "a non-terminal receipt is never dropped"
    (is (= :accepted (:state (wr/lookup "o" "live"))))))

(deftest compact-on-a-journal-that-does-not-exist-writes-nothing
  (let [path (str jc/*journal-path*)]
    (is (= 0 (wr/compact! 7)))
    (is (not (.exists (java.io.File. path))))))
