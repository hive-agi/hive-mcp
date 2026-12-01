(ns hive-mcp.presence.hooks-test
  (:require [clojure.test :refer [deftest is]]
            [hive-mcp.presence.hooks :as hooks]
            [hive-mcp.presence.store :as store]
            [hive-mcp.tools.consolidated.session :as session]
            [hive-mcp.tools.crystal :as crystal]
            [hive-mcp.tools.session-complete :as session-complete]))

(defn- card
  ([inbox agent-id] (card inbox agent-id nil))
  ([inbox agent-id title]
   {:inbox inbox :agent-id agent-id :title title :owns [] :cwd ""
    :updated-at (java.util.Date.)}))

(deftest claim-sets-title-unless-explicit-title-wins
  (let [claimant (card "coordinator-c1" "coordinator:c1")
        explicit (assoc (card "coordinator-c2" "coordinator:c2" "manual")
                        :title-source :explicit)]
    (store/with-store (store/atom-store [claimant explicit])
      (fn []
        (is (true? (hooks/claim-title! "coordinator:c1" "claimed work")))
        (is (= "claimed work" (:title (store/fetch-card "coordinator-c1"))))
        (is (= :claim (:title-source (store/fetch-card "coordinator-c1"))))
        (is (nil? (hooks/claim-title! "coordinator:c2" "claim cannot replace")))
        (is (= "manual" (:title (store/fetch-card "coordinator-c2"))))))))

(deftest refresh-throttles-to-once-per-minute
  (let [initial (card "coordinator-r" "coordinator:r")
        t0 (:updated-at initial)]
    (store/with-store (store/atom-store [initial])
      (fn []
        (binding [hooks/*now* (constantly (java.util.Date. (+ (.getTime t0) 30000)))]
          (is (= {:refreshed? false :reason :throttled} (hooks/refresh! initial)))
          (is (= t0 (:updated-at (store/fetch-card "coordinator-r")))))
        (binding [hooks/*now* (constantly (java.util.Date. (+ (.getTime t0) 61000)))]
          (is (= {:refreshed? true} (hooks/refresh! initial)))
          (is (= (java.util.Date. (+ (.getTime t0) 61000))
                 (:updated-at (store/fetch-card "coordinator-r")))))))))

(deftest wrap-removes-the-coordinator-presence-card
  (let [presence (card "coordinator-wrap" "coordinator:wrap")]
    (store/with-store (store/atom-store [presence])
      (fn []
        (with-redefs [crystal/resolve-agent (constantly "coordinator:wrap")
                      session/wrap-async! (fn [& _] nil)]
          (session/handle-wrap {:directory "/tmp/work"})
          (is (nil? (store/fetch-card "coordinator-wrap"))))))))

(deftest complete-removes-the-coordinator-presence-card
  (let [presence (card "coordinator-complete" "coordinator:complete")]
    (store/with-store (store/atom-store [presence])
      (fn []
        (with-redefs [crystal/resolve-agent (constantly "coordinator:complete")
                      session/trigger-gc-sweep! (constantly {})
                      session/evict-agent-context! (constantly nil)
                      session-complete/handle-session-complete (constantly :completed)]
          (is (= :completed (session/handle-complete {:agent_id "coordinator:complete"})))
          (is (nil? (store/fetch-card "coordinator-complete"))))))))

(deftest shout-rows-carry-presence-title
  (let [row ((var-get (ns-resolve 'hive-mcp.hivemind.messaging 'shout-ring-message))
             {:title "Current task" :project-id "hive-mcp"}
             :progress "s-1" (java.util.Date.))]
    (is (= "Current task" (:title row)))))

(deftest title-for-agent-fetches-only-coordinator-inbox
  (let [calls     (atom [])
        titled    (card "coordinator-session1" "coordinator:session1" "A title")
        recording (reify store/PresenceStore
                    (put! [_ c] c)
                    (fetch [_ inbox] (swap! calls conj inbox) titled)
                    (all [_] (throw (ex-info "must not enumerate" {})))
                    (remove! [_ _] nil))]
    (store/with-store recording
      (fn []
        (is (= "A title" (hooks/title-for-agent "coordinator:session1")))
        (is (= ["coordinator-session1"] @calls))
        (reset! calls [])
        (is (nil? (hooks/title-for-agent "ling:session1")))
        (is (empty? @calls))))))
