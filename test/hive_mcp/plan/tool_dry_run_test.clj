(ns hive-mcp.plan.tool-dry-run-test
  "plan-to-kanban: map content parses, dry_run previews without writing, a
   wrapped handler error names its cause."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [hive-mcp.plan.fsm :as plan-fsm]
            [hive-mcp.plan.tool :as tool]
            [hive-mcp.vectordb.facade :as facade]
            [hive-spi.kanban.registry :as kanban-port]))

(def edn-plan
  {:id "p" :title "t"
   :steps [{:id "A" :title "a"}
           {:id "B" :title "b" :depends-on ["A"]}]})

(deftest content-text-prints-non-strings
  (is (= "x" (tool/content-text "x")))
  (is (nil? (tool/content-text nil)))
  (is (string? (tool/content-text edn-plan))))

(deftest map-content-parses-as-a-plan
  (let [result (plan-fsm/draft->validated
                {:content (tool/content-text edn-plan) :plan-id "p"})]
    (is (= 2 (count (get-in result [:plan :steps]))))))

(deftest dry-run-response-lists-cards-and-waves
  (let [validated (plan-fsm/draft->validated
                   {:content (tool/content-text edn-plan) :plan-id "p"})
        resp (tool/dry-run-response "p" :memory validated)]
    (is (:dry-run resp))
    (is (false? (:written resp)))
    (is (= 2 (:step-count resp)))
    (is (= {"A" 0 "B" 1} (:waves resp)))
    (is (= ["A" "B"] (mapv :step-id (:would-create resp))))
    (is (= ["A"] (:depends-on (second (:would-create resp)))))))

(deftest dry-run-writes-no-card
  (let [created (atom 0)
        updated (atom 0)]
    (with-redefs [facade/get-entry-by-id (fn [_] {:id "p" :type "plan" :content edn-plan
                                                  :project-id "hive"})
                  facade/update-entry! (fn [& _] (swap! updated inc))
                  kanban-port/create-task! (fn [_] (swap! created inc) {:ok {:id "x"}})]
      (let [resp (tool/handle-plan-to-kanban {:plan_id "p" :dry_run true})
            body (json/read-str (:text resp) :key-fn keyword)]
        (is (:dry-run body))
        (is (= 2 (count (:would-create body))))
        (is (zero? @created))
        (is (zero? @updated))))))

(deftest root-cause-message-names-the-innermost-cause
  (let [e (ex-info "handler error" {} (RuntimeException. "mid" (ClassCastException. "map cannot be cast")))]
    (is (= "map cannot be cast" (tool/root-cause-message e))))
  (testing "no cause, nothing to add"
    (is (nil? (tool/root-cause-message (ex-info "x" {}))))))
