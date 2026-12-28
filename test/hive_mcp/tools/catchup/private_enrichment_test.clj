(ns hive-mcp.tools.catchup.private-enrichment-test
  "The :cu/a catchup enrichment is told the call is private, and runs under the
   private view binding, so a private catchup neither shares its enrichment
   caches with a non-private caller nor buffers its blocks for one.

   Card 20261125140846-11b9a3f1 item 3. No with-redefs: the flag rides the
   registered :cu/a extension and the flag is read through the real
   handle-native-catchup seam."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-mcp.extensions.registry :as ext]
            [hive-mcp.test.stub.memory-store :as mem-stub]
            [hive-mcp.tools.catchup :as catchup]
            [hive-mcp.tools.catchup.block-cache :as bc]
            [hive-mcp.tools.catchup.bundle-cache :as bundle-cache]
            [hive-spi.catchup.registry :as blocks]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private extension-keys
  [:catchup/private-view? :cu/a :catchup/status-providers])

(def ^:private probe-block-id :zz-private-enrichment-probe)

(defn- restore-state [t]
  (let [prior (mapv (fn [k] [k (ext/get-extension k ::absent)]) extension-keys)]
    (try
      (run! ext/deregister! extension-keys)
      (blocks/unregister-block! probe-block-id)
      (bc/reset-cache!)
      (bundle-cache/reset-cache!)
      (t)
      (finally
        (blocks/unregister-block! probe-block-id)
        (doseq [[k value] prior]
          (if (= ::absent value)
            (ext/deregister! k)
            (ext/register! k value)))
        (bc/reset-cache!)
        (bundle-cache/reset-cache!)))))

(use-fixtures :each mem-stub/with-stub-store restore-state)

(defn- tmp-project! [pid]
  (let [dir (doto (io/file (System/getProperty "java.io.tmpdir")
                           (str "catchup-pe-" pid))
              (.mkdirs))]
    (spit (io/file dir ".hive-project.edn") (pr-str {:project-id pid}))
    (.getAbsolutePath dir)))

(defn- rm-tree! [dir]
  (run! io/delete-file (reverse (file-seq (io/file dir)))))

(defn- seed-axioms! [pid]
  (let [store (mem-stub/->stub)
        scope (str "scope:project:" pid)]
    (mem-stub/install! store)
    (mem-stub/seed!
     store
     (for [i (range 3)]
       {:content (str "Private axiom " i " of " pid)
        :type    "axiom"
        :tags    ["catchup-pe" scope]}))))

(defn- catchup!
  "Run handle-native-catchup on DIR, private when PRIVATE? (through the
   :catchup/private-view? extension)."
  [dir private? caller]
  (ext/register! :catchup/private-view? (fn [_ _] private?))
  (try
    (catchup/handle-native-catchup (cond-> {:directory dir :inline_budget 0}
                                     caller (assoc :_caller_id caller)))
    (finally
      (ext/deregister! :catchup/private-view?))))

(defn- with-project [f]
  (let [pid (str "catchup-pe-" (random-uuid))
        dir (tmp-project! pid)]
    (try
      (seed-axioms! pid)
      (f dir)
      (finally (rm-tree! dir)))))

(defn- block-value
  "The probe block's JSON map in a catchup answer, or nil."
  [response]
  (->> response
       (keep (fn [r]
               (let [m (json/read-str (:text r) :key-fn keyword)]
                 (when (= (name probe-block-id) (:_block m)) m))))
       first))

(defn- register-probe! []
  (blocks/register-block! {:block/id    probe-block-id
                           :block/order 99
                           :block/fn    (fn [ctx] {:p (:private? ctx)})}))

;; -----------------------------------------------------------------------------
;; e) a probe block sees :private? true on a private run, false on a shared one
;; -----------------------------------------------------------------------------

(deftest a-probe-block-sees-the-private-flag
  (with-project
   (fn [dir]
     (register-probe!)
     (testing "a private run tells the block its view is private"
       (is (true? (:p (block-value (catchup! dir true "coordinator:aaa"))))))
     (testing "POSITIVE CONTROL: a shared run tells it false"
       (is (false? (:p (block-value (catchup! dir false "coordinator:bbb")))))))))

;; -----------------------------------------------------------------------------
;; fix 1) the :cu/a addon receives :private?, under the private-view binding,
;; and that binding reaches the future the addon fires
;; -----------------------------------------------------------------------------

(deftest the-enrichment-addon-gets-private-and-the-binding
  (with-project
   (fn [dir]
     (let [seen (atom nil)]
       (ext/register! :cu/a
                      (fn [m]
                        ;; read on another thread: this is the addon's own
                        ;; fire-and-forget shape, and the binding must reach it.
                        (reset! seen (deref (future [(:private? m)
                                                     bundle-cache/*private-view*])))))
       (testing "a private run passes :private? and binds the private view"
         (catchup! dir true "coordinator:aaa")
         (is (= [true true] @seen)))
       (testing "POSITIVE CONTROL: a shared run passes false and no binding"
         (reset! seen nil)
         (catchup! dir false "coordinator:bbb")
         (is (= [false false] @seen)))))))
