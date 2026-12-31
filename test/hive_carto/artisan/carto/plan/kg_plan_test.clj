(ns hive-carto.artisan.carto.plan.kg-plan-test
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.artisan.carto.plan.kg-plan :as kg-plan]
            [hive-carto.carto-editing.patch :as patch]))

(def replace-intent
  {:qn "app.core/foo"
   :new-body "(defn foo [x] (inc x))"
   :scope "test"})

(def replace-resolved
  {:entry-id "form-old"
   :file "/tmp/core.clj"
   :line 3
   :col 1
   :form-text "(defn foo [x] x)"})

(deftest replace-plan-supersedes-on-hash-change
  (let [plan (kg-plan/plan :kg.tx/replace-form replace-intent replace-resolved)]
    (is (= :kg.tx/replace-form (:kg.tx/op plan)))
    (is (some #(= :supersedes (:relation %)) (:provenance plan)))
    (is (true? (get-in plan [:forms 0 :changed?])))
    (is (= plan (kg-plan/plan :kg.tx/replace-form replace-intent replace-resolved))
        "planner is deterministic")))

(deftest insert-plan-creates-form-and-containment
  (let [plan (kg-plan/plan :kg.tx/insert-form
                           {:file "/tmp/core.clj"
                            :new-body "(defn bar [] 1)"
                            :qn "app.core/bar"}
                           {:mode :single-file :ns "app.core" :name "bar"})]
    (is (= :kg.tx/insert-form (:kg.tx/op plan)))
    (is (seq (:forms plan)))
    (is (some #(= :contains (:relation %)) (:adds plan)))))

(deftest move-plan-has-provenance-and-patch-summary
  (let [plan (kg-plan/plan :kg.tx/move-form
                           {:qns ["app.core/foo"] :target-ns "app.new"}
                           {:forms [{:qn "app.core/foo"
                                     :file "/tmp/core.clj"
                                     :source "(defn foo [] 1)"}]
                            :target-file "/tmp/new.clj"
                            :target-exists? false
                            :requires-needed ["clojure.string"]
                            :re-exports []
                            :source-files ["/tmp/core.clj"]
                            :inbound []})
        patch (kg-plan/compile-patch plan)]
    (is (= :kg.tx/move-form (:kg.tx/op plan)))
    (is (some #(= :derived-from (:relation %)) (:provenance plan)))
    (is (= 5 (:ops (patch/patch-summary patch))))))
