;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.git.area-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.git.area :as area]
            [hive-carto.git.area.domain :as domain]
            [hive-carto.git.area.port :as port]
            [hive-carto.git.area.store :as store]
            [hive-dsl.result :as r]))

(def ^:private rows [{:qn "example/ns" :line 1}
                     {:qn "example/first" :line 4}
                     {:qn "example/second" :line 10}])
(def ^:private spans (domain/form-spans rows 16))
(def ^:private root (str (.toAbsolutePath (.normalize (.toPath (java.io.File. "."))))))

(defn- hunk [start count]
  {:hunk/old {:start start :count count}
   :hunk/new {:start start :count count}
   :hunk/lines (mapv (fn [_] [:add "+"]) (range count))})

(defn- diff [changes]
  {:diff/repo root :diff/from {:area/kind :head}
   :diff/to {:area/kind :worktree} :diff/changes changes})

(defrecord StubFormSpans [result calls]
  port/IFormSpans
  (spans-of [_ scope path]
    (swap! calls conj [scope path])
    result))

(defrecord PathFormSpans [unavailable]
  port/IFormSpans
  (spans-of [_ _ path]
    (if (.endsWith ^String path unavailable)
      (r/err :git-area/spans-unavailable)
      (r/ok spans))))

(defn- stub [result]
  (->StubFormSpans result (atom [])))

(deftest form-span-derivation
  (is (= [{:qn "example/ns" :start 1 :end 3}
          {:qn "example/first" :start 4 :end 9}
          {:qn "example/second" :start 10 :end 16}]
         spans))
  (is (= [] (domain/form-spans [] 0)))
  (is (= [{:qn "a" :start 2 :end 5} {:qn "b" :start 2 :end 5}]
         (domain/form-spans [{:qn "b" :line 2} {:qn "a" :line 2}] 5))))

(deftest new-side-overlap
  (testing "hunk spans two forms"
    (is (= ["example/first" "example/second"]
           (domain/forms-touching spans {:start 8 :count 4}))))
  (testing "ns declaration and its trailing lines"
    (is (= ["example/ns"] (domain/forms-touching spans {:start 2 :count 1}))))
  (testing "insertion between forms belongs to the next form"
    (is (= ["example/second"]
           (domain/forms-touching [{:qn "first" :start 4 :end 7}
                                   {:qn "example/second" :start 10 :end 12}]
                                  {:start 8 :count 0}))))
  (testing "insertion inside form"
    (is (= ["example/first"] (domain/forms-touching spans {:start 8 :count 0}))))
  (is (= [] (domain/forms-touching [] {:start 1 :count 1})))
  (is (= [] (domain/forms-touching [] {:start 1 :count 0}))))

(deftest changed-positions-exclude-context
  (let [h {:hunk/new {:start 8 :count 4}
           :hunk/lines [[:ctx "previous"] [:ctx "previous"]
                        [:add "changed"] [:ctx "following"]]}
        change {:change/path "src/x.clj" :change/status :modified
                :change/hunks [h]}]
    (is (= [{:start 10 :count 1 :kind :add}]
           (domain/changed-ranges h)))
    (is (= ["example/second"]
           (get-in (domain/annotate-change spans change)
                   [:change/hunks 0 :hunk/forms]))))
  (is (= [{:start 7 :count 0 :kind :del}]
         (domain/changed-ranges {:hunk/new {:start 7 :count 0}
                                 :hunk/lines [[:del "removed"]]})))
  (is (= ["example/first"]
         (get-in (domain/annotate-change spans
                  {:change/status :modified :change/hunks
                   [{:hunk/new {:start 7 :count 0}
                     :hunk/lines [[:del "removed"]]}]})
                 [:change/hunks 0 :hunk/forms]))))

(deftest annotate-change-preserves-shape
  (let [change {:change/path "src/x.clj" :change/status :modified
                :change/hunks [(hunk 8 4) (hunk 2 1)] :extra :keep}]
    (is (= [["example/first" "example/second"] ["example/ns"]]
           (mapv :hunk/forms (:change/hunks (domain/annotate-change spans change)))))
    (is (= :keep (:extra (domain/annotate-change spans change))))
    (is (= [[] []]
           (mapv :hunk/forms (:change/hunks
                             (domain/annotate-change spans (assoc change :change/status :deleted))))))))

(defn- conformance! [reader expected]
  (testing "IFormSpans conformance: Result vector and exact sorted spans"
    (let [result (port/spans-of reader "fixture" "/fixture/x.clj")]
      (is (r/ok? result))
      (is (= expected (:ok result)))
      (is (vector? (:ok result))))))

(deftest both-readers-conform
  (let [expected (domain/form-spans rows 16)
        stub-reader (stub (r/ok expected))
        store-reader (store/->carto-form-spans
                      (fn [_ _] (mapv (fn [{:keys [qn line]}]
                                        {:tags ["carto" (str "qn:" qn)
                                                (str "line:" line)]})
                                      rows))
                      (constantly 16)
                      (constantly {:forms []}))]
    (conformance! stub-reader expected)
    (conformance! store-reader expected)
    (conformance! (store/->carto-form-spans
                   (constantly []) (constantly 0)
                   (constantly {:forms []})) [])
    (is (= :git-area/spans-unavailable
           (:error (port/spans-of (store/->carto-form-spans
                                   (constantly nil) (constantly 16)
                                   (constantly {:forms []}))
                                  "fixture" "/fixture/x.clj"))))
    (is (= :git-area/spans-unavailable
           (:error (port/spans-of (store/->carto-form-spans
                                   (constantly []) (constantly 16)
                                   (constantly {:forms [{:name "x"}]}))
                                  "fixture" "/fixture/x.clj"))))))

(deftest linked-worktree-queries-inherit-only-identical-files
  (let [worktree (java.io.File. root "src/hive_carto/git/area.clj")
        absolute (.getAbsolutePath worktree)
        inherited (atom [])
        scoped (:ok (scope/canonical root))
        rows (store/query-file scoped absolute
                               (fn [pid file]
                                 (swap! inherited conj [pid file])
                                 [{:tags ["carto" "qn:example/first" "line:4"]}]))]
    (is (= 1 (count rows)))
    (is (= 1 (count @inherited)))
    (is (= [scoped absolute] (first @inherited)))))

(deftest facade-uses-derived-scope
  (let [reader (stub (r/ok spans))
        input (diff [{:change/status :modified :change/path "src/x.clj"
                      :change/hunks [(hunk 8 4)]}])
        output (area/annotate-with reader input)]
    (is (= ["example/first" "example/second"]
           (get-in output [:diff/changes 0 :change/hunks 0 :hunk/forms])))
    (is (= (str (.normalize (.resolve (.toPath (java.io.File. root)) "src/x.clj")))
           (second (first @(:calls reader)))))
    (is (= (:ok (scope/canonical root)) (first (first @(:calls reader)))))
    (is (not (:diff/forms-unmeasured output)))))

(deftest boundary-never-silently-converts-failure-to-empty
  (let [input (diff [{:change/status :modified :change/path "src/x.clj"
                      :change/hunks [(hunk 8 4)]}])]
    (doseq [[reader reason] [[(stub (r/err :carto/unavailable)) :spans-unavailable]
                            [(stub (r/ok nil)) :invalid-spans]]]
      (let [output (area/annotate-with reader input)]
        (is (= true (get-in output [:diff/changes 0 :change/forms-unmeasured])))
        (is (= reason (get-in output [:diff/changes 0 :change/forms-reason])))
        (is (not (:diff/forms-unmeasured output)))
        (is (= (:change/hunks (first (:diff/changes input)))
               (:change/hunks (first (:diff/changes output)))))))
    (let [escaping (assoc-in input [:diff/changes 0 :change/path] "../escaped.clj")
          invalid (assoc-in input [:diff/changes 0 :change/hunks 0 :hunk/new :start] -1)]
      (is (= :invalid-path (get-in (area/annotate-with (stub (r/ok spans)) escaping)
                                   [:diff/changes 0 :change/forms-reason])))
      (is (= (assoc invalid :diff/forms-unmeasured true)
             (area/annotate-with (stub (r/ok spans)) invalid))))))

(deftest one-unmeasurable-change-does-not-hide-other-forms
  (let [reader (stub (r/ok spans))
        input (diff [{:change/status :modified :change/path "README.md"
                      :change/hunks [(hunk 1 1)]}
                     {:change/status :modified :change/path "src/x.clj"
                      :change/hunks [(hunk 10 1)]}])
        result (area/annotate-with reader input)]
    (is (= :not-indexed-language
           (get-in result [:diff/changes 0 :change/forms-reason])))
    (is (= true (get-in result [:diff/changes 0 :change/forms-unmeasured])))
    (is (not (contains? (get-in result [:diff/changes 0 :change/hunks 0]) :hunk/forms)))
    (is (= ["example/second"]
           (get-in result [:diff/changes 1 :change/hunks 0 :hunk/forms])))
    (is (not (:diff/forms-unmeasured result)))
    (is (= 1 (count @(:calls reader))))))

(deftest unavailable-index-does-not-hide-neighbour
  (let [input (diff [{:change/status :modified :change/path "src/stale.clj"
                      :change/hunks [(hunk 4 1)]}
                     {:change/status :modified :change/path "src/ready.clj"
                      :change/hunks [(hunk 10 1)]}])
        output (area/annotate-with (->PathFormSpans "stale.clj") input)]
    (is (= :spans-unavailable
           (get-in output [:diff/changes 0 :change/forms-reason])))
    (is (not (contains? (get-in output [:diff/changes 0 :change/hunks 0]) :hunk/forms)))
    (is (= ["example/second"]
           (get-in output [:diff/changes 1 :change/hunks 0 :hunk/forms])))
    (is (not (:diff/forms-unmeasured output)))))

(deftest deleted-file-needs-no-store
  (let [reader (stub (r/err :no-store))
        input (diff [{:change/status :deleted :change/path "src/gone.clj"
                      :change/hunks [(hunk 1 0)]}])]
    (is (= [] (get-in (area/annotate-with reader input)
                      [:diff/changes 0 :change/hunks 0 :hunk/forms])))
    (is (empty? @(:calls reader)))))
