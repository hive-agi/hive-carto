(ns hive-carto.artisan.action-algebra.rename-coverage-test
  "A rename plan diffs the known callers against the call sites its patch
   rewrites. A known caller left unrewritten is a :coverage-gap and a blocking
   behavior-preserved violation, never a silent `reversible? true`.
   an earlier bug report. Pure: literal ctx maps."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.action-algebra.core :as core]
            [hive-carto.artisan.action-algebra.law :as law]
            [hive-carto.artisan.carto.kernel.patch :as patch]))

(def ^:private qn "app.core/foo")

(def ^:private rn
  (action/action :action/rename-symbol {:qn qn :new-name "bar"}))

(defn- rename-patch
  "A rename patch that rewrites exactly `qns`."
  [& qns]
  (apply patch/concat-patch
         (map #(patch/carto-patch :patch/replace-form {:qn % :new-body "(defn bar [] 1)"})
              qns)))

(defn- ctx [callers & rewritten]
  {:callers {qn callers}
   :lowered {qn (apply rename-patch rewritten)}})

(defn- coverage-blocks [law-res]
  (filter #(= :rename/coverage-gap (:violation/kind %)) (:blocking law-res)))

(deftest every-known-caller-rewritten-is-no-gap
  (let [c (ctx #{"app.a/use" "app.b/use"} qn "app.a/use" "app.b/use")]
    (testing "law: nothing blocks"
      (let [res (law/check (assoc c :action rn))]
        (is (:ok? res))
        (is (empty? (coverage-blocks res)))))
    (testing "plan: ok, no :coverage-gap"
      (let [res (core/plan rn c)]
        (is (r/ok? res) (pr-str res))
        (is (nil? (:coverage-gap (:ok res))))
        (is (= 3 (get-in res [:ok :consequence :op-count])))))))

(deftest an-unrewritten-known-caller-is-a-blocking-gap
  (let [c (ctx #{"app.a/use" "app.b/use"} qn "app.a/use")]
    (testing "law: one blocking coverage violation naming the missed caller"
      (let [res    (law/check (assoc c :action rn))
            [v :as blocks] (coverage-blocks res)]
        (is (false? (:ok? res)))
        (is (= 1 (count blocks)))
        (is (= :critical (:law/severity v)))
        (is (= action/law-behavior-preserved (:law/id v)))
        (is (= #{"app.b/use"} (get-in v [:violation/anchor :coverage-gap :missing])))))
    (testing "plan: refused as a law violation carrying :coverage-gap"
      (let [res (core/plan rn c)]
        (is (r/err? res))
        (is (= :law-violation (:error res)))
        (is (= {:known     #{"app.a/use" "app.b/use"}
                :rewritten #{"app.a/use"}
                :missing   #{"app.b/use"}}
               (:coverage-gap res)))))
    (testing "the zero-of-one dogfood case: nothing but the def rewritten"
      (let [res (core/plan rn (ctx #{"app.a/use"} qn))]
        (is (r/err? res))
        (is (= #{"app.a/use"} (get-in res [:coverage-gap :missing])))))))

(deftest unknown-callers-or-no-patch-prove-nothing
  (testing "no :callers fact -> no gap claimed (no false positive)"
    (is (empty? (coverage-blocks
                 (law/check {:action rn :lowered {qn (rename-patch qn)}})))))
  (testing "no lowered patch -> nothing to diff"
    (is (empty? (coverage-blocks
                 (law/check {:action rn :callers {qn #{"app.a/use"}}})))))
  (testing "a recursive self-call is not a missed caller"
    (is (empty? (coverage-blocks
                 (law/check (assoc (ctx #{qn} qn) :action rn)))))))
