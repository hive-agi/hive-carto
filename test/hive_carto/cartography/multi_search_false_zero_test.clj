(ns hive-carto.cartography.multi-search-false-zero-test
  "A tag-leg read that ran out of budget, or whose store did not answer, returns
   no rows with an err Result in its metadata. multi-search must name that
   failure, not answer a clean zero.
   an earlier bug report (regex alternation answered 0 rows).
   Collectors are stubs."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.cartography.multi-search :as ms]))

(defn- collectors [tag-rows]
  {:tag-fn        (fn [_] tag-rows)
   :semantic-fn   (fn [_] [])
   :structural-fn (fn [_] [])
   :scope->dir-fn (fn [_] nil)
   :kg-rank-fn    (fn [_] {})})

(def ^:private budget-err
  (cerr/carto-err :carto/budget-exhausted {:stage :carto-search :budget-ms 60000}))

(def ^:private unanswered-err
  (cerr/carto-err :carto/query-failed
                  {:stage :carto-search :reason :store-unanswered
                   :message "the :carto store did not answer; the rows are incomplete"}))

(deftest an-exhausted-budget-is-an-error-not-a-zero
  (let [out (ms/multi-search {:scopes ["s"] :name-pattern "/^(a|b)$/"}
                             (collectors (cerr/attach-result [] budget-err)))]
    (is (zero? (:count out)))
    (testing "the failure is recorded against the tag leg"
      (is (= [:tag] (mapv :mode (:errors out))) (pr-str out))
      (is (re-find #"budget-exhausted after 60000 ms" (:reason (first (:errors out)))))
      (is (re-find #"NOT an answer" (:reason (first (:errors out))))))
    (is (= {:tag :errored} (:degraded out)))))

(deftest an-unanswered-store-is-an-error-not-a-zero
  (let [out (ms/multi-search {:scopes ["s"] :name-pattern "/^(a|b)$/"}
                             (collectors (cerr/attach-result [] unanswered-err)))]
    (is (= {:tag :errored} (:degraded out)))
    (is (re-find #"store did not answer" (:reason (first (:errors out)))))))

(deftest a-genuine-zero-stays-a-clean-zero
  (let [out (ms/multi-search {:scopes ["s"] :name-pattern "/^(a|b)$/"}
                             (collectors (cerr/attach-result [] (cerr/carto-ok {:count 0}))))]
    (is (zero? (:count out)))
    (is (empty? (:errors out)))
    (is (not (contains? out :degraded)))))

(deftest tag-leg-failure-reads-only-err-results
  (is (nil? (ms/tag-leg-failure [])))
  (is (nil? (ms/tag-leg-failure (cerr/attach-result [] (cerr/carto-ok 1)))))
  (is (string? (ms/tag-leg-failure (cerr/attach-result [] budget-err)))))

(deftest regex-alternation-matches-every-alternative
  (testing "the name-pattern leg itself handles /(a|b)/ — the zero was never the regex"
    (let [pred (first (#'search/name-pattern->pred "/^(try-resolve|resolve-fn)$/"))]
      (is (= :regex (search/name-pattern-mode "/^(try-resolve|resolve-fn)$/")))
      (is (true? (pred "try-resolve")))
      (is (true? (pred "resolve-fn")))
      (is (false? (pred "register!"))))))
