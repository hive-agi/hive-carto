(ns hive-carto.artisan.carto.kernel.errors-test
  "ARTISAN-T6-V2, errors slice: the closed :carto/* taxonomy lives in the
   artisan kernel, and `hive-carto.carto-editing.errors` is a shim over the
   same vars and the same state."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.errors :as k]
            [hive-carto.carto-editing.errors :as legacy]))

(deftest the-kernel-owns-the-closed-taxonomy
  (is (k/carto-tag? :carto/no-carto))
  (is (not (k/carto-tag? :carto/not-a-tag)))
  (is (k/err? (k/carto-err :carto/query-failed {:message "m"})))
  (is (k/ok? (k/carto-ok 1)))
  (is (thrown? clojure.lang.ExceptionInfo (k/carto-err :carto/not-a-tag))
      "an unknown tag is refused, so the taxonomy stays closed"))

(deftest the-legacy-namespace-re-exports-every-kernel-var
  (is (= (set (keys (ns-publics 'hive-carto.artisan.carto.kernel.errors)))
         (set (keys (ns-publics 'hive-carto.carto-editing.errors))))
      "a caller of the legacy name finds every var the kernel declares"))

(deftest the-shim-holds-no-state-of-its-own
  (testing "one taxonomy value and one status atom"
    (is (= k/CartoError legacy/CartoError))
    (is (identical? k/last-results legacy/last-results)))
  (testing "a Result built through either name is read by the other"
    (let [r (legacy/carto-err :carto/no-carto)]
      (is (= (k/carto-err :carto/no-carto) r))
      (is (= r (k/result-of (legacy/attach-result [1 2] r))))
      (is (= r (legacy/result-of (k/attach-result [1 2] r))))))
  (testing "a stage recorded through the shim is in the kernel's snapshot"
    (k/reset-last-results!)
    (legacy/record-result! ::stage (legacy/carto-ok 1))
    (is (contains? (k/snapshot) ::stage))
    (legacy/reset-last-results!)
    (is (= {} (k/snapshot))))
  (testing "a per-run capture through the shim sees kernel recordings"
    (let [{:keys [value results]}
          (legacy/capture-run-results
           #(do (k/record-result! ::run (k/carto-ok 2)) :done))]
      (is (= :done value))
      (is (= [::run] (mapv first results))))
    (k/reset-last-results!)))
