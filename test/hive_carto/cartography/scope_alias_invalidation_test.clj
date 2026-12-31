;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.scope-alias-invalidation-test
  "A scan invalidates only the alias bucket of the project it scanned, and a
   cold bucket is refilled once for all concurrent readers."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.runtime.ports :as ports]))

(def ^:private universe ["alpha" "/x/alpha/y" "beta" "/x/beta/z"])

(defn- fixture-infer [p]
  (cond
    (and (string? p) (.contains ^String p "alpha")) "alpha"
    (and (string? p) (.contains ^String p "beta"))  "beta"
    :else                                            nil))

(def ^:private live-calls (atom 0))

(use-fixtures :each
  (fn [run]
    (reset! live-calls 0)
    (ports/with-ports {:kg/infer-scope        fixture-infer
                       :kg/resolve-project-id identity}
      (with-redefs [scope/live-scopes (fn [] (swap! live-calls inc) universe)]
        (scope/clear-alias-cache!)
        (try (run) (finally (scope/clear-alias-cache!)))))))

(deftest scan-invalidates-only-the-scanned-project
  (is (= ["/x/alpha/y" "alpha"] (sort (scope/alias-set "alpha"))))
  (is (= ["/x/beta/z" "beta"] (sort (scope/alias-set "beta"))))
  (is (= 2 @live-calls))
  (scope/invalidate-on-scan! "alpha")
  (testing "the other project's bucket stays warm"
    (scope/alias-set "beta")
    (is (= 2 @live-calls)))
  (testing "the scanned project's bucket refills"
    (is (= ["/x/alpha/y" "alpha"] (sort (scope/alias-set "alpha"))))
    (is (= 3 @live-calls))))

(deftest scan-with-unknown-project-drops-every-bucket
  (scope/alias-set "alpha")
  (scope/alias-set "beta")
  (is (= 2 (scope/invalidate-on-scan!)))
  (scope/invalidate-on-scan! nil)
  (scope/alias-set "beta")
  (is (= 3 @live-calls)))

(deftest cold-bucket-refills-once-for-concurrent-readers
  (let [gate (promise)]
    (with-redefs [scope/live-scopes (fn [] (swap! live-calls inc) @gate universe)]
      (let [readers (doall (for [_ (range 8)] (future (scope/alias-set "alpha"))))]
        (Thread/sleep 200)
        (deliver gate true)
        (is (every? #(= ["/x/alpha/y" "alpha"] (sort (deref % 5000 nil))) readers))
        (is (= 1 @live-calls) "one query served every concurrent reader")))))

(deftest invalidation-during-a-refill-is-not-overwritten
  (let [entered (promise)
        gate    (promise)]
    (with-redefs [scope/live-scopes (fn [] (swap! live-calls inc)
                                      (deliver entered true) @gate ["alpha"])]
      (let [reader (future (scope/alias-set "alpha"))]
        (is (deref entered 5000 false))
        (scope/invalidate-on-scan! "alpha")
        (deliver gate true)
        (is (= ["alpha"] (deref reader 5000 nil)) "the in-flight reader still gets its answer")))
    (testing "the bucket computed before the scan landed is not cached"
      (is (= ["/x/alpha/y" "alpha"] (sort (scope/alias-set "alpha"))))
      (is (= 2 @live-calls)))))
