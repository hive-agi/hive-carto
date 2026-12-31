;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.cache-scope-root-test
  "CARTO-DETECT-POST-LAND-EMPTY: after a land
   a bare project-id can resolve to a different checkout than the one a cached
   answer was computed under. Rows carry absolute files under the old root,
   so a hit would be dropped whole as outside the new root. The cache key
   therefore names the root the scope resolves to."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.cache :as dcache]
            [hive-carto.cartography.detectors.core :as detectors]))

(def ^:private probe ::root-probe)

(deftest the-cache-key-names-the-scope-root
  (detectors/register! probe {:run-fn    (fn [_] [])
                              :footprint {:params-keys #{:scope}}})
  (try
    (let [scope  "post-land-scope"
          params {:scope scope}
          key-at (fn [root] (dcache/build-cache-key probe scope params (constantly root)))]
      (testing "the same root keys the same entry"
        (is (= (key-at "/ws/main") (key-at "/ws/main"))))
      (testing "a scope that moved from a worktree to the main checkout keys a new entry"
        (is (not= (key-at "/ws/.worktrees/feat") (key-at "/ws/main"))))
      (testing "a root that cannot be resolved keys its own entry and never throws"
        (is (not= (key-at nil) (key-at "/ws/main")))
        (is (= (key-at nil)
               (dcache/build-cache-key probe scope params
                                       (fn [_] (throw (ex-info "no root" {}))))))))
    (finally (detectors/unregister! probe))))
