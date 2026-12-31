;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.dead-code-alias-test
  "Reverse-BFS reachability over the batched caller adjacency. Def-alias
   liveness (facade re-exports keep their target live) now rides inside the
   `:qn->callers` map — the batched edge fetch unions :depends-on + :def-alias
   before this BFS runs — so the traversal is a pure walk over that map."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.dead-code :as dead-code]))

(def ^:private reachable-from-entries?
  #'dead-code/reachable-from-entries?)

(deftest reverse-bfs-crosses-complete-def-alias-chain
  (testing "reachability follows a full re-export chain to an entry point"
    (let [qn->callers {"impl.core/run"    ["facade.inner/run"]
                       "facade.inner/run" ["facade.api/run"]
                       "facade.api/run"   ["app.main/-main"]}]
      (is (true? (reachable-from-entries? "impl.core/run"
                                          #{"app.main/-main"}
                                          qn->callers))))))

(deftest reverse-bfs-alias-cycle-terminates
  (testing "a caller cycle with no entry point terminates false (visited guard)"
    (let [qn->callers {"facade.a/run" ["facade.b/run"]
                       "facade.b/run" ["facade.a/run"]}]
      (is (false? (reachable-from-entries? "facade.a/run"
                                           #{"app.main/-main"}
                                           qn->callers))))))
