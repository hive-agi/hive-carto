(ns hive-carto.cartography.detectors.dead-code-library-test
  "CARTO-DEAD-CODE-LIBRARY-SCOPE: a library
   has no -main, gen-class, tool registration or addon. Its public vars ARE
   its entry points, consumed outside the scope, so none of them is dead.
   A private var nothing public reaches still is."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.dead-code :as dead-code]))

(defn- edge-source
  "A DeadCodeEdgeSource over fixed rows and a caller adjacency."
  [rows qn->callers qn->callees]
  (reify dead-code/DeadCodeEdgeSource
    (enumerate-forms [_ _] rows)
    (edge-maps [_ _ _] {:qn->callees qn->callees :qn->callers qn->callers :qn->implements {}})))

(def ^:private library-rows
  [{:qn "lib.core/parse"      :file "src/lib/core.clj" :line 3  :type "defn"  :visibility "public"}
   {:qn "lib.core/render"     :file "src/lib/core.clj" :line 9  :type "defn"  :visibility "public"}
   {:qn "lib.core/helper"     :file "src/lib/core.clj" :line 15 :type "defn-" :visibility "private"}
   {:qn "lib.core/orphan"     :file "src/lib/core.clj" :line 20 :type "defn-" :visibility "private"}
   {:qn "lib.core-test/parse-works" :file "test/lib/core_test.clj" :line 5
    :type "deftest" :visibility "public"}])

(def ^:private library-callers
  {"lib.core/helper" ["lib.core/parse"]
   "lib.core/parse"  ["lib.core-test/parse-works"]})

(defn- dead [rows callers callees]
  (into #{} (map :qn) (dead-code/run-fn {:scope "lib"} (edge-source rows callers callees))))

(deftest a-library-scope-reports-no-public-var-dead
  (let [d (dead library-rows library-callers {})]
    (testing "every public var is a root"
      (is (not (contains? d "lib.core/render")) "unreached by any test, but public API")
      (is (not (contains? d "lib.core/parse"))))
    (testing "what a public var reaches is live"
      (is (not (contains? d "lib.core/helper"))))
    (testing "a private var nothing reaches is still dead"
      (is (contains? d "lib.core/orphan")))))

(deftest an-application-scope-keeps-its-entry-points
  (let [rows (conj library-rows
                   {:qn "lib.main/-main" :file "src/lib/main.clj" :line 1
                    :type "defn" :visibility "public"})
        d    (dead rows (assoc library-callers "lib.core/parse" ["lib.main/-main"]) {})]
    (testing "with a -main, public surface unreached from it is still reported"
      (is (contains? d "lib.core/render"))
      (is (not (contains? d "lib.core/parse"))))))
