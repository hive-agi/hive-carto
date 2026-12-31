(ns hive-carto.cartography.detectors.dead-code-in-file-test
  "hive-schemas quality report F1: the KG held no edge for a private fn called
   from its own file, so the detector reported it dead (coverage/load-namespaces,
   raster/coupled-generator, emit/synthesis-macro). A private def whose own
   source still references it is live, whatever the KG says."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.dead-code :as dead-code]))

(def ^:private src
  (str "(ns lib.core)\n"                                       ;; 1
       "(defn- used [x] (inc x))\n"                            ;; 2
       "(defn- orphan [x] (dec x))\n"                          ;; 3
       "(defn- mentioned-only-as-prefix [x] x)\n"              ;; 4
       "(defn- used-too [x] x)\n"                              ;; 5
       "(defn run [x] (used x) (orphan-ish x) (some-used-too x))\n"))

(def ^:private rows
  [{:qn "lib.core/used"   :file "src/lib/core.clj" :line 2 :type "defn-" :visibility "private"}
   {:qn "lib.core/orphan" :file "src/lib/core.clj" :line 3 :type "defn-" :visibility "private"}
   {:qn "lib.core/mentioned-only-as-prefix" :file "src/lib/core.clj" :line 4
    :type "defn-" :visibility "private"}
   {:qn "lib.core/used-too" :file "src/lib/core.clj" :line 5 :type "defn-" :visibility "private"}
   {:qn "lib.core/run" :file "src/lib/core.clj" :line 6 :type "defn" :visibility "public"}
   {:qn "lib.main/-main" :file "src/lib/main.clj" :line 1 :type "defn" :visibility "public"}])

(def ^:private blind-source
  "A KG that holds no call edge at all, as hive-schemas' did."
  (reify dead-code/DeadCodeEdgeSource
    (enumerate-forms [_ _] rows)
    (edge-maps [_ _ _] {:qn->callees {} :qn->callers {} :qn->implements {}})))

(defn- dead [read-source]
  (into #{} (map :qn) (dead-code/run-fn {:scope "lib"} blind-source read-source)))

(deftest private-fn-referenced-in-its-own-file-is-live
  (let [d (dead (constantly src))]
    (testing "KG has no edge, but the file calls it"
      (is (not (contains? d "lib.core/used"))))
    (testing "a name that only prefixes another symbol is not a reference"
      (is (contains? d "lib.core/orphan"))
      (is (contains? d "lib.core/mentioned-only-as-prefix")))
    (testing "a suffix match (some-used-too) is not a reference to used-too"
      (is (contains? d "lib.core/used-too")))))

(deftest unreadable-source-keeps-the-kg-verdict
  (is (contains? (dead (constantly nil)) "lib.core/used")))

(deftest in-file-reference-check-ignores-the-definition-line
  (is (false? (dead-code/referenced-in-own-file? "(defn- foo [x] x)\n" "foo" 1)))
  (is (true? (dead-code/referenced-in-own-file? "(defn- foo [x] x)\n(foo 1)\n" "foo" 1)))
  (is (true? (dead-code/referenced-in-own-file? "(defn- foo [x] x)\n(map #'foo xs)\n" "foo" 1)))
  (is (false? (dead-code/referenced-in-own-file? "(defn- foo [x] x)\n(other/foo 1)\n" "foo" 1))
      "a qualified call to another ns's foo is not ours")
  (is (false? (dead-code/referenced-in-own-file? "(defn- foo [x] x)\n{:foo 1}\n" "foo" 1))
      "a keyword is not a reference"))
