;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.test-paths-test
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.test-paths :as paths]))

(deftrifecta namespace-mapping
  paths/src-ns->test-ns
  {:cases [['hk.foo.bar 'hk.foo.bar-test]
           ['hive-carto.core 'hive-carto.core-test]]
   :gen (gen/fmap #(symbol (str "hk." %)) (gen/elements ["foo" "a-b" "nested.core"]))
   :pred (fn [v] (= "-test" (subs (str v) (- (count (str v)) 5))))
   :num-tests 40
   :mutations [["drops-suffix" (fn [_] 'hk.foo)]
               ["wrong-suffix" (fn [_] 'hk.foo-spec)]]
   :assert (fn []
             (is (= 'hk.foo.bar-test (paths/src-ns->test-ns 'hk.foo.bar)))
             (is (= 'hk.foo.bar (paths/test-ns->src-ns 'hk.foo.bar-test)))
             (is (thrown? clojure.lang.ExceptionInfo
                          (paths/test-ns->src-ns 'hk.foo.bar))))})

(deftrifecta path-mapping
  paths/src-path->test-path
  {:cases [["src/hk/foo_bar.clj" "test/hk/foo_bar_test.clj"]
           ["/work/src/hk/foo_bar.cljc" "/work/test/hk/foo_bar_test.cljc"]
           ["src/hk/foo.cljs" "test/hk/foo_test.cljs"]]
   :gen (gen/fmap #(str "/work/src/hk/" % ".clj")
                  (gen/elements ["foo_bar" "foo" "nested-name"]))
   :pred (fn [v] (and (.contains ^String v "/test/hk/")
                      (.endsWith ^String v "_test.clj")))
   :num-tests 40
   :mutations [["wrong-root" (fn [s] (str "src/" s))]
               ["wrong-suffix" (fn [s] (str s "_spec"))]]
   :assert (fn []
             (doseq [path ["src/hk/foo_bar.clj" "/work/src/hk/foo_bar.cljc"
                           "src/hk/foo.cljs"]]
               (is (= path (paths/test-path->src-path
                            (paths/src-path->test-path path)))))
             (is (thrown? clojure.lang.ExceptionInfo
                          (paths/test-path->src-path "test/hk/foo.clj"))))})
