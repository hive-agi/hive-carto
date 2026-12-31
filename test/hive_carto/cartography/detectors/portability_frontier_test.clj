(ns hive-carto.cartography.detectors.portability-frontier-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.portability-frontier :as pf]
            [hive-carto.cartography.detectors.core :as core]))

;; ---------------------------------------------------------------- interop

(deftest pure-clojure-has-no-blockers
  (is (= #{} (pf/interop-blockers "(defn add [a b] (+ a b))")))
  (is (= #{} (pf/interop-blockers "(defn f [xs] (map inc (filter even? xs)))")))
  (is (= #{} (pf/interop-blockers ""))))

(deftest a-method-call-is-a-blocker
  (is (contains? (pf/interop-blockers "(defn f [x] (.getName x))") :method-call)))

(deftest a-static-call-is-a-blocker
  (is (contains? (pf/interop-blockers "(defn f [s] (Integer/parseInt s))") :static-call))
  (is (contains? (pf/interop-blockers "(defn f [] (System/currentTimeMillis))") :static-call)))

(deftest a-fully-qualified-class-is-still-host-interop
  (testing "a lowercase package prefix must not hide the class"
    (is (contains? (pf/interop-blockers "(defn f [s] (java.time.Instant/parse s))")
                   :static-call))
    (is (contains? (pf/interop-blockers "(defn- g ^java.time.Instant [s] s)")
                   :type-hint))
    (is (contains? (pf/interop-blockers "(defn h [] (java.util.UUID/randomUUID))")
                   :static-call))))

(deftest a-primitive-array-hint-is-host-interop
  (is (contains? (pf/interop-blockers "(defn f ^bytes [x] x)") :type-hint))
  (is (contains? (pf/interop-blockers "(defn f [^bytes bs] bs)") :type-hint)))

(deftest a-portable-clojure-ns-call-is-not-a-static-call
  (testing "clojure.string/join has no uppercase segment, so it is not a class"
    (is (= #{} (pf/interop-blockers "(defn f [xs] (clojure.string/join \",\" xs))")))
    (is (= #{} (pf/interop-blockers "(defn f [m] (clojure.set/union m #{1}))")))))

(deftest state-effects-are-caught-from-source
  (testing "carto records no clojure.core edges, so a graph walk cannot see these"
    (is (contains? (pf/effect-blockers "(defn f [] (swap! a assoc :k 1))") :state))
    (is (contains? (pf/effect-blockers "(defn f [] (reset! a 1))") :state))
    (is (contains? (pf/effect-blockers "(defn f [] (atom {}))") :state))))

(deftest io-effects-are-caught-from-source
  (is (contains? (pf/effect-blockers "(defn f [p] (slurp p))") :io))
  (is (contains? (pf/effect-blockers "(defn f [p v] (spit p v))") :io))
  (is (contains? (pf/effect-blockers "(defn f [x] (println x))") :io)))

(deftest pure-source-has-no-effects
  (is (= #{} (pf/effect-blockers "(defn add [a b] (+ a b))")))
  (is (= #{} (pf/effect-blockers "(defn f [xs] (reduce conj [] xs))")))
  (is (= #{} (pf/effect-blockers "")))
  (testing "a name that merely contains a root is not a root"
    (is (= #{} (pf/effect-blockers "(defn f [] (my-swap!-helper 1))")))))

(deftest a-constructor-is-a-blocker
  (is (contains? (pf/interop-blockers "(defn f [] (java.util.Date.))") :constructor))
  (is (contains? (pf/interop-blockers "(defn f [] (new java.util.Date))") :new)))

(deftest a-type-hint-is-a-blocker
  (is (contains? (pf/interop-blockers "(defn f [^String s] (count s))") :type-hint)))

(deftest proxy-and-field-mutation-are-blockers
  (is (contains? (pf/interop-blockers "(proxy [Object] [] (toString [] \"x\"))") :proxy))
  (is (contains? (pf/interop-blockers "(set! (.-x o) 1)") :set-field)))

(deftest a-dotted-clojure-name-is-not-a-method-call
  (testing "clojure.string/join must not read as interop"
    (is (= #{} (pf/interop-blockers "(defn f [xs] (clojure.string/join \",\" xs))")))))

;; ---------------------------------------------------------------- closure

(def ^:private idx
  {"a/one" #{"a/two" "a/three"}
   "a/two" #{"a/four"}
   "a/three" #{}
   "a/four" #{}
   "a/loop-a" #{"a/loop-b"}
   "a/loop-b" #{"a/loop-a"}})

(deftest closure-is-transitive-and-excludes-the-root
  (is (= #{"a/two" "a/three" "a/four"} (pf/closure idx "a/one")))
  (is (= #{"a/four"} (pf/closure idx "a/two")))
  (is (= #{} (pf/closure idx "a/three"))))

(deftest closure-terminates-on-a-cycle
  (is (= #{"a/loop-a" "a/loop-b"} (pf/closure idx "a/loop-a"))))

(deftest a-callee-in-clojure-core-does-not-break-closure
  (is (pf/portable-callee? #{} "clojure.core/map"))
  (is (pf/portable-callee? #{} "clojure.string/join"))
  (is (not (pf/portable-callee? #{} "java.util.Date/new")))
  (is (pf/portable-callee? #{"my/fn"} "my/fn")))

;; ---------------------------------------------------------------- classify

(defn- verdict [overrides]
  (pf/classify (merge {:qn "a/one"
                       :callee-idx idx
                       :effect-map {}
                       :interop-map {}
                       :in-scope (set (keys idx))}
                      overrides)))

(deftest a-pure-closed-form-is-portable
  (let [v (verdict {})]
    (is (:portable? v))
    (is (= #{} (:blockers v)))
    (is (= 3 (:closure-size v)))))

(deftest an-effectful-form-is-not-portable
  (is (= #{:effectful} (:blockers (verdict {:effect-map {"a/one" {:effects #{:io}}}})))))

(deftest a-form-with-interop-is-not-portable
  (is (= #{:method-call}
         (:blockers (verdict {:interop-map {"a/one" {:interop #{:method-call}}}})))))

(deftest a-source-level-effect-is-not-portable
  (testing "the criterion must hold even when the call graph shows nothing"
    (is (= #{:effectful}
           (:blockers (verdict {:interop-map {"a/one" {:effects #{:state}}}}))))))

(deftest an-impure-dependency-taints-the-kernel
  (testing "closure membership is what makes a rename safe, so a tainted callee disqualifies its caller"
    (is (= #{:impure-closure}
           (:blockers (verdict {:effect-map {"a/four" {:effects #{:state}}}}))))
    (is (= #{:impure-closure}
           (:blockers (verdict {:interop-map {"a/four" {:interop #{:static-call}}}}))))
    (is (= #{:impure-closure}
           (:blockers (verdict {:interop-map {"a/four" {:effects #{:io}}}}))))))

(deftest a-callee-outside-the-universe-breaks-closure
  (is (= #{:foreign-callee}
         (:blockers (verdict {:in-scope #{"a/one" "a/two" "a/three"}})))))

(deftest blockers-accumulate
  (let [v (verdict {:effect-map {"a/one" {:effects #{:io}}}
                    :interop-map {"a/one" {:interop #{:method-call}}}
                    :in-scope #{"a/one"}})]
    (is (false? (:portable? v)))
    (is (= #{:effectful :method-call :foreign-callee} (:blockers v)))))

(deftest a-leaf-is-portable-with-an-empty-closure
  (let [v (verdict {:qn "a/three"})]
    (is (:portable? v))
    (is (zero? (:closure-size v)))))

;; ---------------------------------------------------------------- rows

(deftest only-kernels-are-emitted-widest-first
  (let [rows [{:qn "a/small" :file "f.clj" :line 1}
              {:qn "a/big" :file "f.clj" :line 10}
              {:qn "a/blocked" :file "f.clj" :line 20}]
        verdicts {"a/small" {:qn "a/small" :portable? true :blockers #{} :closure-size 1}
                  "a/big" {:qn "a/big" :portable? true :blockers #{} :closure-size 9}
                  "a/blocked" {:qn "a/blocked" :portable? false
                               :blockers #{:method-call} :closure-size 40}}]
    (testing "the default surface is kernels only, widest interior first"
      (is (= ["a/big" "a/small"] (mapv :qn (pf/rows->candidates rows verdicts)))))
    (testing "the diagnostic view keeps the refused forms and their blockers"
      (let [out (pf/rows->candidates rows verdicts true)]
        (is (= ["a/big" "a/small" "a/blocked"] (mapv :qn out)))
        (is (= #{:method-call} (:blockers (last out))))))))

(deftest a-row-with-no-verdict-is-dropped
  (is (= [] (pf/rows->candidates [{:qn "a/x" :file "f" :line 1}] {}))))

(deftest the-reason-names-the-blockers
  (is (= "Portable kernel: closed over 3 callee(s)"
         (pf/format-reason {:portable? true :blockers #{} :closure-size 3})))
  (is (= "Not portable: effectful,method-call (closure 2)"
         (pf/format-reason {:portable? false
                            :blockers #{:method-call :effectful}
                            :closure-size 2}))))

;; ---------------------------------------------------------------- spans

(deftest spans-run-to-the-line-before-the-next-form
  (is (= {"a/one" [1 9] "a/two" [10 20]}
         (pf/form-spans [{:qn "a/two" :line 10} {:qn "a/one" :line 1}] 20))))

(deftest a-scan-attributes-blockers-to-the-right-form
  (let [lines ["(defn one [a] (+ a 1))"
               ""
               "(defn two [x] (.getName x))"
               ""
               "(defn three [] (swap! s inc))"]
        rows [{:qn "a/one" :line 1} {:qn "a/two" :line 3} {:qn "a/three" :line 5}]
        scanned (pf/scan-source lines rows)]
    (is (= #{} (:interop (get scanned "a/one"))))
    (is (= #{} (:effects (get scanned "a/one"))))
    (is (contains? (:interop (get scanned "a/two")) :method-call))
    (is (contains? (:effects (get scanned "a/three")) :state))))

(deftest run-fn-returns-a-vector-on-a-blank-scope
  (is (= [] (pf/run-fn {})))
  (is (= [] (pf/run-fn {:scope "   "}))))

(deftest test-source-discriminates-a-test-root-from-a-src-root
  (testing "a test root, at any depth, and the plural spelling"
    (is (pf/test-source? "/r/p/test/hive_carto/foo_test.clj"))
    (is (pf/test-source? "test/foo.clj"))
    (is (pf/test-source? "/r/p/tests/foo.clj")))
  (testing "a segment that merely CONTAINS test is not a test root"
    (is (not (pf/test-source? "/r/p/src/hive_carto/foo.clj")))
    (is (not (pf/test-source? "/r/p/src/latest/foo.clj")))
    (is (not (pf/test-source? "/r/p/src/contest/foo.clj"))))
  (testing "absence of a path is not evidence of a test"
    (is (not (pf/test-source? nil)))))

(deftest kernel-candidate-is-the-admission-rule-and-needs-no-store
  (let [src    {:qn "a/f"  :type "defn"      :file "/r/src/a.clj"}
        priv   {:qn "a/g"  :type "defn-"     :file "/r/src/a.clj"}
        d      {:qn "a/h"  :type "def"       :file "/r/src/a.clj"}
        rec    {:qn "a/R"  :type "defrecord" :file "/r/src/a.clj"}
        dt     {:qn "t/t1" :type "deftest"   :file "/r/test/t.clj"}
        helper {:qn "t/h"  :type "defn"      :file "/r/test/t.clj"}
        nofile {:qn "x/n"  :type "defn"      :file nil}]
    (testing "only the DECLARED form types — code-only? keeps def/defrecord/deftest"
      (is (pf/kernel-candidate? false src))
      (is (pf/kernel-candidate? false priv))
      (is (not (pf/kernel-candidate? false d)))
      (is (not (pf/kernel-candidate? false rec)))
      (is (not (pf/kernel-candidate? false dt))))
    (testing "a helper defn under a test root is noise one level down"
      (is (not (pf/kernel-candidate? false helper)))
      (is (pf/kernel-candidate? true helper)))
    (testing ":include-tests widens the PATH gate, never the TYPE gate"
      (is (not (pf/kernel-candidate? true dt))))
    (testing "a row with no file is judged on type alone"
      (is (pf/kernel-candidate? false nofile)))))

(deftest enumerate-rows-applies-the-rule-over-the-injected-read
  (let [rows [{:qn "a/f"  :type "defn"    :file "/r/src/a.clj"}
              {:qn "t/t1" :type "deftest" :file "/r/test/t.clj"}
              {:qn "t/h"  :type "defn"    :file "/r/test/t.clj"}]
        run  (fn [include-tests?]
               (mapv :qn (#'pf/enumerate-rows "some-scope" include-tests?
                                              (fn [_scope] rows))))]
    (testing "the seam supplies rows, so no namespace has to be redefined"
      (is (= ["a/f"] (run false)))
      (is (= ["a/f" "t/h"] (run true))))
    (testing "a failing read degrades to an empty vec rather than throwing"
      (is (= [] (#'pf/enumerate-rows "some-scope" false
                                     (fn [_] (throw (ex-info "store down" {})))))))))

(deftest the-footprint-declares-the-very-set-the-detector-enforces
  (testing "ONE definition, not two that happen to agree today"
    (is (identical? pf/kernel-form-types
                    (:form-types (core/detector-footprint :portability-frontier)))))
  (testing "every param run-fn honors is declared, because cache-key projects
            params THROUGH :params-keys — an honored-but-undeclared param makes
            two different calls collide on one cache entry"
    (let [pkeys (:params-keys (core/detector-footprint :portability-frontier))]
      (is (contains? pkeys :include-tests))
      (is (contains? pkeys :include-blocked)))
    (let [k (fn [p] (core/cache-key :portability-frontier p))]
      (is (not= (k {:scope "s"}) (k {:scope "s" :include-tests true})))
      (is (not= (k {:scope "s"}) (k {:scope "s" :include-blocked true}))))))
