(ns hive-carto.artisan.carto.kernel.libspec-trifecta-test
  "Trifecta for kernel.libspec/spec->str: golden shapes, generative
   byte-equality against hive-shape.emit.ns-spec/spec->str, and the fallback
   boundary (inputs the fast path must refuse)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.artisan.carto.kernel.libspec :as libspec]
            [hive-shape.emit.ns-spec :as ns-spec]))

;; --- golden ------------------------------------------------------------------

(deftest golden-common-shapes
  (is (= "[hive-carto.foo.bar :as bar]" (libspec/spec->str {:ns "hive-carto.foo.bar" :as "bar"})))
  (is (= "[a.b :as b :refer [x y]]" (libspec/spec->str {:ns 'a.b :as 'b :refer '[x y]})))
  (is (= "[a.b :refer [x]]" (libspec/spec->str {:ns "a.b" :refer ["x"]})))
  (is (= "[a.b :refer :all]" (libspec/spec->str {:ns "a.b" :refer :all})))
  (is (= "[a.b]" (libspec/spec->str {:ns "a.b"})))
  (testing "same contract as spec->str: no alias defaulting, :rename not rendered"
    (is (= "[a.b :as x]" (libspec/spec->str {:ns "a.b" :as "x" :rename '{p q}})))))

;; --- generative equivalence --------------------------------------------------

(def ^:private gen-plain
  (gen/fmap (fn [[h t]] (apply str h t))
            (gen/tuple (gen/elements "abcxyz*-_!?<>=")
                       (gen/vector (gen/elements "abz09.-*!?'") 0 8))))

(def ^:private gen-hostile
  "Tokens the fast path must hand to hive-shape, mixed with plain ones."
  (gen/one-of [gen-plain
               (gen/elements ["a b" "x\"y" "1abc" ":k" "nil" "a/" "a//b" "#x" "a[b" "" "@a" "~x" "a;b" "a,b" "true"])
               gen/string-alphanumeric]))

(def ^:private gen-spec
  (gen/let [ns    gen-hostile
            as    (gen/one-of [(gen/return nil) gen-hostile (gen/fmap symbol gen-plain)])
            refer (gen/one-of [(gen/return nil) (gen/return :all) (gen/return [])
                               (gen/vector gen-hostile 0 4)
                               (gen/fmap #(mapv symbol %) (gen/vector gen-plain 1 3))])]
    (cond-> {:ns ns}
      as    (assoc :as as)
      refer (assoc :refer refer))))

(defspec fast-spec-str-equals-hive-shape 1000
  (prop/for-all [spec gen-spec]
    (= (ns-spec/spec->str spec) (libspec/spec->str spec))))

;; --- fallback boundary -------------------------------------------------------

(deftest width-boundary-matches-hive-shape
  (doseq [n (range 60 95)
          spec [{:ns (apply str (repeat n "a")) :as "b"}
                {:ns (apply str (repeat n "a"))}
                {:ns "a.b" :refer (mapv #(str "s" %) (range (quot n 3)))}]]
    (is (= (ns-spec/spec->str spec) (libspec/spec->str spec)) (pr-str spec))))

(deftest hostile-inputs-match-hive-shape-rescue
  (doseq [spec [{:ns "a b" :as "x"} {:ns "x\"y"} {:ns "a.b" :as "1x"}
                {:ns "a.b" :refer ["p q"]} {:ns "a.b" :refer #{"z"}} {:ns nil}]]
    (is (= (ns-spec/spec->str spec) (libspec/spec->str spec)) (pr-str spec))))
