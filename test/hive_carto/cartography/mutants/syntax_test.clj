(ns hive-carto.cartography.mutants.syntax-test
  "Code-location walk over protocol implementation forms: every arity of a
   method spec contributes its body, never its params vector."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.mutants.syntax :as sx]
            [rewrite-clj.zip :as z]))

(defn- code-strings
  "Set of the source strings of every code location of `src`."
  [src]
  (set (map z/string (sx/code-locs (z/of-string* src {:track-position? true})))))

(def ^:private impl-cases
  "[label source code-strings-present non-code-strings-absent] rows."
  [["extend-type, single arity"
    "(extend-type String P (m [x] (inc x)))"
    #{"(inc x)"}
    #{"[x]"}]
   ["extend-type, multi arity"
    "(extend-type String P (m ([x] (inc x)) ([x y] (+ x y))))"
    #{"(inc x)" "(+ x y)"}
    #{"[x]" "[x y]" "([x] (inc x))" "([x y] (+ x y))"}]
   ["extend-protocol, multi arity"
    "(extend-protocol P String (m ([x] (inc x)) ([x y] (+ x y))) nil (m [x] (dec x)))"
    #{"(inc x)" "(+ x y)" "(dec x)"}
    #{"[x]" "[x y]" "([x] (inc x))" "([x y] (+ x y))"}]
   ["reify, single arity"
    "(reify P (m [_ x] (dec x)))"
    #{"(dec x)"}
    #{"[_ x]"}]
   ["reify, multi arity"
    "(reify P (m ([_] (dec 0)) ([_ x] (dec x))))"
    #{"(dec 0)" "(dec x)"}
    #{"[_]" "[_ x]" "([_] (dec 0))" "([_ x] (dec x))"}]
   ["defrecord, multi arity"
    "(defrecord R [a] P (m ([_] (inc a)) ([_ x] (+ a x))))"
    #{"(inc a)" "(+ a x)"}
    #{"[a]" "[_]" "[_ x]" "([_] (inc a))" "([_ x] (+ a x))"}]
   ["reify, type-hinted params"
    "(reify P (m ^long [_] (inc 1)))"
    #{"(inc 1)"}
    #{"[_]" "^long [_]"}]
   ["reify, stacked metadata on params"
    "(reify P (m ^:x ^long [_] (inc 2)))"
    #{"(inc 2)"}
    #{"[_]" "^long [_]" "^:x ^long [_]"}]
   ["deftype, single and multi arity"
    "(deftype T [a] P (m [_] (inc a)) Q (n ([_] (dec a)) ([_ x] (+ a x))))"
    #{"(inc a)" "(dec a)" "(+ a x)"}
    #{"[a]" "[_]" "[_ x]" "([_] (dec a))" "([_ x] (+ a x))"}]
   ["proxy, single and multi arity"
    "(proxy [Object] [] (hashCode [] (inc 3)) (equals ([o] (= o 4)) ([o p] (= o p))))"
    #{"(inc 3)" "(= o 4)" "(= o p)"}
    #{"[Object]" "[]" "[o]" "[o p]" "([o] (= o 4))" "([o p] (= o p))"}]
   ["proxy, ctor-arg vector is not a method spec"
    "(proxy [Object] [a (f 5) 6] (toString [] (str 7)))"
    #{"(str 7)"}
    #{"[a (f 5) 6]" "(f 5)" "5" "6"}]])

(deftest impl-method-bodies-cover-every-arity
  (doseq [[label src present absent] impl-cases]
    (testing label
      (let [cs (code-strings src)]
        (is (every? cs present) (str "missing code: " (vec (remove cs present))))
        (is (not-any? cs absent) (str "params read as code: " (vec (filter cs absent))))))))
