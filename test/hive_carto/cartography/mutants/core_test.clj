(ns hive-carto.cartography.mutants.core-test
  "Mutant generator: per-operator expected sets, skip-list cases,
   equivalent-mutant drop, and the single-node / read-back property."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.carto-editing.read-back :as read-back]
            [hive-carto.cartography.mutants.core :as mc]
            [hive-carto.cartography.mutants.syntax :as sx]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [rewrite-clj.zip :as z]
            [hive-carto.cartography.form-qn :as form-qn]
            [hive-carto.cartography.mutants.operators :as ops]))

(defn- summary
  "[operator line col original replacement] rows of a mutant seq, as a set."
  [ms]
  (set (map (juxt :mutant/operator :mutant/line :mutant/col
                  :mutant/original :mutant/replacement)
            ms)))

(defn- mutants-of
  "The mutant vector of an ok `mc/mutants` Result; fails the test on an err."
  [src opts]
  (let [res (mc/mutants src opts)]
    (is (r/ok? res) (pr-str res))
    (:ok res)))

(defn- run
  "Mutants of `src` under the one operator `op`."
  [src op]
  (mutants-of src {:file "/t/a.clj" :operators [op]}))

(defn- root [src] (z/of-string* src {:track-position? true}))

(defn- mutated-node
  "[start end] position span of the single maximal node where `a` and `b`
   differ: descend while both are inner nodes of one tag and element count
   with exactly one differing element. nil when they do not differ."
  [a b]
  (loop [x (root a) y (root b)]
    (let [xs (sx/elements x) ys (sx/elements y)
          diff (when (and (= (z/tag x) (z/tag y)) (= (count xs) (count ys)) (seq xs))
                 (keep-indexed (fn [i [p q]] (when (not= (z/string p) (z/string q)) i))
                               (map vector xs ys)))]
      (cond
        (= (z/string x) (z/string y)) nil
        (= 1 (count diff)) (recur (nth xs (first diff)) (nth ys (first diff)))
        :else (z/position-span x)))))

(defn- within?
  "True when position `p` lies inside the [start end] span."
  [p [start end]]
  (and (>= (compare p start) 0) (neg? (compare p end))))

(def ^:private pilot-src
  "(ns acme.core\n  \"doc\"\n  (:require [malli.core :as m]))\n\n(m/=> f [:=> [:cat :int] :int])\n(defn f\n  \"Doc < here.\"\n  {:added \"1\"}\n  [x]\n  (if (< x 0) 0 (when (> x 10) (inc x) 1)))\n\n(defn- g\n  ([] (g 1))\n  ([n] (if-not (= n \"\") [n true] #{n})))\n\n(def m {:a 1 :b `(< 1 2)})\n\n(comment (< 1 2) (if true 1 0))\n")

(deftest flip-comparison-operator
  (is (= #{[:flip-comparison 1 15 "<" "<="]
           [:flip-comparison 1 23 ">=" ">"]
           [:flip-comparison 1 32 "=" "not="]
           [:flip-comparison 1 40 "not=" "="]
           [:flip-comparison 1 51 "clojure.core/<=" "<"]}
         (summary (run "(defn f [a] [(< a 1) (>= a 2) (= a 3) (not= a 4) (clojure.core/<= a 5) (str/< a)])"
                       :flip-comparison))))
  (testing "a comparison symbol in value position is not flipped"
    (is (empty? (run "(defn f [xs] (sort-by identity < xs))" :flip-comparison)))))

(deftest negate-if-test-operator
  (is (= #{[:negate-if-test 1 17 "(not (< x 0))" "(< x 0)"]
           [:negate-if-test 1 40 "x" "(not x)"]
           [:negate-if-test 1 53 "x" "(not x)"]}
         (summary (run "(defn f [x] (if (not (< x 0)) 1) (when x 2) (if-not x 3))" :negate-if-test)))))

(deftest swap-if-branches-operator
  (is (= #{[:swap-if-branches 1 13 "(if x :a :b)" "(if x :b :a)"]}
         (summary (run "(defn f [x] (if x :a :b) (if x :c) (when x :d :e))" :swap-if-branches)))))

(deftest replace-literal-operator
  (is (= #{[:replace-literal 1 13 "0" "1"] [:replace-literal 1 15 "1" "0"]
           [:replace-literal 1 17 "true" "false"] [:replace-literal 1 22 "false" "true"]
           [:replace-literal 1 28 "\"\"" "\"x\""] [:replace-literal 1 31 "\"x\"" "\"\""]}
         (summary (run "(defn f [] [0 1 true false \"\" \"x\" 2 nil \"y\" :k])" :replace-literal)))))

(deftest drop-when-body-operator
  (is (= #{[:drop-when-body 1 15 "(when x (prn x) 1)" "(when x nil)"]
           [:drop-when-body 1 46 "y" "nil"]}
         (summary (run "(defn f [x y] (when x (prn x) 1) (when-not y y))" :drop-when-body))))
  (testing "line/col name the mutated node, at-line/at-col the body form it focuses"
    (let [mt (first (run "(defn f [x y] (when x (prn x) 1))" :drop-when-body))]
      (is (= [1 15 1 23] ((juxt :mutant/line :mutant/col :mutant/at-line :mutant/at-col) mt))))))

(deftest return-nil-operator
  (is (= #{[:return-nil 1 17 "(inc x)" "nil"]}
         (summary (run "(defn f \"d\" [x] (inc x))" :return-nil))))
  (testing "a several-form body is replaced whole, focused on its first form"
    (is (= #{[:return-nil 1 1 "(defn f [x] (prn x) (inc x))" "(defn f [x] nil)"]}
           (summary (run "(defn f [x] (prn x) (inc x))" :return-nil)))))
  (testing "one mutant per arity"
    (is (= #{[:return-nil 1 13 "0" "nil"] [:return-nil 1 21 "(g)" "nil"]}
           (summary (run "(defn g ([] 0) ([y] (g)))" :return-nil)))))
  (testing "a defn already returning nil yields no mutant"
    (is (empty? (run "(defn h [] nil)" :return-nil)))))

(deftest remove-coll-element-operator
  (is (= #{[:remove-coll-element 1 13 "[:a :b]" "[:b]"]
           [:remove-coll-element 1 13 "[:a :b]" "[:a]"]
           [:remove-coll-element 1 21 "#{:c}" "#{}"]
           [:remove-coll-element 1 27 "{:d 1 :e 2}" "{:e 2}"]
           [:remove-coll-element 1 27 "{:d 1 :e 2}" "{:d 1}"]}
         (summary (remove #(= "[[:a :b] #{:c} {:d 1 :e 2}]" (:mutant/original %))
                          (run "(defn f [] [[:a :b] #{:c} {:d 1 :e 2}])" :remove-coll-element)))))
  (is (= 3 (count (filter #(= "[[:a :b] #{:c} {:d 1 :e 2}]" (:mutant/original %))
                          (run "(defn f [] [[:a :b] #{:c} {:d 1 :e 2}])" :remove-coll-element))))
      "the outer vector loses each of its three elements in turn")
  (testing "params vectors are not collection literals"
    (is (empty? (run "(defn f [a b] a)" :remove-coll-element)))))

(deftest equivalent-mutants-are-dropped
  (testing "swapping identical branches changes nothing"
    (is (empty? (run "(defn f [x] (if x 1 1))" :swap-if-branches))))
  (testing "a mutant whose source does not read back is dropped: either literal
            swap inside #{0 1} makes a duplicate set key"
    (is (= #{[:replace-literal 1 19 "0" "1"]}
           (summary (run "(defn f [] #{0 1} 0)" :replace-literal)))))
  (testing "only readable sources survive"
    (is (every? #(r/ok? (read-back/read-source (:mutant/source %)))
                (mutants-of "(defn f [] #{0 1} {0 :a 1 :b})" {})))))

(deftest mutant-values-conform-to-the-contract
  (let [ms (mutants-of pilot-src {:file "/t/acme/core.clj"})]
    (is (seq ms))
    (is (every? #(m/validate mc/Mutant %) ms))
    (is (m/validate mc/MutantReport (mc/report ms)))
    (is (every? #(= "/t/acme/core.clj" (:mutant/file %)) ms))
    (is (every? #(= 'acme.core (:mutant/ns %)) ms))
    (is (= (count ms) (count (set (map :mutant/id ms)))) "ids are unique")))

(deftest every-mutant-is-one-readable-node-edit
  (doseq [mt (mutants-of pilot-src {:file "/t/acme/core.clj"})]
    (testing (:mutant/id mt)
      (is (r/ok? (read-back/read-source (:mutant/source mt))))
      (is (not= pilot-src (:mutant/source mt)))
      (let [span (mutated-node pilot-src (:mutant/source mt))]
        (is (within? [(:mutant/line mt) (:mutant/col mt)] span)
            "the file differs in one node, and line/col lies in it")
        (is (within? [(:mutant/at-line mt) (:mutant/at-col mt)] span)
            "the focus position lies in the mutated node"))
      (is (some #{(:mutant/qn mt)}
                (vals (form-qn/top-level-qns (:mutant/source mt))))
          "the mutated file still holds a form of the mutant's qn"))))

(deftest skip-list
  (testing "ns form, comment forms, quoted and syntax-quoted data, docstrings,
            attr and metadata maps and m/=> schemas yield no mutants"
    (let [ms (mutants-of pilot-src {})]
      (is (not-any? #(#{"acme.core/comment@19" "acme.core/ns@1"} (:mutant/qn %)) ms))
      (is (not-any? #(re-find #"=>" (:mutant/qn %)) ms))
      (is (not-any? #(= "acme.core/m" (:mutant/qn %)) (run pilot-src :flip-comparison)))
      (is (not-any? #(= 7 (:mutant/line %)) ms) "docstring line")
      (is (not-any? #(= 8 (:mutant/line %)) ms) "attr-map line")))
  (testing "metadata maps are not mutated, the form they annotate is"
    (is (= #{[:flip-comparison 1 27 "<" "<="]}
           (summary (run "(defn ^{:k (< 1 2)} f [] (< 1 2))" :flip-comparison)))))
  (testing "only the :clj branch of a reader conditional is mutated"
    (is (= #{[:flip-comparison 1 21 "<" "<="]}
           (summary (run "(defn f [] #?(:clj (< 1 2) :cljs (> 1 2)))" :flip-comparison)))))
  (testing "params and binding names are not code"
    (is (empty? (run "(defn f [= <] (let [> 1] >))" :flip-comparison)))))

(deftest binding-vectors-of-binding-macros-are-not-collections
  (testing "let-ok, go-loop and are bind names: their vectors are not literals"
    (is (empty? (run "(defn f [] (r/let-ok [x (g)] x) (go-loop [y 1] y) (are [a b] (= a b) 1 1))"
                     :remove-coll-element))))
  (testing "binding values are still code"
    (is (= #{[:replace-literal 1 23 "0" "1"]}
           (summary (run "(defn f [] (let-ok [x 0] x))" :replace-literal)))))
  (testing "the binding-head set is injectable"
    (is (= 2 (count (mutants-of "(defn f [] (my-let [x 2] x))"
                                {:operators [:remove-coll-element]}))))
    (is (empty? (mutants-of "(defn f [] (my-let [x 2] x))"
                            {:operators [:remove-coll-element]
                             :binding-heads (conj sx/default-binding-heads "my-let")})))))

(deftest operator-selection
  (testing "an unknown operator is an error Result naming the known ones"
    (let [res (mc/mutants "(defn f [] 1)" {:operators [:nope]})]
      (is (= :mutants/unknown-operator (:error res)))
      (is (= [:nope] (:unknown res)))
      (is (some #{:flip-comparison} (:known res)))))
  (testing "unparseable source is an error Result"
    (is (= :mutants/unparseable (:error (mc/mutants "(defn f [" {})))))
  (is (= 1 (count (mutants-of "(defn f [] (< 1 2) (> 1 2))" {:operators ["flip-comparison"] :limit 1}))))
  (is (= #{"a.b/g"}
         (set (map :mutant/qn (mutants-of "(ns a.b)\n(defn f [] (< 1 2))\n(defn g [] (> 1 2))"
                                          {:operators [":flip-comparison"] :qn "a.b/g"}))))))

(deftest a-file-without-ns-qualifies-names-under-user
  (is (= #{"user/g"}
         (set (map :mutant/qn (mutants-of "(defn f [] (< 1 2))\n(defn g [] (> 1 2))" {:qn "g"})))))
  (is (= #{"user/f" "user/g"}
         (set (map :mutant/qn (run "(defn f [] (< 1 2))\n(defn g [] (> 1 2))" :flip-comparison))))))

(deftest defmethod-qns-are-dispatch-qualified
  (let [src "(ns ext.core (:require [base.core :as base]))\n(defmethod base/run :carto [_] (< 1 2))\n(defmethod base/run :other [_] (< 1 2))\n"
        ms  (run src :flip-comparison)]
    (is (= #{"ext.core/run::carto" "ext.core/run::other"} (set (map :mutant/qn ms))))
    (is (= 2 (count (set (map :mutant/id ms)))))
    (is (= #{"ext.core/run::other"}
           (set (map :mutant/qn (mutants-of src {:operators [:flip-comparison]
                                                 :qn "ext.core/run::other"})))))))

(deftest operator-edit-constructor
  (let [loc (z/of-string "(a b)")]
    (is (= {:target loc :node :n} (ops/edit loc :n)))
    (is (= {:target loc :node :n :at :c} (ops/edit loc :n :c)))
    (is (= {:target loc :node :n} (ops/edit loc :n nil)) "a nil focus is absent"))
  (testing "return-nil reads defn headers the way the walk does"
    (is (= #{[:return-nil 1 28 "(inc x)" "nil"]}
           (summary (run "(defn f \"d\" {:added 1} [x] (inc x))" :return-nil))))))

(defn- originals
  "Set of :mutant/original strings of the mutants of `src` under `op`."
  [src op]
  (set (map :mutant/original (run src op))))

(deftest case-clauses
  (testing "case test constants are not code; the dispatch expr and results are"
    (is (= #{"1" "0"} (originals "(defn f [x] (case x 0 1 1 0))" :replace-literal))
        "only the result literals 1 and 0, never the test constants")
    (is (= 2 (count (run "(defn f [x] (case x 0 1 1 0))" :replace-literal))))
    (is (empty? (run "(defn f [x] (case x [0 1] :a :b))" :remove-coll-element))
        "a vector of test constants is not a collection literal")))

(deftest letfn-and-fn-bodies
  (testing "letfn binds fn names and params; only bodies are code"
    (is (= #{"0" "1"} (originals "(defn f [] (letfn [(g [a] 0)] (g 1)))" :replace-literal))
        "the letfn body 0 and the call argument 1")
    (is (empty? (run "(defn f [] (letfn [(g [a b] a)] g))" :remove-coll-element))))
  (testing "fn params, named or multi-arity, are not collection literals"
    (is (empty? (run "(defn f [] (fn g [a b] a) (fn ([] 1) ([x] x)) #(+ % 1))" :remove-coll-element)))
    (is (= #{"1"} (originals "(defn f [] (fn ([] 1) ([x] x)))" :replace-literal)))))

(deftest impl-and-defmethod-bodies
  (testing "defrecord/reify: fields and method params are not code, bodies are"
    (is (empty? (run "(defrecord R [a b] P (m [this x] x))" :remove-coll-element)))
    (is (= #{"0"} (originals "(defrecord R [a] P (m [this] 0))" :replace-literal)))
    (is (= #{"1"} (originals "(defn f [] (reify P (m [_ y] 1)))" :replace-literal))))
  (testing "defmethod: the dispatch value and params are not code"
    (is (= #{"1"} (originals "(defmethod run 0 [x] 1)" :replace-literal)))
    (is (empty? (run "(defmethod run [:a :b] [x y] x)" :remove-coll-element)))))

(deftest for-with-let-and-def-docstrings
  (testing "a :let vector inside for binds names; its values are code"
    (is (empty? (run "(defn f [xs] (for [x xs :let [y x]] y))" :remove-coll-element)))
    (is (= #{"0"} (originals "(defn f [xs] (for [x xs :let [y 0]] y))" :replace-literal))))
  (testing "a def docstring is not a literal to swap; the value is"
    (is (empty? (run "(def x \"\" 2)" :replace-literal)) "the docstring stays")
    (is (= #{"\"\""} (originals "(def x \"\")" :replace-literal))
        "a lone string is the value, not a docstring")))

(deftest quoted-and-splicing-reader-forms
  (testing "'x and '(...) are data"
    (is (empty? (run "(defn f [] 'x '(< 1 0) '[0 1])" :flip-comparison)))
    (is (empty? (run "(defn f [] '[0 1])" :remove-coll-element))))
  (testing "#?@ mutates only its :clj branch"
    (is (= #{"[0 1]"}
           (set (map :mutant/original
                     (remove #(= "[#?@(:clj [0 1] :cljs [2 3])]" (:mutant/original %))
                             (run "(defn f [] [#?@(:clj [0 1] :cljs [2 3])])" :remove-coll-element))))))))

(def ^:private body-snippets
  "Code fragments a generated defn body is assembled from."
  ["(if (< x 0) 0 1)" "(when (= x 1) (prn x) true)" "(if-not (> x 2) \"\" \"x\")"
   "[x 0 1]" "#{0 :k}" "{:a 1 :b false}" "(let [y (<= x 1)] (when y y))"
   "(case x 0 :z 1 :o nil)" "(for [i [0 1] :let [j (inc i)]] j)" "'(< 1 2)"
   "(r/let-ok [v (g x)] v)" "#?(:clj (>= x 0) :cljs false)" "(not= x \"\")"])

(def ^:private gen-source
  "Generator of a small namespace of 1-3 defns, each with 1-4 body forms."
  (gen/fmap (fn [bodies]
              (apply str "(ns gen.sample)\n"
                     (map-indexed (fn [i body]
                                    (str "\n(defn f" i "\n  \"Doc.\"\n  [x]\n  "
                                         (str/join "\n  " body) ")\n"))
                                  bodies)))
            (gen/vector (gen/vector (gen/elements body-snippets) 1 4) 1 3)))

(defspec every-generated-mutant-is-one-readable-node-edit 40
  (prop/for-all [src gen-source]
    (let [res (mc/mutants src {:file "/t/gen.clj"})
          ms  (:ok res)]
      (and (r/ok? res)
           (every? #(m/validate mc/Mutant %) ms)
           (= (count ms) (count (set (map :mutant/id ms))))
           (every? (fn [mt]
                     (let [span (mutated-node src (:mutant/source mt))
                           qns  (set (vals (form-qn/top-level-qns (:mutant/source mt))))]
                       (and (r/ok? (read-back/read-source (:mutant/source mt)))
                            (some? span)
                            (within? [(:mutant/line mt) (:mutant/col mt)] span)
                            (within? [(:mutant/at-line mt) (:mutant/at-col mt)] span)
                            (contains? qns (:mutant/qn mt)))))
                   ms)))))
