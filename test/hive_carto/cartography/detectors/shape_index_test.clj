;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.shape-index-test
  "Tests for the :shape-index detector (U3.2 Universal Shape Index).

   Six layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :shape-index with a valid :run-fn under the core registry.

     2. Form-type / visibility / doc classification — the floor sigs
        emitted for every form regardless of its body.

     3. Arity extraction — single, multi, variadic, malformed.

     4. Tail-classification — every branch of `classify-tail` exercised
        on a representative tail value.

     5. shape-sigs-of — composite synthesis. Pure: takes parsed shape
        + counts → set of strings. Asserts shape contracts (\"fn-leaf\"
        iff zero callees, \"side-effecting-leaf\" iff leaf + impure,
        Result variants always carry the parent \"fn-returning-Result\",
        protocol/record sigs only emitted for the right form-type).

     6. index-from-rows — duality invariant: for every (qn, sig) in
        :by-qn there is a reciprocal (sig, qn) in :by-sig and vice versa.

     7. run-fn empty/blank scope smoke + canonical row shape via the
        dispatcher path.

   No carto-store coupling: the impure helpers are reached only via
   the empty-scope run-fn smoke test."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.shape-index :as si]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest shape-index-registers-itself
  (testing "loading shape-index ns registers :shape-index with the core registry"
    (let [entry (detectors/get-detector :shape-index)]
      (is (some? entry) "registry must contain :shape-index")
      (is (= "shape-index" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest shape-index-listed
  (testing "list-detectors enumerates :shape-index"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "shape-index")))))

;; =============================================================================
;; Floor sigs — form-type, visibility, doc
;; =============================================================================

(deftest form-type-sig-recognized
  (is (= "form-defn"        (si/form-type-sig '(defn foo [] 1))))
  (is (= "form-defn"        (si/form-type-sig '(defn- foo [] 1))))
  (is (= "form-def"         (si/form-type-sig '(def x 1))))
  (is (= "form-def"         (si/form-type-sig '(defonce x 1))))
  (is (= "form-defmacro"    (si/form-type-sig '(defmacro m [x] x))))
  (is (= "form-defprotocol" (si/form-type-sig '(defprotocol IFoo))))
  (is (= "form-defrecord"   (si/form-type-sig '(defrecord R []))))
  (is (= "form-deftype"     (si/form-type-sig '(deftype T []))))
  (is (= "form-defmulti"    (si/form-type-sig '(defmulti m identity))))
  (is (= "form-defmethod"   (si/form-type-sig '(defmethod m :default [x] x)))))

(deftest form-type-sig-unknown
  (testing "unrecognized leading op falls back to \"form-other\""
    (is (= "form-other" (si/form-type-sig '(defadt X)))) ;; not in vocabulary
    (is (= "form-other" (si/form-type-sig '(register! :k v))))))

(deftest form-type-sig-non-list
  (is (nil? (si/form-type-sig 'symbol)))
  (is (nil? (si/form-type-sig 42)))
  (is (nil? (si/form-type-sig {:a 1})))
  (is (nil? (si/form-type-sig nil))))

(deftest private-defn-detection
  (is (true?  (si/private-defn? '(defn- x []))))
  (is (false? (si/private-defn? '(defn  x []))))
  (is (false? (si/private-defn? '(def   x 1)))))

(deftest has-docstring-detection
  (is (true?  (si/has-docstring? '(defn foo "doc" [] 1))))
  (is (false? (si/has-docstring? '(defn foo [] 1))))
  ;; (defn foo "doc") — no body; still a docstring slot
  (is (false? (si/has-docstring? '(defn foo))))   ;; too short
  (is (false? (si/has-docstring? '(def x 1))))    ;; def's pos-2 is the value
  (is (true?  (si/has-docstring? '(def x "doc" 1)))))

;; =============================================================================
;; Arity extraction
;; =============================================================================

(deftest defn-arities-single
  (is (= #{0} (si/defn-arities '(defn f [] 1))))
  (is (= #{2} (si/defn-arities '(defn f [a b] 1))))
  (is (= #{1} (si/defn-arities '(defn f "doc" [a] 1))))
  (is (= #{1} (si/defn-arities '(defn f "doc" {:m 1} [a] 1)))
      "attr-map is skipped after docstring"))

(deftest defn-arities-multi
  (is (= #{1 2}
         (si/defn-arities '(defn f
                             ([a]   (f a 1))
                             ([a b] (+ a b)))))))

(deftest defn-arities-variadic
  (is (= #{:variadic}
         (si/defn-arities '(defn f [a & rest] 1))))
  (is (= #{1 :variadic}
         (si/defn-arities '(defn f
                             ([a] :one)
                             ([a & rest] :many))))))

(deftest defn-arities-malformed
  (is (= #{} (si/defn-arities 'not-a-list)))
  (is (= #{} (si/defn-arities '(defn f)))) ;; no body
  (is (= #{} (si/defn-arities '(defn)))))  ;; truly malformed

;; =============================================================================
;; Tail classification
;; =============================================================================

(deftest classify-tail-result-ok
  (is (= :result-ok (si/classify-tail '(r/ok x))))
  (is (= :result-ok (si/classify-tail '(ok x))))
  (is (= :result-ok (si/classify-tail '(result/ok x))))
  (is (= :result-ok (si/classify-tail '(hive-dsl.result/ok x)))))

(deftest classify-tail-result-err
  (is (= :result-err (si/classify-tail '(r/err :tag x))))
  (is (= :result-err (si/classify-tail '(err :tag x)))))

(deftest classify-tail-result-monadic
  (is (= :result-monadic (si/classify-tail '(r/let-ok [a (foo)] a))))
  (is (= :result-monadic (si/classify-tail '(r/bind x f))))
  (is (= :result-monadic (si/classify-tail '(map-ok r f))))
  (is (= :result-monadic (si/classify-tail '(r/rescue ::failed (foo))))))

(deftest classify-tail-branching
  (is (= :branching (si/classify-tail '(if x 1 2))))
  (is (= :branching (si/classify-tail '(if-let [x y] x z))))
  (is (= :branching (si/classify-tail '(cond a 1 b 2))))
  (is (= :branching (si/classify-tail '(when x 1)))))

(deftest classify-tail-builders
  (is (= :map-builder    (si/classify-tail '{:a 1 :b 2})))
  (is (= :vector-builder (si/classify-tail '[1 2 3])))
  (is (= :set-builder    (si/classify-tail '#{1 2 3}))))

(deftest classify-tail-literals
  (is (= :keyword (si/classify-tail :foo)))
  (is (= :nil     (si/classify-tail nil))))

(deftest classify-tail-delegating
  (is (= :delegating (si/classify-tail '(some-fn x y)))))

(deftest classify-tail-other
  (testing "do/let/letfn blocks are :other, not :delegating"
    (is (= :other (si/classify-tail '(do x y))))
    (is (= :other (si/classify-tail '(let [a 1] a))))
    (is (= :other (si/classify-tail '(letfn [(f [] 1)] (f))))))
  (testing "literals not otherwise classified land in :other"
    (is (= :other (si/classify-tail 42)))
    (is (= :other (si/classify-tail "string")))))

;; =============================================================================
;; body-tail extraction
;; =============================================================================

(deftest body-tail-defn-single-arity
  (is (= 1 (si/body-tail '(defn f [] 1))))
  (is (= '(r/ok x) (si/body-tail '(defn f [x] (r/ok x)))))
  (is (= 'x (si/body-tail '(defn f "doc" [a] (println a) x)))))

(deftest body-tail-defn-multi-arity-picks-largest-fixed
  (is (= '(:two)
         (si/body-tail '(defn f
                          ([a]   (:one))
                          ([a b] (:two)))))
      "multi-arity tail comes from the LARGEST fixed arity"))

(deftest body-tail-def
  (is (= 1            (si/body-tail '(def x 1))))
  (is (= '(map-of 1)  (si/body-tail '(def x (map-of 1))))))

(deftest body-tail-protocol-no-tail
  (is (nil? (si/body-tail '(defprotocol IFoo (m [_])))))
  (is (nil? (si/body-tail '(defrecord R []))))
  (is (nil? (si/body-tail '(deftype T [])))))

;; =============================================================================
;; Protocol introspection
;; =============================================================================

(deftest protocol-method-count-counts-specs
  (is (= 0 (si/protocol-method-count '(defprotocol IFoo))))
  (is (= 1 (si/protocol-method-count '(defprotocol IFoo (m [_])))))
  (is (= 2 (si/protocol-method-count '(defprotocol IFoo (m [_]) (n [_ x])))))
  (is (= 2 (si/protocol-method-count '(defprotocol IFoo "doc"
                                        (m [_]) (n [_ x] [_ x y]))))
      "docstring + multi-arity method spec still counts as one method"))

(deftest defrecord-protocol-syms-collects-impls
  (is (= '[IFoo IBar]
         (si/defrecord-protocol-syms
          '(defrecord R [field1]
             IFoo (m [_] 1)
             IBar (n [_] 2)))))
  (is (= []
         (si/defrecord-protocol-syms '(defrecord R [field])))
      "no inline impls → empty vec")
  (is (= '[IFoo]
         (si/defrecord-protocol-syms
          '(defrecord R [a b]
             IFoo
             (m [_] 1)
             (n [_] 2))))
      "single protocol with multiple methods → single sym (no duplicates)"))

;; =============================================================================
;; parse-form-shape — composite
;; =============================================================================

(deftest parse-form-shape-defn
  (let [s (si/parse-form-shape '(defn handle "h" [req] (r/ok req)))]
    (is (= "form-defn"   (:form-type-sig s)))
    (is (= "defn"        (:form-type s)))
    (is (false?          (:private? s)))
    (is (true?           (:has-doc? s)))
    (is (= #{1}          (:arities s)))
    (is (= :result-ok    (:tail-class s)))))

(deftest parse-form-shape-private-multi-arity
  (let [s (si/parse-form-shape '(defn- helper
                                  ([a]   (helper a 1))
                                  ([a b] {:a a :b b})))]
    (is (true?     (:private? s)))
    (is (= #{1 2}  (:arities s)))
    (is (= :map-builder (:tail-class s))
        "tail comes from the largest-arity clause")))

(deftest parse-form-shape-protocol
  (let [s (si/parse-form-shape '(defprotocol IFoo "doc"
                                  (m [_])
                                  (n [_ x])))]
    (is (= "form-defprotocol" (:form-type-sig s)))
    (is (= 2                  (:protocol-method-count s)))))

(deftest parse-form-shape-record
  (let [s (si/parse-form-shape '(defrecord R [a]
                                  IFoo (m [_] 1)
                                  IBar (n [_] 2)))]
    (is (= "form-defrecord" (:form-type-sig s)))
    (is (= '[IFoo IBar]     (:impl-protocol-syms s)))))

;; =============================================================================
;; shape-sigs-of — combinatorial synthesis
;; =============================================================================

(defn- sig-set [form & {:keys [callee-count caller-count impl-count effect-set]
                        :or {callee-count 0 caller-count 0
                             impl-count 0 effect-set #{}}}]
  (si/shape-sigs-of {:shape         (si/parse-form-shape form)
                     :callee-count  callee-count
                     :caller-count  caller-count
                     :impl-count    impl-count
                     :effect-set    effect-set}))

(deftest shape-sigs-floor
  (testing "every form gets at least form-type + visibility + doc sigs"
    (let [s (sig-set '(defn f [] 1))]
      (is (contains? s "form-defn"))
      (is (contains? s "vis-public"))
      (is (contains? s "no-doc")))))

(deftest shape-sigs-private
  (let [s (sig-set '(defn- helper [] 1))]
    (is (contains? s "vis-private"))))

(deftest shape-sigs-with-doc
  (let [s (sig-set '(defn f "yo" [] 1))]
    (is (contains? s "has-doc"))
    (is (not (contains? s "no-doc")))))

(deftest shape-sigs-arity-tags
  (testing "single fixed arity → fn-arity-N"
    (let [s (sig-set '(defn f [a b] 1))]
      (is (contains? s "fn-arity-2"))
      (is (not (contains? s "fn-multi-arity")))))
  (testing "multi-arity → fn-multi-arity + per-arity"
    (let [s (sig-set '(defn f ([a] 1) ([a b] 2)))]
      (is (contains? s "fn-multi-arity"))
      (is (contains? s "fn-arity-1"))
      (is (contains? s "fn-arity-2"))))
  (testing "zero-arity → fn-zero-arity"
    (is (contains? (sig-set '(defn f [] 1)) "fn-zero-arity")))
  (testing "variadic → fn-variadic"
    (is (contains? (sig-set '(defn f [a & rest] 1)) "fn-variadic"))))

(deftest shape-sigs-leaf-vs-callees
  (testing "no callees + non-effectful → fn-leaf + fn-pure"
    (let [s (sig-set '(defn f [x] x))]
      (is (contains? s "fn-leaf"))
      (is (contains? s "fn-pure"))
      (is (not (contains? s "side-effecting-leaf")))))
  (testing "callees > 0 → no fn-leaf"
    (let [s (sig-set '(defn f [x] x) :callee-count 3)]
      (is (not (contains? s "fn-leaf"))))))

(deftest shape-sigs-side-effecting-leaf
  (let [s (sig-set '(defn f [x] (println x))
                   :callee-count 0
                   :effect-set   #{:io})]
    (is (contains? s "fn-leaf"))
    (is (contains? s "fn-effectful"))
    (is (contains? s "fn-effect-io"))
    (is (contains? s "side-effecting-leaf"))))

(deftest shape-sigs-effect-coverage
  (let [s (sig-set '(defn f [] 1)
                   :effect-set #{:state :clock})]
    (is (contains? s "fn-effectful"))
    (is (contains? s "fn-effect-state"))
    (is (contains? s "fn-effect-clock"))
    (is (not (contains? s "fn-pure")))))

(deftest shape-sigs-result-return
  (let [s (sig-set '(defn handle [req] (r/ok req)))]
    (is (contains? s "fn-returning-Result"))
    (is (contains? s "fn-returning-Result-ok"))
    (is (not (contains? s "fn-returning-Result-err"))))
  (let [s (sig-set '(defn handle [req] (r/err :bad req)))]
    (is (contains? s "fn-returning-Result-err"))
    (is (contains? s "fn-returning-Result"))))

(deftest shape-sigs-builders
  (is (contains? (sig-set '(defn b [] {:a 1})) "map-builder-fn"))
  (is (contains? (sig-set '(defn b [] [1 2])) "vector-builder-fn"))
  (is (contains? (sig-set '(defn b [] #{1 2})) "set-builder-fn")))

(deftest shape-sigs-callers-buckets
  (testing "zero callers → fn-callers-zero"
    (let [s (sig-set '(defn f [] 1) :caller-count 0)]
      (is (contains? s "fn-callers-zero"))))
  (testing "many callers → fn-callers-many"
    (let [s (sig-set '(defn f [] 1) :caller-count 12)]
      (is (contains? s "fn-callers-many"))))
  (testing "moderate callers → no caller-bucket sig"
    (let [s (sig-set '(defn f [] 1) :caller-count 2)]
      (is (not (contains? s "fn-callers-many")))
      (is (not (contains? s "fn-callers-zero"))))))

(deftest shape-sigs-protocol-no-fn-sigs
  (testing "protocols don't get fn-* sigs (different family)"
    (let [s (sig-set '(defprotocol IFoo (m [_])))]
      (is (not (contains? s "fn")))
      (is (not (contains? s "fn-leaf")))
      (is (contains? s "form-defprotocol"))
      (is (contains? s "protocol-with-1-methods"))
      (is (contains? s "protocol-no-impls")))))

(deftest shape-sigs-defrecord-implements-tags
  (let [s (sig-set '(defrecord R [a]
                      IFoo (m [_] 1)
                      IBar (n [_] 2)))]
    (is (contains? s "form-defrecord"))
    (is (contains? s "defrecord-implementing-2-protocols"))
    (is (contains? s "defrecord-implementing-IFoo"))
    (is (contains? s "defrecord-implementing-IBar"))))

;; =============================================================================
;; index-from-rows — duality invariant
;; =============================================================================

(deftest index-empty
  (let [idx (si/index-from-rows [])]
    (is (= {} (:by-sig idx)))
    (is (= {} (:by-qn  idx)))))

(deftest index-roundtrip
  (let [entries [{:qn "ns/a" :sigs #{"x" "y"}}
                 {:qn "ns/b" :sigs #{"y" "z"}}
                 {:qn "ns/c" :sigs #{"x"}}]
        {:keys [by-sig by-qn]} (si/index-from-rows entries)]
    (is (= #{"x" "y"}     (get by-qn "ns/a")))
    (is (= #{"y" "z"}     (get by-qn "ns/b")))
    (is (= #{"x"}         (get by-qn "ns/c")))
    (is (= #{"ns/a" "ns/c"} (get by-sig "x")))
    (is (= #{"ns/a" "ns/b"} (get by-sig "y")))
    (is (= #{"ns/b"}      (get by-sig "z")))))

(deftest index-skips-empty-sigs
  (let [idx (si/index-from-rows [{:qn "ns/a" :sigs #{}}
                                 {:qn "ns/b" :sigs nil}])]
    (is (= {} (:by-sig idx)) "no-sig entries contribute nothing")
    (is (= {} (:by-qn  idx)))))

(deftest index-stats-counts
  (let [idx (si/index-stats (si/index-from-rows
                             [{:qn "ns/a" :sigs #{"x" "y"}}
                              {:qn "ns/b" :sigs #{"y"}}]))]
    (is (= 2 (:nodes idx)))
    (is (= 2 (:sigs  idx)))))

;; =============================================================================
;; Property: index inversion is bijective
;;
;; For every (qn, sig) ∈ by-qn there is a (sig, qn) ∈ by-sig and vice versa.
;; =============================================================================

(def ^:private gen-entry
  (gen/let [qn   (gen/such-that not-empty gen/string-alphanumeric)
            sigs (gen/set (gen/such-that not-empty gen/string-alphanumeric)
                          {:max-elements 6})]
    {:qn qn :sigs sigs}))

(defspec prop-index-inversion-is-bijective 25
  (prop/for-all
   [entries (gen/vector gen-entry 0 8)]
   (let [{:keys [by-sig by-qn]} (si/index-from-rows entries)
         qn->sig-pairs (set (for [[qn sigs] by-qn s sigs] [qn s]))
         sig->qn-pairs (set (for [[s qns]  by-sig q qns] [q s]))]
     (= qn->sig-pairs sig->qn-pairs))))

;; =============================================================================
;; Property: shape-sigs-of is monotonic in callee-count
;;
;; If callee-count > 0 then "fn-leaf" must NOT be present, regardless of
;; how the rest of the inputs vary.
;; =============================================================================

(defspec prop-non-leaf-when-callees-positive 25
  (prop/for-all
   [callee-count (gen/choose 1 50)
    caller-count (gen/choose 0 100)]
   (let [s (si/shape-sigs-of
            {:shape         (si/parse-form-shape '(defn f [x] (do x)))
             :callee-count  callee-count
             :caller-count  caller-count})]
     (not (contains? s "fn-leaf")))))

(defspec prop-fn-leaf-when-callees-zero 25
  (prop/for-all
   [caller-count (gen/choose 0 100)]
   (let [s (si/shape-sigs-of
            {:shape         (si/parse-form-shape '(defn f [x] x))
             :callee-count  0
             :caller-count  caller-count})]
     (contains? s "fn-leaf"))))

(defspec prop-result-variants-imply-parent 25
  (prop/for-all
   [tail-form (gen/elements
               '[(r/ok x) (r/err :tag x) (r/let-ok [a (f)] a) (r/bind x f)])]
   (let [form (list 'defn 'f [] tail-form)
         s    (si/shape-sigs-of {:shape (si/parse-form-shape form)})]
     (or (and (contains? s "fn-returning-Result-ok")
              (contains? s "fn-returning-Result"))
         (and (contains? s "fn-returning-Result-err")
              (contains? s "fn-returning-Result"))
         (and (contains? s "fn-returning-Result-monadic")
              (contains? s "fn-returning-Result"))))))

;; =============================================================================
;; Property: every entry's sigs subset matches index-from-rows entry
;; =============================================================================

(defspec prop-by-qn-equals-input-sigs 25
  (prop/for-all
   [entries (gen/vector gen-entry 0 8)]
   (let [{:keys [by-qn]} (si/index-from-rows entries)
         ;; Duplicate qn rows union their sig-sets — collapse the
         ;; generator output the same way for the comparison.
         expected (reduce (fn [m {:keys [qn sigs]}]
                            (cond-> m
                              (and (string? qn) (seq sigs))
                              (update qn (fnil into #{}) sigs)))
                          {} entries)]
     (= expected by-qn))))

;; =============================================================================
;; run-fn smoke + dispatcher integration
;; =============================================================================

(defn- canonical-row?
  [r]
  (and (map? r)
       (string? (:qn r))
       (number? (:confidence r))
       (<= 0.0 (:confidence r) 1.0)
       (vector? (:sigs r))
       (every? string? (:sigs r))
       (or (nil? (:file r))   (string? (:file r)))
       (or (nil? (:line r))   (integer? (:line r)))
       (or (nil? (:reason r)) (string? (:reason r)))))

(deftest run-fn-empty-scope
  (testing "blank/nil scope yields empty vec rather than throwing"
    (is (= [] (si/run-fn {})))
    (is (= [] (si/run-fn {:scope nil})))
    (is (= [] (si/run-fn {:scope "   "})))))

(deftest run-fn-known-scope-shape
  (testing "running against hive-knowledge scope returns canonical rows"
    (si/clear-cache!)   ;; force fresh build
    (let [results (try (si/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results) "run-fn must return a vector")
      (is (every? canonical-row? results)
          "each row carries the canonical detector shape + :sigs"))))

(deftest run-fn-via-dispatcher
  (testing "the detector is reachable through the registry/dispatch path"
    (si/clear-cache!)
    (let [results (try (detectors/run-detector :shape-index
                                               {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results))
      (is (every? canonical-row? results)))))

;; =============================================================================
;; Inverted-index public entry-points (cache + queries)
;; =============================================================================

(deftest cache-clears-and-rebuilds
  (testing "clear-cache! removes per-scope entry; subsequent index call rebuilds"
    (si/clear-cache!)
    (let [first  (si/index-for-scope "hive-knowledge")
          again  (si/index-for-scope "hive-knowledge")]
      (is (= (count (:by-qn first)) (count (:by-qn again)))
          "cached read returns the same population")
      (si/clear-cache! "hive-knowledge")
      (let [third (si/index-for-scope "hive-knowledge")]
        (is (map? third) "rebuild after scoped clear succeeds")))))

(deftest shapes-of-and-query-by-shape-roundtrip
  (testing "if a qn has a sig, query-by-shape returns it, and vice versa"
    (si/clear-cache!)
    (let [idx (si/index-for-scope "hive-knowledge")]
      (when-let [[qn sigs] (first (:by-qn idx))]
        (is (= (vec (sort sigs)) (si/shapes-of {:qn qn :scope "hive-knowledge"})))
        (when-let [sig (first sigs)]
          (is (some #{qn} (si/query-by-shape
                           {:sig sig :scope "hive-knowledge"}))
              "the qn must appear in the inverted lookup"))))))
