(ns hive-carto.artisan.carto.algebra.laws-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.cancellation :as cancel]
            [hive-carto.artisan.carto.algebra.conflict :as conflict]
            [hive-carto.artisan.carto.algebra.laws :as laws]
            [hive-carto.artisan.carto.algebra.subsumption :as subsumption]
            [hive-carto.artisan.carto.kernel.patch :as patch]))

;; Small closed pools so cancellation/commutation/subsumption cases are
;; actually generated, not vanishingly rare.
(def gen-file (gen/elements ["a.clj" "b.clj"]))
(def gen-ns-name (gen/elements ["x" "y"]))
(def gen-qn (gen/elements ["a/f" "a/g" "b/h"]))
(def gen-body (gen/elements ["(defn f [] 1)" "(defn f [] 2)" "(defn g [] 3)"]))

(def gen-atomic-op
  (gen/one-of
   [(gen/fmap (fn [[f n]] (patch/carto-patch :patch/add-require {:file f :ns n :as nil}))
              (gen/tuple gen-file gen-ns-name))
    (gen/fmap (fn [[f n]] (patch/carto-patch :patch/remove-require {:file f :ns n}))
              (gen/tuple gen-file gen-ns-name))
    (gen/fmap (fn [[q b]] (patch/carto-patch :patch/replace-form {:qn q :new-body b}))
              (gen/tuple gen-qn gen-body))
    (gen/fmap (fn [q] (patch/carto-patch :patch/delete-form {:qn q}))
              gen-qn)]))

(def gen-patch
  (gen/fmap (fn [ops] (apply patch/concat-patch ops))
            (gen/vector gen-atomic-op 0 6)))

(def sort->gen
  {:patch     gen-patch
   :file-path gen-file
   :ns-name   gen-ns-name
   :qn        gen-qn
   :body      gen-body})

(defn law-property
  "test.check property for one law: generate its quantified bindings,
   assert the compiled predicate."
  [law]
  (let [pred  (laws/compile-law law)
        quant (:law/quantifies law)
        syms  (vec (keys quant))
        gens  (mapv #(or (sort->gen (quant %))
                         (throw (ex-info "no generator for sort"
                                         {:law (:law/id law) :sort (quant %)})))
                    syms)]
    (prop/for-all* gens (fn [& vals] (pred (zipmap syms vals))))))

(deftest all-laws-hold
  (doseq [law laws/laws]
    (let [r (tc/quick-check 200 (law-property law))]
      (is (true? (:pass? r))
          (str (:law/id law) " failed: " (pr-str (dissoc r :seed)))))))

(deftest law-data-conforms
  (testing "every law validates against the Law schema"
    (doseq [l laws/laws]
      (is (m/validate laws/Law l) (str (:law/id l) ": " (pr-str (m/explain laws/Law l))))))
  (testing "law ids unique"
    (is (= (count laws/laws) (count (set (map :law/id laws/laws))))))
  (testing "by-id is total"
    (is (every? #(= % (laws/by-id (:law/id %))) laws/laws))))

(deftest deregister-obligation-is-the-inverse-of-register
  (let [id    :foreign/laws-test.deregister
        entry {:law/id id :law/family :foreign-lift
               :law/preserves-behavior? true :law/tier :none}
        before (laws/registered-obligations)]
    (try
      (laws/register-obligation! entry)
      (is (= entry (laws/registered-obligation id)))
      (testing "deregistering answers the removed entry and restores the registry"
        (is (= entry (laws/deregister-obligation! id)))
        (is (nil? (laws/registered-obligation id)))
        (is (= before (laws/registered-obligations))))
      (testing "an unknown id is a no-op answering nil"
        (is (nil? (laws/deregister-obligation! id)))
        (is (= before (laws/registered-obligations))))
      (finally (laws/deregister-obligation! id)))))

(deftest lean-correspondence
  (testing "kernel-verified laws each name a theorem"
    (doseq [l (laws/kernel-verified)]
      (is (symbol? (get-in l [:law/lean :theorem])) (str (:law/id l)))))
  (testing "theorem names match the ansatz proof module surface"
    (is (= '#{pconcat_nil_left pconcat_nil_right pconcat_assoc
              cancel_pair_scancel scancel_idem
              scancel_pconcat_norm scancel_pconcat_nil}
           (set (map #(get-in % [:law/lean :theorem]) (laws/kernel-verified))))))
  (testing "kernel-verified + model-only partition laws"
    (is (= (set (map :law/id laws/laws))
           (into (set (map :law/id (laws/kernel-verified)))
                 (map :law/id (laws/model-only)))))))

(deftest nested-cancellation-regression
  ;; [add1 add2 rm2 rm1] -> [] : the case the Lean right-fold scancel
  ;; resolves in one pass.
  (let [add1 (patch/carto-patch :patch/add-require {:file "a.clj" :ns "x" :as nil})
        add2 (patch/carto-patch :patch/add-require {:file "b.clj" :ns "y" :as nil})
        rm2  (patch/carto-patch :patch/remove-require {:file "b.clj" :ns "y"})
        rm1  (patch/carto-patch :patch/remove-require {:file "a.clj" :ns "x"})]
    (is (= [] (patch/flatten-patch
               (cancel/simplify (patch/concat-patch add1 add2 rm2 rm1)))))))

(deftest oscillation-conflict-directed
  (let [add (patch/carto-patch :patch/add-require {:file "a.clj" :ns "x" :as nil})
        rm  (patch/carto-patch :patch/remove-require {:file "a.clj" :ns "x"})]
    (is (= [:require-oscillation] (mapv :type (conflict/conflicts add rm))))))

(deftest subsumption-directed
  (let [rep (patch/carto-patch :patch/replace-form {:qn "a/f" :new-body "(defn f [] 1)"})
        del (patch/carto-patch :patch/delete-form {:qn "b/g"})]
    (is (subsumption/subsumes? (patch/concat-patch rep del) rep))
    (is (not (subsumption/subsumes? rep (patch/concat-patch rep del))))))
