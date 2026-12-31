(ns hive-carto.artisan.action-algebra.law-test
  "Loud-on-unknown (kanban 0cb7be0f): the keystone effect-flows-inward law must
   SURFACE an abstention when it cannot evaluate for lack of :tier facts, rather
   than silently passing. Pure — every law is exercised with a literal ctx map."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.action-algebra.law :as law]))

(defn- abstentions [result]
  (filter #(= :abstained (:law/status %)) (:violations result)))

(def ^:private ee
  (action/action :action/extract-effect-to-boundary
                 {:qn "app.core/f" :effects #{:io} :boundary-ns "app.boundary/f"}))

(def ^:private mv
  (action/action :action/move-form {:qn "app.core/g" :to-file "app/pure.clj"}))

(deftest extract-effect-abstains-when-tiers-unknown
  (testing "no :tier facts → surfaced, non-blocking abstention (not a silent pass)"
    (let [r (law/check {:action ee})]
      (is (seq (abstentions r)) "an abstention is surfaced in :violations")
      (is (empty? (:blocking r)) "abstention does not block (no false positive)")
      (is (:ok? r))
      (is (= [:src-tier :bnd-tier]
             (-> (first (abstentions r)) :violation/anchor :missing))
          "the abstention names which tiers are missing"))))

(deftest extract-effect-clean-pass-when-boundary-proven-outer
  (testing "both tiers known + boundary strictly outer → proven pass, no abstention"
    (let [r (law/check {:action ee :tier {"app.core/f" 0 "app.boundary/f" 5}})]
      (is (empty? (abstentions r)) "proven pass is distinct from abstention")
      (is (:ok? r)))))

(deftest extract-effect-blocks-when-boundary-inner
  (testing "boundary tier not outer than source → critical blocking violation"
    (let [r (law/check {:action ee :tier {"app.core/f" 5 "app.boundary/f" 0}})]
      (is (= 1 (count (:blocking r))))
      (is (false? (:ok? r)))
      (is (= :critical (-> r :blocking first :law/severity))))))

(deftest move-form-abstains-when-effects-present-but-dest-tier-unknown
  (testing "effect-bearing move with unknown destination tier → loud abstention"
    (let [r (law/check {:action mv :effect-set {"app.core/g" #{:state}}})]
      (is (seq (abstentions r)))
      (is (empty? (:blocking r)))
      (is (= [:dst-tier] (-> (first (abstentions r)) :violation/anchor :missing))))))

(deftest move-form-no-effects-has-no-obligation
  (testing "moving a pure form carries no inward-effect risk → clean, no abstention"
    (let [r (law/check {:action mv})]
      (is (empty? (abstentions r)) "no abstention — there is genuinely nothing to prove")
      (is (:ok? r)))))

(deftest move-form-blocks-effect-into-pure-core
  (testing "effect-bearing form moving into pure-core tier → critical block"
    (let [r (law/check {:action mv
                        :effect-set {"app.core/g" #{:state}}
                        :tier       {"app/pure.clj" 0}})]
      (is (= 1 (count (:blocking r))))
      (is (false? (:ok? r))))))
