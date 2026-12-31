(ns hive-carto.artisan.action-algebra.law-deps-flow-test
  "Law 2 (deps-flow-inward) + Law 3 (behavior-preserved) wiring. Pure — every
   law is exercised with a literal ctx map carrying :tier (key -> int, lower =
   inner) and :requires (qn -> #{ns}). Mirrors law-test's literal-ctx style."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.action-algebra.law :as law]))

(defn- abstentions [r] (filter #(= :abstained (:law/status %)) (:violations r)))
(defn- deps-violations [r]
  (filter #(and (= action/law-deps-flow-inward (:law/id %))
                (nil? (:law/status %)))
          (:violations r)))

(def ^:private mv
  (action/action :action/move-form {:qn "app.core/g" :to-file "app/pure.clj"}))

(def ^:private ee
  (action/action :action/extract-effect-to-boundary
                 {:qn "app.core/f" :effects #{:io} :boundary-ns "app.boundary/f"}))

;; ---------------------------------------------------------------------------
;; Law 2 — deps-flow-inward
;; ---------------------------------------------------------------------------

(deftest deps-flow-blocks-when-inner-depends-on-outer
  (testing "move into pure-core tier 0 while requiring an outer (tier 5) ns → block"
    (let [r (law/check {:action   mv
                        :requires {"app.core/g" #{"app.outer"}}
                        :tier     {"app/pure.clj" 0 "app.outer" 5}})]
      (is (= 1 (count (deps-violations r))) "one genuine deps violation")
      (is (= 1 (count (:blocking r))) "and it blocks lowering")
      (is (false? (:ok? r)))
      (is (= ["app.outer"] (-> (deps-violations r) first :violation/anchor :outer-deps))))))

(deftest deps-flow-passes-when-all-deps-are-inner
  (testing "destination tier 5, every required ns at tier <= 5 → proven pass"
    (let [r (law/check {:action   mv
                        :requires {"app.core/g" #{"app.inner" "app.mid"}}
                        :tier     {"app/pure.clj" 5 "app.inner" 1 "app.mid" 5}})]
      (is (empty? (deps-violations r)))
      (is (empty? (abstentions r)) "no abstention — fully resolved + safe")
      (is (:ok? r)))))

(deftest deps-flow-abstains-when-a-required-tier-is-unknown
  (testing "a required ns with no tier → loud, non-blocking abstention"
    (let [r (law/check {:action   mv
                        :requires {"app.core/g" #{"app.mystery"}}
                        :tier     {"app/pure.clj" 0}})]
      (is (seq (abstentions r)))
      (is (empty? (:blocking r)))
      (is (some #(= [:req-tier] (-> % :violation/anchor :missing)) (abstentions r))))))

(deftest deps-flow-abstains-when-destination-tier-unknown
  (testing "destination ns has no tier → abstain on :dst-tier"
    (let [r (law/check {:action   mv
                        :requires {"app.core/g" #{"app.inner"}}
                        :tier     {"app.inner" 1}})]
      (is (some #(= [:dst-tier] (-> % :violation/anchor :missing)) (abstentions r)))
      (is (empty? (:blocking r))))))

(deftest deps-flow-no-requires-has-no-obligation
  (testing "a relocation with no resolved requires → nothing to prove, no abstain"
    (let [r (law/check {:action mv :tier {"app/pure.clj" 0}})]
      (is (empty? (deps-violations r)))
      (is (empty? (filter #(= action/law-deps-flow-inward (:law/id %)) (abstentions r)))
          "deps-flow stays silent when there are no dependencies to check"))))

(deftest deps-flow-on-extract-effect-uses-boundary-ns
  (testing "extract-effect keys its destination on :boundary-ns, blocks outer deps"
    (let [r (law/check {:action   ee
                        :requires {"app.core/f" #{"app.outer"}}
                        ;; boundary outer than source keeps Law1 happy; Law2 sees
                        ;; the boundary (tier 1) depending on app.outer (tier 9).
                        :tier     {"app.core/f" 0 "app.boundary/f" 1 "app.outer" 9}})]
      (is (= 1 (count (deps-violations r))))
      (is (false? (:ok? r))))))

;; ---------------------------------------------------------------------------
;; Law 3 — behavior-preserved (deferred to commit!)
;; ---------------------------------------------------------------------------

(deftest behavior-preserved-is-deferred-not-blocking
  (testing "rename surfaces a behaviour obligation but it is deferred, never blocks"
    (let [rn (action/action :action/rename-symbol {:qn "app.core/h" :new-name "h2"})
          r  (law/check {:action rn})]
      (is (some #(= :deferred-post-compile (:law/status %)) (:violations r))
          "the obligation is surfaced (honest seam)")
      (is (empty? (:blocking r)) "but it does not block pre-lowering")
      (is (:ok? r)))))
