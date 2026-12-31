(ns hive-carto.artisan.action-algebra.tier-test
  "The tier producer derives a code STRATUM from the ns dependency graph
   (lower = more inner). Pure: every case drives `tiers-from-adjacency` with a
   literal weighted ns-adjacency `{from {to weight}}` where `from -> to` means
   `from` depends on `to` — no carto required."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.action-algebra.tier :as tier]
            [hive-schemas.test :as hst]
            [hive-carto.test-support.contract-io :as cio]
            [clojure.test.check.generators :as gen]
            [clojure.string :as str]))

(deftest linear-chain-tiers-by-depth-to-sink
  (testing "a->b->c : the sink is innermost (0), each caller one tier outer"
    (is (= {"a" 2 "b" 1 "c" 0}
           (tier/tiers-from-adjacency {"a" {"b" 1} "b" {"c" 1}})))))

(deftest diamond-takes-the-longest-path
  (testing "a->{b,c}->d : a is 2 (longest path a->b->d), not 1"
    (is (= {"a" 2 "b" 1 "c" 1 "d" 0}
           (tier/tiers-from-adjacency {"a" {"b" 1 "c" 1}
                                       "b" {"d" 1}
                                       "c" {"d" 1}})))))

(deftest dependency-cycle-is-one-stratum
  (testing "a<->b plus a->c : the SCC {a,b} collapses to a single tier above c"
    (is (= {"a" 1 "b" 1 "c" 0}
           (tier/tiers-from-adjacency {"a" {"b" 1 "c" 1} "b" {"a" 1}}))))
  (testing "a pure 2-cycle with no foundation is all tier 0 (mutually inner)"
    (is (= {"a" 0 "b" 0}
           (tier/tiers-from-adjacency {"a" {"b" 1} "b" {"a" 1}})))))

(deftest empty-and-singleton-graphs
  (testing "empty adjacency -> empty tier map"
    (is (= {} (tier/tiers-from-adjacency {}))))
  (testing "a lone sink with one dependent"
    (is (= {"x" 1 "y" 0}
           (tier/tiers-from-adjacency {"x" {"y" 1}})))))

(deftest ns-of-extracts-namespace
  (is (= "app.core" (tier/ns-of "app.core/f")))
  (is (nil? (tier/ns-of "unqualified")))
  (is (nil? (tier/ns-of nil))))

;; =============================================================================
;; Schema-derived facets (contracts in `tier`)
;; =============================================================================

(def ^:private gen-qn
  "Qualified, unqualified and nil qns, so both branches of ns-of are reached."
  (gen/one-of [(gen/return nil)
               (gen/elements ["app.core/f" "a/b/c" "unqualified" "/lead" ""])
               (gen/fmap (fn [[n s]] (str n "/" s))
                         (gen/tuple (gen/elements ["x.y" "z"]) (gen/elements ["f" "g!"])))]))

;; THEOREM: ns-of is the text before the LAST slash, nil without one.
(hst/deftrifecta-from-schema ns-of-is-prefix-before-last-slash
  tier/ns-of
  {:in  [:cat [:and {:gen/gen gen-qn} [:maybe :string]]]
   :out (cio/out #'tier/ns-of)
   :rel (fn [[qn] out]
          (if (and qn (str/includes? qn "/"))
            (and (string? out)
                 (str/starts-with? qn (str out "/"))
                 (not (str/includes? (subs qn (inc (count out))) "/")))
            (nil? out)))
   :golden-path "test/golden/action-algebra/tier-ns-of.edn"
   :n-cases 6
   :num-tests 200})

;; THEOREM: every ns in the adjacency gets a tier, and a dependency never sits
;; ABOVE its dependent (edges point inward, or stay level inside a cycle).
(hst/deftrifecta-from-schema tiers-point-inward
  tier/tiers-from-adjacency
  {:in  (cio/in #'tier/tiers-from-adjacency)
   :out (cio/out #'tier/tiers-from-adjacency)
   :rel (fn [[adj] out]
          (and (= (set (concat (keys adj) (mapcat keys (vals adj))))
                  (set (keys out)))
               (every? (fn [[from tos]]
                         (every? #(<= (out %) (out from)) (keys tos)))
                       adj)))
   :golden-path "test/golden/action-algebra/tier-tiers.edn"
   :n-cases 5
   :num-tests 200})
