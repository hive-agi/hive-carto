(ns hive-carto.artisan.action-algebra.path-witness-trifecta-test
  "Schema + behavioral trifectas for ordered ActionLog proof witnesses."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.artisan.action-algebra.path-witness :as witness]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.cartography.verify.certificate :as cert]
            [hive-contracts.candidate.world :as world]))

(def structural-proven
  {:tier :structural :verdict :proven :obligations #{:law/structural}
   :anchors #{"app/head"} :evidence {:step "head"}})

(def malli-proven
  {:tier :malli :verdict :proven :obligations #{:law/schema}
   :anchors #{"app/root"} :evidence {:step "root"}})

(def structural-review
  {:tier :structural :verdict :needs-review :obligations #{:law/review}
   :anchors #{"app/head"} :evidence {:step "head"}})

(hst/deftrifecta-from-schema edge-witness-value
  clojure.core/identity
  {:in witness/EdgeWitness :out witness/EdgeWitness
   :rel (fn [in out] (= in out))
   :mutation true})

(hst/deftrifecta-from-schema ordered-path-witness-value
  clojure.core/identity
  {:in witness/OrderedPathWitness :out witness/OrderedPathWitness
   :rel (fn [in out] (= in out))
   :mutation true})

(def worlds
  (mapv fixtures/sealed-world (map str "012345678")))

(defn bound-commit
  [id parent-id source-world target-world certificate patch]
  (alog/make-commit
   {:id id
    :parent-id parent-id
    :source-world source-world
    :target-world target-world
    :certificate certificate
    :patch patch}))

(def root-commit
  (bound-commit "c1" nil (worlds 0) (worlds 1)
                malli-proven {:op :root}))

(def head-commit
  (bound-commit "c2" "c1" (worlds 1) (worlds 2)
                structural-review {:op :head}))

(def cases
  {:complete
   {:commits [head-commit root-commit]
    :head-id "c2"}

   :legacy-missing
   {:commits [{:commit/id "c1" :commit/parent-id nil}
              (bound-commit "c2" "c1" (worlds 1) (worlds 2)
                            structural-proven {:op :head})]
    :head-id "c2"}

   :unknown-head
   {:commits [root-commit]
    :head-id "absent"}

   :broken-path
   {:commits [(bound-commit "c2" "missing" (worlds 1) (worlds 2)
                            structural-proven {:op :orphan})]
    :head-id "c2"}

   :digest-tamper
   {:commits [(assoc root-commit
                     :commit/patch-digest (apply str (repeat 64 "f")))]
    :head-id "c1"}

   :world-tamper
   {:commits [(assoc-in root-commit
                        [:commit/source-world :world/source :snapshot/id]
                        "tampered")]
    :head-id "c1"}

   :mixed-lineage
   {:commits [(bound-commit
               "c1" nil
               (fixtures/sealed-world "a" "lineage-a")
               (fixtures/sealed-world "b" "lineage-b")
               malli-proven
               {:op :cross-lineage})]
    :head-id "c1"}

   :world-gap
   {:commits [(bound-commit "c2" "c1" (worlds 3) (worlds 4)
                            structural-proven {:op :head})
              root-commit]
    :head-id "c2"}

   :empty
   {:commits [] :head-id nil}})

(defn build-witness
  [{:keys [commits head-id]}]
  (witness/ordered-path-witness commits head-id))

(defn summarize
  [path-witness]
  (let [edges (:path/edge-witnesses path-witness)
        aggregate (:path/aggregate-certificate path-witness)]
    {:status (:path/status path-witness)
     :ids (mapv :commit/id edges)
     :parents (mapv :commit/parent-id edges)
     :binding-statuses (mapv :commit/binding-status edges)
     :certificate-refs (mapv :commit/certificate-ref edges)
     :source-world-hash (:path/source-world-hash path-witness)
     :target-world-hash (:path/target-world-hash path-witness)
     :witness-hash (:path/witness-hash path-witness)
     :edge-tiers (mapv #(get-in % [:commit/certificate :tier]) edges)
     :edge-verdicts (mapv #(get-in % [:commit/certificate :verdict]) edges)
     :edge-evidence (mapv #(get-in % [:commit/certificate :evidence]) edges)
     :aggregate-tier (:tier aggregate)
     :aggregate-verdict (:verdict aggregate)
     :aggregate-evidence (:evidence aggregate)}))

(def certificate-gen
  (gen/elements [structural-proven malli-proven structural-review
                 cert/unknown-certificate nil]))

(def complete-input-gen
  (gen/fmap
   (fn [certificates]
     (let [commits (mapv (fn [idx certificate]
                           (bound-commit
                            (str "c" (inc idx))
                            (when (pos? idx) (str "c" idx))
                            (worlds idx)
                            (worlds (inc idx))
                            certificate
                            {:op idx}))
                         (range) certificates)]
       {:commits commits :head-id (:commit/id (peek commits))}))
   (gen/vector certificate-gen 1 8)))

(def input-gen
  (gen/frequency
   [[8 complete-input-gen]
    [1 (gen/return {:commits [] :head-id nil})]
    [1 (gen/return {:commits [] :head-id "absent"})]
    [1 (gen/return {:commits [(bound-commit
                               "c1" "missing" (worlds 0) (worlds 1)
                               malli-proven {:op :orphan})]
                    :head-id "c1"})]
    [1 (gen/elements
        (mapv cases
              [:legacy-missing :digest-tamper :world-tamper
               :mixed-lineage :world-gap]))]]))

(defn witness-invariants?
  [path-witness]
  (let [status (:path/status path-witness)
        edges (:path/edge-witnesses path-witness)
        aggregate (:path/aggregate-certificate path-witness)
        folded (cert/certify-all (map :commit/certificate edges))
        expected (if (contains? #{:complete :empty} status)
                   folded
                   (cert/compose cert/unknown-certificate folded))
        commits-linked?
        (every? (fn [[parent child]]
                  (= (:commit/id parent) (:commit/parent-id child)))
                (partition 2 1 edges))
        worlds-linked?
        (every? (fn [[left right]]
                  (= (get-in left [:commit/target-world :world/hash])
                     (get-in right [:commit/source-world :world/hash])))
                (partition 2 1 edges))]
    (and (m/validate witness/OrderedPathWitness path-witness)
         (witness/valid? :action-log/ordered-path-witness path-witness)
         commits-linked?
         (= expected aggregate)
         (case status
           :empty (and (empty? edges)
                       (= cert/identity-certificate aggregate)
                       (nil? (:path/source-world-hash path-witness))
                       (nil? (:path/target-world-hash path-witness)))
           :complete (and (seq edges)
                          (nil? (:commit/parent-id (first edges)))
                          (every? #(= :bound (:commit/binding-status %)) edges)
                          worlds-linked?
                          (= (:path/source-world-hash path-witness)
                             (get-in (first edges)
                                     [:commit/source-world :world/hash]))
                          (= (:path/target-world-hash path-witness)
                             (get-in (peek edges)
                                     [:commit/target-world :world/hash]))
                          (= (:path/head-id path-witness)
                             (:commit/id (peek edges))))
           :unknown-head (and (empty? edges)
                              (= cert/unknown-certificate aggregate))
           :broken-path (and (seq edges)
                             (some? (:commit/parent-id (first edges)))
                             (= :unknown (:verdict aggregate)))
           :unbound-transition
           (and (some #(= :legacy-unbound (:commit/binding-status %)) edges)
                (= :unknown (:verdict aggregate)))
           :invalid-transition
           (and (some #(contains? #{:invalid-world :digest-mismatch}
                                  (:commit/binding-status %))
                      edges)
                (not (cert/discharged? aggregate :structural)))
           :lineage-mismatch
           (and (or (some #(= :lineage-mismatch
                              (:commit/binding-status %))
                          edges)
                    (not worlds-linked?))
                (not (cert/discharged? aggregate :structural)))
           false))))

(deftrifecta ordered-path-witness-contract
  hive-carto.artisan.action-algebra.path-witness-trifecta-test/build-witness
  {:golden-path "test/golden/action-algebra/ordered-path-witness.edn"
   :cases cases
   :xf summarize
   :gen input-gen
   :pred witness-invariants?
   :property-type :pred
   :num-tests 200
   :mutations
   [["reverse-edges"
     (fn [input]
       (update (build-witness input) :path/edge-witnesses
               #(vec (reverse %))))]
    ["fabricate-proof"
     (fn [input]
       (assoc (build-witness input)
              :path/aggregate-certificate cert/identity-certificate))]]})

(deftest ordered-witness-retains-colliding-evidence
  (let [path-witness (build-witness (:complete cases))]
    (testing "per-edge evidence remains root→head even though aggregate merge is right-biased"
      (is (= [{:step "root"} {:step "head"}]
             (mapv #(get-in % [:commit/certificate :evidence])
                   (:path/edge-witnesses path-witness))))
      (is (= {:step "head"}
             (get-in path-witness [:path/aggregate-certificate :evidence]))))))

(deftest legacy-witness-never-fabricates-proof
  (let [path-witness (build-witness (:legacy-missing cases))]
    (is (= :unbound-transition (:path/status path-witness)))
    (is (= cert/unknown-certificate
           (get-in path-witness [:path/edge-witnesses 0 :commit/certificate])))
    (is (= :unknown
           (get-in path-witness [:path/aggregate-certificate :verdict])))
    (is (not (cert/discharged? (:path/aggregate-certificate path-witness)
                               :structural)))))

(deftest witness-seal-detects-tampering
  (let [path-witness (build-witness (:complete cases))]
    (is (witness/valid? :action-log/ordered-path-witness path-witness))
    (is (not
         (witness/valid?
          :action-log/ordered-path-witness
          (assoc path-witness :path/status :invalid-transition))))
    (is (= (world/sha256 (dissoc path-witness :path/witness-hash))
           (:path/witness-hash path-witness)))))
