(ns hive-carto.cartography.verify.producer-test
  "Trifecta for the certificate producer boundary.

   The property + mutation facet of `certify` is SYNTHESIZED from the malli
   schemas by hive-schemas.test.

   Hand-written below only what a schema cannot state:
     - the ladder is CONTIGUOUS (a skipped rung caps, it never passes)
     - a law witness is INHERITED (an ansatz artifact raises the tier)
     - the stronger of the two witnesses wins, the weakest declared law caps
     - a :fail refutes even when a proof exists"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-schemas.test :as hst]
            [malli.core :as m]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.cartography.verify.schema :as vschema]
            [hive-carto.cartography.verify.producer :as prod]))

(def a-patch
  (patch/carto-patch :patch/replace-form
                     {:qn "foo.bar/baz" :new-body "(defn baz [] 1)"}))

(def ok-iso   {:ok {:isomorphic? true}})
(def bad-iso  {:ok {:isomorphic? false :broken-edges [{:from "a" :to "b"}]}})
(def err-iso  {:error :iso/not-isomorphic})
(def ok-types {:ok {:emitted 1}})

(def unverified-iso
  ;; verify-iso's branch-mode `pre-graph-unavailable` r/ok: the pre-tx snapshot
  ;; held zero edges, so new-edge / orphaned-re-export were UNCHECKED. Proves
  ;; nothing — must not read as :ok one hop upstream.
  {:ok {:isomorphic? :unverified :pre-graph :unavailable :warning "empty pre"}})

(def cancel-law  :cancellation/add-remove-require)   ; behaviour-preserving
(def subsump-law :subsumption/reflexive)             ; asserts no preservation
(def artifact    {cancel-law "fressian://deadbeef"})

(def CertifyInput
  [:map
   [:statuses [:map-of :keyword vschema/VerifyStatus]]
   [:anchors [:set :string]]
   [:obligations [:set :keyword]]
   [:evidence [:map-of {:gen/schema [:map-of :keyword :string]} :keyword :any]]])

;; ============================================================================
;; Schema-synthesized
;; ============================================================================

;; THEOREM: certify is total over its input and can never mint a tier the
;; statuses do not support — the tier is always the contiguous :ok prefix, and
;; any :fail refutes.
(hst/deftrifecta-from-schema certify-is-honest
  hive-carto.cartography.verify.producer/certify
  {:in       CertifyInput
   :out      vschema/Certificate
   :rel      (fn [in out]
               (let [statuses (:statuses in)]
                 (and
                  (= (:tier out) (prod/highest-contiguous-tier statuses))
                  (= (:anchors out) (:anchors in))
                  ;; a :fail anywhere refutes, no matter the tier reached
                  (if (some #(= :fail %) (vals statuses))
                    (= :refuted (:verdict out))
                    true)
                  ;; nothing discharged => never claims :proven
                  (if (= :none (:tier out))
                    (not= :proven (:verdict out))
                    true))))
   :mutation true
   :num-tests 300})

;; ============================================================================
;; The ladder is contiguous — a gap is a ceiling, never a pass
;; ============================================================================

(deftest ladder-is-contiguous
  (testing "a skipped bottom rung caps the tier, even with higher rungs :ok"
    (is (= :none (:tier (prod/certify {:statuses {:structural :skip
                                                  :malli      :ok
                                                  :typed      :ok}})))))
  (testing "the tier is the highest CONTIGUOUS :ok prefix"
    (is (= :structural (:tier (prod/certify {:statuses {:structural :ok
                                                        :malli      :skip
                                                        :typed      :ok}}))))
    (is (= :malli (:tier (prod/certify {:statuses {:structural :ok :malli :ok}})))))
  (testing "no evidence at all is :none / :unknown — never a silent pass"
    (let [c (prod/certify {:statuses {}})]
      (is (= :none (:tier c)))
      (is (= :unknown (:verdict c))))))

(deftest iso-status-reads-the-graph-not-just-the-call
  (testing "a successful call that reports NON-isomorphic is a :fail"
    (is (= :fail (prod/iso->status bad-iso))))
  (testing "an isomorphic result is :ok, an error is :fail, absent is :skip"
    (is (= :ok (prod/iso->status ok-iso)))
    (is (= :fail (prod/iso->status err-iso)))
    (is (= :skip (prod/iso->status nil))))
  (testing "an UNVERIFIED result (empty pre-tx baseline) is a :skip, not an :ok —
            it proved nothing, so it must cap the structural rung"
    (is (= :skip (prod/iso->status unverified-iso))))
  (testing "an :ok result with no :isomorphic? key at all abstains, never passes"
    (is (= :skip (prod/iso->status {:ok {}})))))

(deftest unverified-iso-caps-the-structural-rung
  (testing "an unverified isomorphism caps the certificate at :none / :unknown —
            an unprovable structural check is never a silent :proven"
    (let [c (prod/patch->certificate a-patch {:iso unverified-iso})]
      (is (= :none (:tier c)))
      (is (= :unknown (:verdict c)))
      (is (= :skip (get-in c [:evidence :statuses :structural])))
      (is (m/validate vschema/Certificate c))))
  (testing "a structural-keyed ladder :ok does NOT launder the abstention —
            status-meet is ok-dominant, so this is the interaction that would
            otherwise pass a rung the iso check could not verify"
    (let [c (prod/patch->certificate
             a-patch {:iso unverified-iso
                      :ladder {:reports [{:rung 1 :key :structural :status :ok
                                          :target 'foo.bar}]}})]
      (is (= :skip (get-in c [:evidence :statuses :structural])))
      (is (= :none (:tier c)))
      (is (= :unknown (:verdict c)))))
  (testing "a structural-keyed ladder :fail still refutes even when iso abstained"
    (let [c (prod/patch->certificate
             a-patch {:iso unverified-iso
                      :ladder {:reports [{:rung 1 :key :structural :status :fail
                                          :target 'foo.bar}]}})]
      (is (= :fail (get-in c [:evidence :statuses :structural])))
      (is (= :refuted (:verdict c))))))

(deftest the-structural-witness-is-named-not-assumed
  (testing "the DEFAULT is :iso — a ladder :ok with no iso at all still caps,
            so a producer that forgets to run the iso check gains nothing"
    (let [c (prod/patch->certificate
             a-patch {:ladder {:reports [{:rung 1 :key :structural :status :ok
                                          :target 'foo.bar}]}})]
      (is (= :skip (get-in c [:evidence :statuses :structural])))
      (is (= :none (:tier c)))
      (is (= :iso (get-in c [:evidence :structural-witness])))))
  (testing ":ladder lets a pipeline that runs NO iso check rest on its ladder"
    (let [c (prod/patch->certificate
             a-patch {:structural-witness :ladder
                      :ladder {:reports [{:rung 1 :key :structural :status :ok
                                          :target 'foo.bar}]}})]
      (is (= :ok (get-in c [:evidence :statuses :structural])))
      (is (= :structural (:tier c)))
      (is (= :proven (:verdict c)))
      (is (= :ladder (get-in c [:evidence :structural-witness])))
      (is (m/validate vschema/Certificate c))))
  (testing ":ladder with no structural rung run discharges nothing"
    (let [c (prod/patch->certificate a-patch {:structural-witness :ladder})]
      (is (= :skip (get-in c [:evidence :statuses :structural])))
      (is (= :none (:tier c)))
      (is (= :unknown (:verdict c)))))
  (testing "a ladder :fail refutes under :ladder too"
    (let [c (prod/patch->certificate
             a-patch {:structural-witness :ladder
                      :ladder {:reports [{:rung 1 :key :structural :status :fail
                                          :target 'foo.bar}]}})]
      (is (= :fail (get-in c [:evidence :statuses :structural])))
      (is (= :refuted (:verdict c)))))
  (testing "naming :ladder relaxes what PASSES, it never suppresses a refutation
            an iso supplied anyway already reached"
    (let [c (prod/patch->certificate
             a-patch {:structural-witness :ladder
                      :iso bad-iso
                      :ladder {:reports [{:rung 1 :key :structural :status :ok
                                          :target 'foo.bar}]}})]
      (is (= :fail (get-in c [:evidence :statuses :structural])))
      (is (= :refuted (:verdict c)))))
  (testing "an unregistered witness throws rather than defaulting to a pass"
    (is (thrown? IllegalArgumentException
                 (prod/patch->certificate
                  a-patch {:structural-witness :vibes
                           :ladder {:reports [{:rung 1 :key :structural
                                               :status :ok
                                               :target 'foo.bar}]}})))))

;; ============================================================================
;; Law witness inheritance — the 'prove the atoms once' half of the frame
;; ============================================================================

(deftest law-witness-is-inherited
  (testing "with no declared law, the patch earns only its ladder evidence"
    (is (= :malli (:tier (prod/patch->certificate
                          a-patch {:iso ok-iso :types ok-types})))))
  (testing "a declared law with no ansatz artifact is only :generative"
    (is (= :generative (:tier (prod/patch->certificate
                               a-patch {:iso ok-iso :obligations #{cancel-law}})))))
  (testing "an ansatz proof artifact RAISES the patch to :proof — it inherits
            the law's theorem without re-running a prover"
    (is (= :proof (:tier (prod/patch->certificate
                          a-patch {:iso ok-iso
                                   :obligations #{cancel-law}
                                   :proofs artifact})))))
  (testing "the WEAKEST declared law caps the law-witness: a law that preserves
            no behaviour drags the whole claim down"
    (is (= :structural (:tier (prod/patch->certificate
                               a-patch {:iso ok-iso
                                        :obligations #{cancel-law subsump-law}
                                        :proofs artifact})))))
  (testing "the stronger of the two witnesses wins"
    (is (= :proof (:tier (prod/patch->certificate
                          a-patch {:iso ok-iso :types ok-types
                                   :obligations #{cancel-law}
                                   :proofs artifact}))))))

(deftest failure-refutes-even-with-a-proof
  (testing "a broken call graph refutes the certificate however strong the tier"
    (let [c (prod/patch->certificate a-patch {:iso bad-iso
                                              :obligations #{cancel-law}
                                              :proofs artifact})]
      (is (= :refuted (:verdict c)))
      (is (m/validate vschema/Certificate c)))))

(deftest anchors-are-the-touched-qns
  (testing "the certificate is about exactly the qns the patch touches"
    (is (= #{"foo.bar/baz"}
           (:anchors (prod/patch->certificate a-patch {:iso ok-iso}))))))

;; ============================================================================
;; Ladder evidence feeds the statuses — :typed/:generative/:proof can climb
;; ============================================================================

(def ladder-ok
  {:reports [{:rung 1 :key :kondo      :status :ok :target 'foo.bar}
             {:rung 3 :key :typed      :status :ok :target 'foo.bar}
             {:rung 4 :key :generative :status :ok :target 'foo.bar}]})

(deftest ladder-evidence-climbs-the-chain
  (testing "run-ladder reports feed :typed/:generative statuses"
    (is (= :generative (:tier (prod/patch->certificate
                               a-patch {:iso ok-iso :types ok-types
                                        :ladder ladder-ok})))))
  (testing ":kondo is a verifier key, not a tier — it never enters statuses"
    (let [c (prod/patch->certificate
             a-patch {:iso ok-iso :types ok-types :ladder ladder-ok})]
      (is (not (contains? (get-in c [:evidence :statuses]) :kondo)))))
  (testing "a ladder :fail refutes, whatever the other rungs say"
    (let [c (prod/patch->certificate
             a-patch {:iso ok-iso :types ok-types
                      :ladder {:reports [{:rung 3 :key :typed :status :fail
                                          :target 'foo.bar}]}})]
      (is (= :refuted (:verdict c)))))
  (testing "a ladder :fail on a rung the direct pass called :ok is not laundered"
    (let [c (prod/patch->certificate
             a-patch {:iso ok-iso :types ok-types
                      :ladder {:reports [{:rung 2 :key :malli :status :fail
                                          :target 'foo.bar}]}})]
      (is (= :refuted (:verdict c)))
      (is (= :structural (:tier c)))))
  (testing "a skipped ladder rung neither passes nor erases direct evidence"
    (is (= :malli (:tier (prod/patch->certificate
                          a-patch {:iso ok-iso :types ok-types
                                   :ladder {:reports [{:rung 3 :key :typed
                                                       :status :skip
                                                       :target 'foo.bar}]}})))))
  (testing "certificates with ladder evidence conform to the schema"
    (is (m/validate vschema/Certificate
                    (prod/patch->certificate
                     a-patch {:iso ok-iso :types ok-types :ladder ladder-ok})))))

(deftest ladders-fold-with-meet-across-targets
  (testing "disjoint rungs from different targets merge"
    (is (= {:typed :ok :generative :ok}
           (prod/ladders->statuses
            [{:reports [{:rung 3 :key :typed :status :ok :target 'a}]}
             {:reports [{:rung 4 :key :generative :status :ok :target 'b}]}]))))
  (testing "a :fail for a rung in ANY target dominates an :ok in another —
            one broken ns refutes the whole batch's rung"
    (is (= {:typed :fail}
           (prod/ladders->statuses
            [{:reports [{:rung 3 :key :typed :status :ok :target 'a}]}
             {:reports [{:rung 3 :key :typed :status :fail :target 'b}]}]))))
  (testing ":skip never erases an :ok from another target"
    (is (= {:typed :ok}
           (prod/ladders->statuses
            [{:reports [{:rung 3 :key :typed :status :skip :target 'a}]}
             {:reports [{:rung 3 :key :typed :status :ok :target 'b}]}]))))
  (testing "empty input is empty evidence, not a pass"
    (is (= {} (prod/ladders->statuses [])))))

(deftest ladder-fold-is-fail-closed-within-one-target
  (testing "a :fail and a later :ok for the same rung in ONE ladder stay :fail
            (counterexample shrunk by ladders->statuses-fail-dominates)"
    (is (= {:typed :fail}
           (prod/ladder->statuses
            {:reports [{:rung 3 :key :typed :status :fail :target 'a}
                       {:rung 3 :key :typed :status :ok :target 'a}]})))
    (is (= {:typed :fail}
           (prod/ladders->statuses
            [{:reports [{:rung 3 :key :typed :status :fail :target 'a}
                        {:rung 3 :key :typed :status :ok :target 'a}]}])))))

;; THEOREM: folding generated LadderReports yields one status per ladder tier,
;; and a tier any report failed stays :fail. Generating over LadderReport is the
;; regression guard for an earlier bug report: its :target used to be a
;; bare :any, whose unbounded generator OOMed test.check before the subject ran.
(hst/deftrifecta-from-schema ladders->statuses-fail-dominates
  hive-carto.cartography.verify.producer/ladders->statuses
  {:in       [:sequential {:gen/max 6} vschema/LadderReport]
   :out      [:map-of :keyword vschema/VerifyStatus]
   :rel      (fn [in out]
               (let [tiers (set prod/ladder-order)
                     rs    (filter (comp tiers :key) (mapcat :reports in))]
                 (and (= (set (keys out)) (set (map :key rs)))
                      (every? (fn [{k :key s :status}]
                                (if (= :fail s) (= :fail (get out k)) true))
                              rs))))
   :mutation true
   :num-tests 200})