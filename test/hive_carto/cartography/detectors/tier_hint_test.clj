;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.tier-hint-test
  "Step 1c — footprint-driven tier classification.

   Three layers of coverage:
     - pure heuristic (`classify-footprint`) — no registry, no config
     - registry plumbing (`hint-from-registry`) — round-trip a detector
     - integration with `cache.config/detector-tier` — config wins, hint
       fills the gap, conservative fallback when both are silent."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-cache.config :as cfg]
            [hive-carto.cartography.detectors.core    :as det]
            [hive-carto.cartography.detectors.tier-hint :as th]))

;; =============================================================================
;; Pure heuristic
;; =============================================================================

(deftest classify-footprint-empty-or-nil-is-expensive
  (testing "missing footprint = unknown blast radius = :expensive"
    (is (= :expensive (th/classify-footprint nil)))
    (is (= :expensive (th/classify-footprint {})))))

(deftest classify-footprint-explicit-tier-wins
  (testing "explicit :tier override beats every other rule"
    (is (= :cheap     (th/classify-footprint {:tier :cheap
                                              :form-types #{"defn" "def"
                                                            "defmulti" "defprotocol"
                                                            "deftype"}
                                              :relations  #{:implements}})))
    (is (= :expensive (th/classify-footprint {:tier :expensive
                                              :form-types #{"defn"}
                                              :relations  #{}})))))

(deftest classify-footprint-narrow-is-cheap
  (testing "≤ 3 form-types AND no heavy relations ⇒ :cheap"
    (is (= :cheap (th/classify-footprint
                   {:form-types #{"defn"}
                    :relations  #{}})))
    (is (= :cheap (th/classify-footprint
                   {:form-types #{"defn" "def"}
                    :relations  #{:depends-on}})))
    (is (= :cheap (th/classify-footprint
                   {:form-types #{"defn" "def" "defmulti"}
                    :relations  #{:depends-on}})))))

(deftest classify-footprint-heavy-relation-forces-expensive
  (testing ":implements / :refines / :supersedes / :contradicts ⇒ :expensive"
    (doseq [rel [:implements :refines :supersedes :contradicts]]
      (is (= :expensive
             (th/classify-footprint {:form-types #{"defn"}
                                     :relations  #{rel}}))
          (str "relation " rel " must force expensive tier")))))

(deftest classify-footprint-wide-form-types-forces-expensive
  (testing "≥ 4 form-types ⇒ :expensive even with no relations"
    (is (= :expensive
           (th/classify-footprint
            {:form-types #{"defn" "def" "defmulti" "defprotocol"}
             :relations  #{}})))))

;; =============================================================================
;; Registry plumbing — round-trip a probe detector
;; =============================================================================

(def ^:private probe-key :tier-hint-probe-detector)

(use-fixtures :each
  (fn [f]
    (det/unregister! probe-key)
    (try (f)
         (finally (det/unregister! probe-key)))))

(deftest hint-from-registry-roundtrip
  (testing "narrow footprint ⇒ :cheap"
    (det/register! probe-key
                   {:run-fn    (fn [_] [])
                    :footprint {:form-types #{"defn"}
                                :relations  #{:depends-on}}})
    (is (= :cheap (th/hint-from-registry probe-key)))
    (is (= :cheap (th/hint-from-registry (name probe-key))))))

(deftest hint-from-registry-wide
  (testing "wide footprint ⇒ :expensive"
    (det/register! probe-key
                   {:run-fn    (fn [_] [])
                    :footprint {:form-types #{"defn" "def" "defmulti"
                                              "defprotocol" "deftype"}
                                :relations  #{:implements}}})
    (is (= :expensive (th/hint-from-registry probe-key)))))

(deftest hint-from-registry-unregistered-is-nil
  (testing "unregistered detector ⇒ nil (caller decides fallback)"
    (is (nil? (th/hint-from-registry :tier-hint-not-registered)))))

;; =============================================================================
;; Integration with cache.config/detector-tier
;; =============================================================================

(deftest cfg-detector-tier-honours-config-first
  (testing "explicit config :tiers entry beats any footprint hint"
    (det/register! probe-key
                   {:run-fn    (fn [_] [])
                    ;; footprint says :expensive (heavy relation)…
                    :footprint {:form-types #{"defn"}
                                :relations  #{:implements}}})
    ;; …but config pins it to :cheap.
    (let [orig cfg/get-domain-config]
      (with-redefs
        [cfg/get-domain-config
         (fn
           ([dom]      (let [b (orig dom)]
                         (if (= dom :detector)
                           (assoc-in b [:tiers :cheap] #{probe-key})
                           b)))
           ([dom opts] (let [b (orig dom opts)]
                         (if (= dom :detector)
                           (assoc-in b [:tiers :cheap] #{probe-key})
                           b))))]
        (is (= :cheap (cfg/detector-tier probe-key))
            "config :cheap entry must win over :expensive footprint hint")))))

(deftest cfg-detector-tier-falls-back-to-hint
  (testing "when config is silent, footprint hint classifies the detector"
    (det/register! probe-key
                   {:run-fn    (fn [_] [])
                    :footprint {:form-types #{"defn"}
                                :relations  #{}}})
    ;; Strip config tiers entirely so the fallback path is exercised.
    (let [orig cfg/get-domain-config]
      (with-redefs
        [cfg/get-domain-config
         (fn
           ([dom]      (let [b (orig dom)]
                         (if (= dom :detector)
                           (assoc b :tiers {:cheap #{} :expensive #{}})
                           b)))
           ([dom opts] (let [b (orig dom opts)]
                         (if (= dom :detector)
                           (assoc b :tiers {:cheap #{} :expensive #{}})
                           b))))]
        (is (= :cheap (cfg/detector-tier probe-key))
            "footprint hint must fill the gap when config is silent")))))

(deftest cfg-detector-tier-conservative-fallback
  (testing "unregistered + unconfigured detector ⇒ :expensive"
    ;; No registration here; ensure no pollution from prior tests.
    (det/unregister! probe-key)
    (is (= :expensive (cfg/detector-tier :tier-hint-totally-unknown)))))
