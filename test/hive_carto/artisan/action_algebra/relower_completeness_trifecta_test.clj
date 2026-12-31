;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.relower-completeness-trifecta-test
  "Trifecta for the reverse-action completeness guard (AA-RENAME-INVERSE,
   mem 20260612214139-1015e2c0). A reverse-rename re-lowered at undo time
   against a STALE caller graph drops caller ops and touches FEWER forms than
   the forward rename did; `invert/relowered-covers-forward?` is the gate that
   rejects it so `undo` falls back to the byte-exact frozen inverse instead of
   committing a half-rename. Pure target -> golden + mutation + property, no IO."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.action-algebra.invert :as invert]))

;; ---------------------------------------------------------------------------
;; Builders — patches with N form-touching (replace) ops
;; ---------------------------------------------------------------------------

(defn- rf [qn]
  (patch/carto-patch :patch/replace-form {:qn qn :new-body "(defn x [] 1)"}))

(defn- n-op-patch [qns]
  (apply patch/concat-patch (map rf qns)))

;; ---------------------------------------------------------------------------
;; Trifecta: the completeness gate over [forward inverse] patch pairs
;;   relowered-covers-forward-golden     — exact verdicts per case
;;   relowered-covers-forward-mutations  — always-true / strict-equal / always-false killed
;; ---------------------------------------------------------------------------

(deftrifecta relowered-covers-forward
  hive-carto.artisan.action-algebra.invert/relowered-covers-forward?
  {:apply?      true
   :golden-path "test/golden/action-algebra/relower-covers.edn"
   :cases
   {:complete         [(n-op-patch ["g/def" "g/caller"]) (n-op-patch ["g/def" "g/caller"])]
    :incomplete-stale [(n-op-patch ["g/def" "g/caller"]) (n-op-patch ["g/def"])]
    :over-covers      [(n-op-patch ["g/def" "g/caller"]) (n-op-patch ["g/def" "g/caller" "g/added"])]
    :single-no-caller [(n-op-patch ["g/def"]) (n-op-patch ["g/def"])]}
   :mutations
   [["always-true"  (fn [_ _] true)]
    ["strict-equal" (fn [f i] (= (invert/count-form-ops i) (invert/count-form-ops f)))]
    ["always-false" (fn [_ _] false)]]})

;; ---------------------------------------------------------------------------
;; Property: covers? <=> inverse-op-count >= forward-op-count
;; ---------------------------------------------------------------------------

(defspec covers-iff-inverse-op-count-ge-forward 200
  (prop/for-all [fwd-n (gen/choose 0 6)
                 inv-n (gen/choose 0 6)]
    (let [fwd (n-op-patch (map #(str "g/f" %) (range fwd-n)))
          inv (n-op-patch (map #(str "g/i" %) (range inv-n)))]
      (= (>= inv-n fwd-n)
         (invert/relowered-covers-forward? fwd inv)))))

;; ---------------------------------------------------------------------------
;; Units — the exact AA-RENAME-INVERSE bug signature
;; ---------------------------------------------------------------------------

(deftest stale-relowering-of-rename-is-rejected
  (testing "forward renamed def + caller (2 ops); stale re-lower hit only the def (1 op)"
    (let [forward (n-op-patch ["sentinel/hostname" "sentinel/make-payload"])
          stale   (n-op-patch ["sentinel/local-hostname"])]
      (is (= 2 (invert/count-form-ops forward)))
      (is (= 1 (invert/count-form-ops stale)))
      (is (false? (invert/relowered-covers-forward? forward stale))
          "an incomplete reverse-rename must be rejected so undo restores byte-exact"))))

(deftest complete-relowering-is-accepted
  (testing "a re-lowering that covers every forward site passes the gate"
    (let [forward (n-op-patch ["a/def" "a/c1" "a/c2"])
          full    (n-op-patch ["a/def" "a/c1" "a/c2"])]
      (is (true? (invert/relowered-covers-forward? forward full))))))

(deftest count-form-ops-counts-form-touching-ops
  (is (= 1 (invert/count-form-ops (rf "a/x"))))
  (is (= 3 (invert/count-form-ops (n-op-patch ["a/x" "a/y" "a/z"])))))
