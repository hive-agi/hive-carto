;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.rationale-in-code-test
  "Coverage for the :rationale-in-code detector.

   Layers:
     1. registry roundtrip — loading the ns registers the detector.
     2. classifier — signal detection + noisy-or confidence, and the
        precision guards (terse contracts stay clean; :prose-heavy alone is
        not a trigger).
     3. malli output schema — every emitted row validates.
     4. run-fn over an injected `RationaleSource` stub — expected forms
        flagged, docstrings collected once per file."
  (:require [clojure.test :refer [deftest testing is]]
            [malli.core :as m]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.rationale-in-code :as rid]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest registers-itself
  (testing "loading the ns registers :rationale-in-code"
    (let [entry (detectors/get-detector :rationale-in-code)]
      (is (some? entry))
      (is (= "rationale-in-code" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest listed
  (testing "list-detectors enumerates the detector"
    (is (contains? (into #{} (map :name) (detectors/list-detectors))
                   "rationale-in-code"))))

;; =============================================================================
;; Classifier
;; =============================================================================

(deftest detect-signals-per-class
  (testing "each signal class fires on a representative docstring"
    (is (contains? (rid/detect-signals "We chose the batch path because it was faster.")
                   :why-marker))
    (is (contains? (rid/detect-signals "Root cause: the bug bit us under load.")
                   :bug-narrative))
    (is (contains? (rid/detect-signals "Fixed 2026-01-02, see decision above.")
                   :provenance))
    (is (contains? (rid/detect-signals "Commit deadbe1 introduced the regression.")
                   :provenance))
    (is (contains? (rid/detect-signals "This is the seam for the DIP boundary.")
                   :design-narration))
    (is (contains? (rid/detect-signals "Layout:\n  +----+----+\n  | a  | b  |\n  +----+----+")
                   :ascii-diagram))))

(deftest terse-contract-is-clean
  (testing "a terse contract trips no content signal (axiom permits it)"
    (is (empty? (rid/detect-signals
                 "Return the sum of xs. Count-preserving. Idempotent.")))
    (is (nil? (rid/classify {:qn "a/f" :file "a.clj" :line 1 :type "defn"}
                            "Return the sum of xs. Count-preserving. Idempotent.")))))

(deftest prose-heavy-alone-is-not-a-trigger
  (testing "a long docstring with no content marker is not flagged"
    (let [long-doc (clojure.string/join
                    "\n" ["Line one describing the argument shape."
                          "Line two on the return value."
                          "Line three on ordering." "Line four."
                          "Line five." "Line six." "Line seven."
                          "Line eight." "Line nine."])]
      (is (contains? (rid/detect-signals long-doc) :prose-heavy))
      (is (nil? (rid/classify {:qn "a/f" :file "a.clj" :line 1 :type "defn"}
                              long-doc))
          "prose-heavy without a content signal must not emit a finding"))))

(deftest prose-heavy-boosts-once-content-fires
  (testing "prose-heavy raises confidence when a content signal already fired"
    (let [short-doc "We chose this because it is faster."
          long-doc  (str short-doc "\n" (clojure.string/join
                                         "\n" (repeat 9 "More prose narrating the decision at length.")))
          short-sig (rid/detect-signals short-doc)
          long-sig  (rid/detect-signals long-doc)]
      (is (= #{:why-marker} short-sig))
      (is (= #{:why-marker :prose-heavy} long-sig))
      (is (> (rid/confidence-of long-sig) (rid/confidence-of short-sig))))))

(deftest confidence-is-noisy-or
  (testing "two signals outrank one; confidence stays within [0,1]"
    (is (< (rid/confidence-of #{:why-marker})
           (rid/confidence-of #{:why-marker :bug-narrative})))
    (is (<= 0.0 (rid/confidence-of #{:why-marker :bug-narrative :provenance
                                     :design-narration :prose-heavy :ascii-diagram})
            1.0))))

;; =============================================================================
;; Output schema
;; =============================================================================

(deftest finding-conforms-to-schema
  (testing "a classified finding validates against finding-schema"
    (let [finding (rid/classify {:qn "app.a/why-fn" :file "a.clj" :line 12
                                 :type "defn"}
                                "We chose the batch path because the store was slow.")]
      (is (some? finding))
      (is (m/validate rid/finding-schema finding))
      (is (contains? (:signals finding) :why-marker))
      (is (= "a.clj" (:file finding)))
      (is (string? (:excerpt finding))))))

;; =============================================================================
;; run-fn over an injected source seam
;; =============================================================================

(defrecord StubSource [rows file->docs collect-calls]
  rid/RationaleSource
  (enumerate-forms [_ _scope] rows)
  (docstrings-for-file [_ file]
    (swap! collect-calls conj file)
    (get file->docs file {})))

(def ^:private rows
  [{:qn "app.a/why-fn" :file "a.clj" :line 10 :type "defn"}
   {:qn "app.a/terse"  :file "a.clj" :line 20 :type "defn"}
   {:qn "app.b/bug-fn" :file "b.clj" :line 5  :type "defn"}
   {:qn "app.b/plain"  :file "b.clj" :line 9  :type "defn"}])

(def ^:private file->docs
  {"a.clj" {"why-fn" "We chose this path because the naive one turned out slow."
            "terse"  "Return the sum. Idempotent."}
   "b.clj" {"bug-fn" "Root cause: the bug bit us on 2026-01-02."}})

(defn- stub []
  (->StubSource rows file->docs (atom [])))

(deftest run-fn-flags-rationale-only
  (testing "run-fn flags docstrings with rationale, skips terse / missing"
    (let [src     (stub)
          results (rid/run-fn {:scope "fixture"} src)]
      (is (rid/valid-output? results) "output validates against the malli schema")
      (is (= #{"app.a/why-fn" "app.b/bug-fn"} (set (map :qn results))))
      (is (every? #(<= 0.0 (:confidence %) 1.0) results))
      (is (apply >= (map :confidence results))
          "results are sorted by confidence descending"))))

(deftest run-fn-collects-docstrings-once-per-file
  (testing "docstrings are pulled once per file, not per form"
    (let [src (stub)]
      (rid/run-fn {:scope "fixture"} src)
      (is (= #{"a.clj" "b.clj"} (set @(:collect-calls src))))
      (is (= 2 (count @(:collect-calls src)))
          "one structural outline per distinct file"))))

(deftest blank-scope-returns-empty
  (testing "nil/blank scope yields [] without touching the source"
    (let [src (stub)]
      (is (= [] (rid/run-fn {:scope "   "} src)))
      (is (= [] (rid/run-fn {:scope nil} src)))
      (is (= [] (rid/run-fn {})))
      (is (empty? @(:collect-calls src))))))
