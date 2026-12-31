;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.dyn-dispatch-test
  "Tests for the :dyn-dispatch detector.

   Three layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :dyn-dispatch with a valid :run-fn under the core registry.

     2. Pure predicates / scoring — has-default?, default-method?,
        score-multi exercised on synthetic inputs.

     3. Pure aggregation — multis->candidates over synthetic
        {multi-qn -> {:file :line :methods}} maps; asserts canonical
        row shape, drop-when-default, confidence band by method count."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.mutation :as mut]
            [hive-test.properties :as props]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.dyn-dispatch :as dd]))

;; =============================================================================
;; Addressing — a defmethod's qn is NOT its multi's
;; =============================================================================

(deftest a-defmethod-qn-splits-into-multi-and-dispatch
  (testing "carto addresses a defmethod as ns/name::dispatch, rendering the
            dispatch value without its leading colon"
    (is (= ["acme.smells.dispatch/ok-describe" "default"]
           (dd/defmethod-qn->parts "acme.smells.dispatch/ok-describe::default")))
    (is (= ["acme.smells.dispatch/settle" "pix"]
           (dd/defmethod-qn->parts "acme.smells.dispatch/settle::pix"))))
  (testing "the split is on the FIRST separator, so an auto-resolved dispatch
            keyword keeps its own qualification"
    (is (= ["hive.emit/emit-form" "poly/defrecord-stub"]
           (dd/defmethod-qn->parts "hive.emit/emit-form::poly/defrecord-stub"))))
  (testing "a qn with no separator still buckets under its multi — a row from
            an index predating this addressing is not dropped"
    (is (= ["legacy.ns/handle" nil] (dd/defmethod-qn->parts "legacy.ns/handle")))))

(deftest the-default-method-is-detectable-from-the-qn-alone
  (testing "the index renders :default as \"default\", with no leading colon.
            Reading it off the qn needs no IO and survives an unreadable source"
    (is (dd/has-default? [{:dispatch-text "default"}]))
    (is (dd/has-default? [{:dispatch-val ":default"}]))
    (is (not (dd/has-default? [{:dispatch-text "pix" :dispatch-val ":pix"}])))))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest dyn-dispatch-registers-itself
  (testing "loading dyn-dispatch ns registers :dyn-dispatch with the core registry"
    (let [entry (detectors/get-detector :dyn-dispatch)]
      (is (some? entry) "registry must contain :dyn-dispatch")
      (is (= "dyn-dispatch" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest a-multi-with-a-default-is-distinguished-from-one-without
  (testing "measured on acme-smells: this detector reported :method-count 0 for
            EVERY defmulti and flagged both — `settle` (3 methods, no default)
            and `ok-describe` (2 methods AND a default) — with the same reason
            string. Bucketing by the raw defmethod :qn put every method in a
            bucket no defmulti looks up, so the one distinction the detector
            exists to draw was the one it could not draw"
    (let [d       "/home/charlie/PP/hive/acme-smells/src/acme/smells/dispatch.clj"
          multis  [{:qn "acme.smells.dispatch/settle"      :file d :line 37 :type "defmulti"}
                   {:qn "acme.smells.dispatch/ok-describe" :file d :line 70 :type "defmulti"}]
          methods [{:qn "acme.smells.dispatch/settle::pix"          :file d :line 41 :type "defmethod"}
                   {:qn "acme.smells.dispatch/settle::boleto"       :file d :line 42 :type "defmethod"}
                   {:qn "acme.smells.dispatch/settle::card"         :file d :line 43 :type "defmethod"}
                   {:qn "acme.smells.dispatch/ok-describe::pix"     :file d :line 74 :type "defmethod"}
                   {:qn "acme.smells.dispatch/ok-describe::boleto"  :file d :line 75 :type "defmethod"}
                   {:qn "acme.smells.dispatch/ok-describe::default" :file d :line 76 :type "defmethod"}]
          results (with-redefs [cq/carto-search
                                (fn [{:keys [form-type]}]
                                  (case form-type
                                    "defmulti"  multis
                                    "defmethod" methods
                                    []))]
                    (dd/run-fn {:scope "acme-smells"}))]
      (is (= ["acme.smells.dispatch/settle"] (mapv :qn results))
          "ok-describe HAS a :default and must be silent")
      (is (= 3 (:method-count (first results)))
          "its three sibling methods are found, not zero")
      (is (= 0.7 (:confidence (first results)))
          "N >= 3 is the active-multimethod band — unreachable while the count
           was always zero"))))

(deftest dyn-dispatch-listed
  (testing "list-detectors enumerates :dyn-dispatch"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "dyn-dispatch")))))

;; =============================================================================
;; Pure predicates
;; =============================================================================

(deftest default-method?-detects-keyword
  (is (true? (dd/default-method? :default)))
  (is (false? (dd/default-method? :foo)))
  (is (false? (dd/default-method? nil)))
  (is (false? (dd/default-method? "default"))))

(def ^:private alias-qualified-defmethod-src
  "(defmethod handle ::cmd/create [_ m] m)")

(def ^:private default-defmethod-src
  "(defmethod handle :default [_ m] m)")

(deftest defmethod-dispatch-val-alias-qualified
  (testing "alias-qualified dispatch keyword survives as verbatim source text"
    (is (= "::cmd/create"
           (#'dd/defmethod-dispatch-val alias-qualified-defmethod-src))
        "z/sexpr would render this as :??_cmd_??/create")))

(deftest defmethod-dispatch-val-default
  (testing ":default dispatch value comes back as its text form"
    (is (= ":default" (#'dd/defmethod-dispatch-val default-defmethod-src)))
    (is (true? (dd/default-method?
                (#'dd/defmethod-dispatch-val default-defmethod-src)))
        "the text form must still satisfy default-method?"))
  (testing "absent / unparseable content yields nil"
    (is (nil? (#'dd/defmethod-dispatch-val nil)))
    (is (nil? (#'dd/defmethod-dispatch-val "")))
    (is (nil? (#'dd/defmethod-dispatch-val "(defmethod handle")))))

(deftest default-method?-text-form
  (testing "the raw source text of :default counts as the default method"
    (is (true? (dd/default-method? ":default")))
    (is (false? (dd/default-method? "default")))
    (is (false? (dd/default-method? "::cmd/create"))))
  (testing "has-default? over text-form dispatch values"
    (is (true? (dd/has-default? [{:dispatch-val "::cmd/create"}
                                 {:dispatch-val ":default"}])))
    (is (false? (dd/has-default? [{:dispatch-val "::cmd/create"}
                                  {:dispatch-val ":a"}])))))

(deftest has-default?-empty
  (is (false? (dd/has-default? []))))

(deftest has-default?-no-default
  (is (false? (dd/has-default? [{:dispatch-val :a} {:dispatch-val :b}]))))

(deftest has-default?-with-default
  (is (true? (dd/has-default?
              [{:dispatch-val :a} {:dispatch-val :default}]))))

;; =============================================================================
;; Confidence scoring
;; =============================================================================

(deftest score-multi-band
  (testing "method count >= 3 -> 0.7"
    (is (= 0.7 (dd/score-multi 3)))
    (is (= 0.7 (dd/score-multi 5)))
    (is (= 0.7 (dd/score-multi 100))))
  (testing "method count <= 2 -> 0.5"
    (is (= 0.5 (dd/score-multi 0)))
    (is (= 0.5 (dd/score-multi 1)))
    (is (= 0.5 (dd/score-multi 2)))))

;; =============================================================================
;; multis->candidates aggregation
;; =============================================================================

(defn- canonical-row?
  [r]
  (and (map? r)
       (string? (:qn r))
       (number? (:confidence r))
       (<= 0.0 (:confidence r) 1.0)
       (or (nil? (:file r)) (string? (:file r)))
       (or (nil? (:line r)) (integer? (:line r)))
       (or (nil? (:reason r)) (string? (:reason r)))))

(deftest multis->candidates-empty
  (is (= [] (dd/multis->candidates {}))))

(deftest multis->candidates-skips-when-default-present
  (let [input {"my.ns/foo"
               {:file "/x.clj" :line 1
                :methods [{:dispatch-val :a}
                          {:dispatch-val :default}]}}]
    (is (= [] (dd/multis->candidates input))
        "multi with :default method is not flagged")))

(deftest multis->candidates-flags-missing-default
  (let [input {"my.ns/foo"
               {:file "/x.clj" :line 7
                :methods [{:dispatch-val :a}
                          {:dispatch-val :b}
                          {:dispatch-val :c}]}}
        out   (dd/multis->candidates input)]
    (is (= 1 (count out)))
    (let [r (first out)]
      (is (canonical-row? r))
      (is (= "my.ns/foo" (:qn r)))
      (is (= 3 (:method-count r)))
      (is (= 0.7 (:confidence r)) "3 methods -> 0.7")
      (is (= 7 (:line r)))
      (is (= "/x.clj" (:file r))))))

(deftest multis->candidates-low-method-count-confidence
  (let [input {"my.ns/foo"
               {:file "/x.clj" :line 1
                :methods [{:dispatch-val :a}]}}
        r     (first (dd/multis->candidates input))]
    (is (= 1 (:method-count r)))
    (is (= 0.5 (:confidence r)))))

(deftest multis->candidates-zero-methods
  (let [input {"my.ns/foo"
               {:file "/x.clj" :line 1
                :methods []}}
        r     (first (dd/multis->candidates input))]
    (is (canonical-row? r))
    (is (= 0 (:method-count r)))
    (is (= 0.5 (:confidence r)))))

(deftest multis->candidates-multiple
  (let [input {"a/x" {:file "/a.clj" :line 1
                      :methods [{:dispatch-val :a} {:dispatch-val :b}]}
               "b/y" {:file "/b.clj" :line 2
                      :methods [{:dispatch-val :default}]}
               "c/z" {:file "/c.clj" :line 3
                      :methods [{:dispatch-val :a}
                                {:dispatch-val :b}
                                {:dispatch-val :c}
                                {:dispatch-val :d}]}}
        out   (dd/multis->candidates input)]
    (is (= 2 (count out)) "only multis without :default surface")
    (is (every? canonical-row? out))
    (is (= #{"a/x" "c/z"} (into #{} (map :qn) out)))))

;; =============================================================================
;; run-fn smoke
;; =============================================================================

(deftest run-fn-empty-scope
  (testing "blank/nil scope yields empty vec rather than throwing"
    (is (= [] (dd/run-fn {})))
    (is (= [] (dd/run-fn {:scope nil})))
    (is (= [] (dd/run-fn {:scope "   "})))))

;; =============================================================================
;; Property layer (hive-test trifecta) — generative invariants
;; =============================================================================

(def gen-dispatch-val
  (gen/one-of [(gen/return :default)
               (gen/elements [:a :b :c :foo :bar])
               gen/string-alphanumeric
               gen/small-integer]))

(def gen-method
  (gen/fmap (fn [dv] {:dispatch-val dv :line 1 :file "/x.clj"})
            gen-dispatch-val))

(defspec has-default?-iff-some-default 200
  (prop/for-all [methods (gen/vector gen-method 0 8)]
    (= (dd/has-default? methods)
       (boolean (some (fn [m] (= :default (:dispatch-val m))) methods)))))

(defspec score-multi-band-correct 200
  (prop/for-all [n (gen/such-that (complement neg?) gen/small-integer 100)]
    (let [s (dd/score-multi n)]
      (and (or (= 0.5 s) (= 0.7 s))
           (if (>= n 3)
             (= 0.7 s)
             (= 0.5 s))))))

(defspec multis->candidates-skips-when-default 100
  (prop/for-all [methods (gen/vector gen-method 1 5)]
    (let [methods' (conj methods {:dispatch-val :default :line 99 :file "/y"})
          input    {"ns/foo" {:file "/x" :line 1 :methods methods'}}]
      (= [] (dd/multis->candidates input)))))

(defspec multis->candidates-canonical-shape 100
  (prop/for-all [methods (gen/vector
                          (gen/fmap (fn [dv] {:dispatch-val dv :line 1 :file "/x"})
                                    (gen/elements [:a :b :c :d :e]))
                          1 5)]
    (let [input {"ns/foo" {:file "/x" :line 7 :methods methods}}
          rows  (dd/multis->candidates input)]
      (and (= 1 (count rows))
           (canonical-row? (first rows))
           (= "ns/foo" (:qn (first rows)))
           (= (count methods) (:method-count (first rows)))))))

(props/defprop-total has-default?-total
  dd/has-default?
  (gen/vector gen-method 0 10)
  {:num-tests 200})

(props/defprop-total score-multi-total
  dd/score-multi
  (gen/such-that number? gen/small-integer 100)
  {:num-tests 200})

;; =============================================================================
;; Mutation layer (hive-test trifecta)
;; =============================================================================

(mut/deftest-mutations has-default?-mutations-caught
  hive-carto.cartography.detectors.dyn-dispatch/has-default?
  [["always-true"  (fn [_] true)]
   ["always-false" (fn [_] false)]]
  (fn []
    (is (true? (dd/has-default?
                [{:dispatch-val :a} {:dispatch-val :default}]))
        "must be true when :default present — always-false mutant fails")
    (is (false? (dd/has-default?
                 [{:dispatch-val :a} {:dispatch-val :b}]))
        "must be false when no :default — always-true mutant fails")))

(mut/deftest-mutation-witness score-multi-mutation-caught
  hive-carto.cartography.detectors.dyn-dispatch/score-multi
  ;; Mutant: inverted band — small multis flagged louder than big ones.
  (fn [n] (if (>= n 3) 0.5 0.7))
  (fn []
    (is (= 0.7 (dd/score-multi 5))
        "5 methods → 0.7 (active multimethod, real risk)")
    (is (= 0.5 (dd/score-multi 1))
        "1 method → 0.5 (likely WIP)")))
