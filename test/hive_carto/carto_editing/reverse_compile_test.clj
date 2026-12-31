;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.reverse-compile-test
  "Tests for U3.1 Reverse-Compile — structural-spec → Clojure source emission.

   Six layers of coverage:

     1. QN parsing — happy + malformed inputs.
     2. Target-file derivation — ns-string → relative path; dash munging.
     3. emit-ns-form — protocol-ns + alias + ns-doc rendering.
     4. emit-record-form — fields, method-specs, method-bodies, missing →
        throw stub fallback.
     5. emit-defmethod-form — factory-mm + dispatch-key + ctor arity from
        :fields.
     6. reverse-compile — happy path mirrors `modularity.clj` shape;
        every error branch; round-trip via shape-index sigs; emitted
        source parses end-to-end via `read`.

   No carto-store coupling — every test runs against in-memory data."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-carto.carto-editing.reverse-compile :as rc]))

;; =============================================================================
;; QN parsing
;; =============================================================================

(deftest parse-protocol-qn-happy
  (is (= {:ns "a.b" :name "IFoo"}
         (rc/parse-protocol-qn "a.b/IFoo")))
  (is (= {:ns "x" :name "Y"}
         (rc/parse-protocol-qn "x/Y")))
  (is (= {:ns "h-k.c-e.s.protocols" :name "IClusterScorer"}
         (rc/parse-protocol-qn "h-k.c-e.s.protocols/IClusterScorer"))))

(deftest parse-protocol-qn-malformed
  (is (nil? (rc/parse-protocol-qn nil)))
  (is (nil? (rc/parse-protocol-qn "")))
  (is (nil? (rc/parse-protocol-qn "   ")))
  (is (nil? (rc/parse-protocol-qn "no-slash")))
  (is (nil? (rc/parse-protocol-qn "/leading-slash")))
  (is (nil? (rc/parse-protocol-qn "trailing-slash/")))
  (is (nil? (rc/parse-protocol-qn 42))))

(deftest parse-factory-qn-aliased-to-protocol
  (is (= {:ns "a" :name "make"} (rc/parse-factory-qn "a/make")))
  (is (nil? (rc/parse-factory-qn "no-slash"))))

;; =============================================================================
;; Target-file derivation
;; =============================================================================

(deftest derive-target-file-happy
  (is (= "src/a/b/c.clj" (rc/derive-target-file "a.b.c")))
  (is (= "src/hive_carto/artisan/carto/suggest/scorers/spectral.clj"
         (rc/derive-target-file
          "hive-carto.artisan.carto.suggest.scorers.spectral")))
  (is (= "src/foo_bar/baz.clj" (rc/derive-target-file "foo-bar.baz"))))

(deftest derive-target-file-guards
  (is (nil? (rc/derive-target-file nil)))
  (is (nil? (rc/derive-target-file "")))
  (is (nil? (rc/derive-target-file "   "))))

;; =============================================================================
;; emit-ns-form
;; =============================================================================

(deftest emit-ns-form-with-doc
  (let [form (rc/emit-ns-form {:target-ns     "a.b"
                               :ns-doc        "doc"
                               :protocol-ns   "x.y"
                               :require-alias "p"})]
    (is (= 'ns (first form)))
    (is (= 'a.b (second form)))
    (is (= "doc" (nth form 2)))
    (is (= '(:require [x.y :as p]) (nth form 3)))))

(deftest emit-ns-form-no-doc
  (let [form (rc/emit-ns-form {:target-ns     "a.b"
                               :protocol-ns   "x.y"
                               :require-alias "p"})]
    (is (= 'ns (first form)))
    (is (= 'a.b (second form)))
    (is (= '(:require [x.y :as p]) (nth form 2)))))

(deftest emit-ns-form-default-alias
  (let [form (rc/emit-ns-form {:target-ns "a.b" :protocol-ns "x.y"})]
    (is (= '(:require [x.y :as p]) (last form)))))

(deftest emit-ns-form-custom-alias
  (let [form (rc/emit-ns-form {:target-ns     "a.b"
                               :protocol-ns   "x.y"
                               :require-alias "proto"})]
    (is (= '(:require [x.y :as proto]) (last form)))))

;; =============================================================================
;; emit-record-form
;; =============================================================================

(deftest emit-record-form-empty-fields
  (let [form (rc/emit-record-form
              {:impl-name     "Foo"
               :protocol-name "IBar"
               :require-alias "p"
               :method-specs  [{:name 'do-it :argv '[this x]}]
               :method-bodies {'do-it 'x}})]
    (is (= 'defrecord (first form)))
    (is (= 'Foo (second form)))
    (is (= [] (nth form 2)))
    (is (= 'p/IBar (nth form 3)))
    (is (= '(do-it [this x] x) (nth form 4)))))

(deftest emit-record-form-with-fields
  (let [form (rc/emit-record-form
              {:impl-name     "Foo"
               :fields        '[a b]
               :protocol-name "IBar"
               :require-alias "p"
               :method-specs  [{:name 'm :argv '[_]}]
               :method-bodies {'m 1}})]
    (is (= '[a b] (nth form 2)))))

(deftest emit-record-form-multiple-methods
  (let [form (rc/emit-record-form
              {:impl-name     "Multi"
               :protocol-name "IMulti"
               :require-alias "p"
               :method-specs  [{:name 'a :argv '[this]}
                               {:name 'b :argv '[this x]}]
               :method-bodies {'a 1 'b 2}})
        method-a (nth form 4)
        method-b (nth form 5)]
    (is (= '(a [this] 1)   method-a))
    (is (= '(b [this x] 2) method-b))))

(deftest emit-record-form-missing-body-stub
  (let [form        (rc/emit-record-form
                     {:impl-name     "Foo"
                      :protocol-name "IBar"
                      :require-alias "p"
                      :method-specs  [{:name 'score :argv '[this c g]}]
                      :method-bodies {}})
        method-form (nth form 4)
        body        (last method-form)]
    (is (= 'score (first method-form)))
    (is (= '[this c g] (second method-form)))
    (is (= 'throw (first body))
        "missing body becomes a throw stub")
    (is (= 'ex-info (first (second body)))
        "throw wraps an ex-info")))

;; =============================================================================
;; emit-defmethod-form
;; =============================================================================

(deftest emit-defmethod-form-no-fields
  (let [form (rc/emit-defmethod-form
              {:require-alias "p"
               :factory-name  "make-scorer"
               :dispatch-key  :spectral
               :impl-name     "Spectral"
               :fields        []})]
    (is (= 'defmethod (first form)))
    (is (= 'p/make-scorer (second form)))
    (is (= :spectral (nth form 2)))
    (is (= '[_] (nth form 3)))
    (is (= '(->Spectral) (nth form 4)))))

(deftest emit-defmethod-form-with-fields
  (let [form (rc/emit-defmethod-form
              {:require-alias "p"
               :factory-name  "make"
               :dispatch-key  :foo
               :impl-name     "Foo"
               :fields        '[opts]})]
    (is (= '(->Foo opts) (last form)))))

(deftest emit-defmethod-form-default-alias
  (let [form (rc/emit-defmethod-form
              {:factory-name  "make"
               :dispatch-key  :k
               :impl-name     "X"})]
    (is (= 'p/make (second form))
        "default require-alias is \"p\"")))

;; =============================================================================
;; reverse-compile — happy path (mirror modularity.clj shape)
;; =============================================================================

(def modularity-mirror-spec
  "Spec mirroring `modularity.clj` — a no-field IClusterScorer impl."
  {:protocol      "hive-carto.artisan.carto.suggest.protocols/IClusterScorer"
   :impl-name     "Spectral"
   :target-ns     "hive-carto.artisan.carto.suggest.scorers.spectral"
   :factory-mm    "hive-carto.artisan.carto.suggest.protocols/make-scorer"
   :dispatch-key  :spectral
   :method-specs  [{:name 'score
                    :argv '[_ cluster {:keys [edges] :as _graph}]}]
   :method-bodies {'score
                   '{:cohesion    0.0
                     :coupling    1.0
                     :conductance 0.0
                     :size        (count cluster)}}
   :ns-doc        "Spectral scorer."})

(deftest reverse-compile-source-contains-record
  (let [r (rc/reverse-compile modularity-mirror-spec)]
    (is (string? (:source r)))
    ;; pprint may wrap `defrecord` and `Spectral` onto separate lines —
    ;; assert each token, not their adjacency.
    (is (str/includes? (:source r) "defrecord"))
    (is (str/includes? (:source r) "Spectral"))))

(deftest reverse-compile-source-contains-protocol-impl
  (let [r (rc/reverse-compile modularity-mirror-spec)]
    (is (str/includes? (:source r) "p/IClusterScorer"))))

(deftest reverse-compile-source-contains-defmethod
  (let [r (rc/reverse-compile modularity-mirror-spec)]
    ;; pprint may break `defmethod`, `p/make-scorer`, `:spectral` across
    ;; lines — assert each token, not their adjacency.
    (is (str/includes? (:source r) "defmethod"))
    (is (str/includes? (:source r) "p/make-scorer"))
    (is (str/includes? (:source r) ":spectral"))))

(deftest reverse-compile-source-contains-copyright
  (let [r (rc/reverse-compile modularity-mirror-spec)]
    (is (str/includes? (:source r) "SPDX-License-Identifier"))))

(deftest reverse-compile-derives-target-file
  (let [r (rc/reverse-compile modularity-mirror-spec)]
    (is (= "src/hive_carto/artisan/carto/suggest/scorers/spectral.clj"
           (:target-file r)))))

(deftest reverse-compile-explicit-target-file
  (let [r (rc/reverse-compile (assoc modularity-mirror-spec
                                     :target-file "src/x/y.clj"))]
    (is (= "src/x/y.clj" (:target-file r)))))

(deftest reverse-compile-no-diagnostics-when-bodies-supplied
  (let [r (rc/reverse-compile modularity-mirror-spec)]
    (is (empty? (:diagnostics r)))))

(deftest reverse-compile-missing-method-diagnostic
  (let [r (rc/reverse-compile (dissoc modularity-mirror-spec :method-bodies))]
    (is (= [{:kind :missing-method :method 'score}]
           (:diagnostics r)))))

;; =============================================================================
;; Round-trip via shape-index
;; =============================================================================

(deftest reverse-compile-sigs-include-defrecord-form-type
  (let [r (rc/reverse-compile modularity-mirror-spec)]
    (is (contains? (:sigs r) "form-defrecord"))
    (is (contains? (:sigs r) "vis-public"))))

(deftest reverse-compile-sigs-tag-protocol-impl
  (let [r (rc/reverse-compile modularity-mirror-spec)]
    (is (contains? (:sigs r) "defrecord-implementing-1-protocols"))
    (is (contains? (:sigs r) "defrecord-implementing-IClusterScorer"))))

;; =============================================================================
;; Source parses end-to-end (read via PushbackReader)
;; =============================================================================

(deftest reverse-compile-emitted-source-parses
  (let [r     (rc/reverse-compile modularity-mirror-spec)
        src   (:source r)
        rdr   (java.io.PushbackReader. (java.io.StringReader. src))
        forms (loop [acc []]
                (let [f (try (read rdr false ::done)
                             (catch Exception _ ::done))]
                  (if (= f ::done) acc (recur (conj acc f)))))]
    (is (= 3 (count forms))
        "ns + defrecord + defmethod = 3 top-level forms")
    (is (= 'ns        (first (nth forms 0))))
    (is (= 'defrecord (first (nth forms 1))))
    (is (= 'defmethod (first (nth forms 2))))))

(deftest reverse-compile-form-fields-individually-readable
  (let [r (rc/reverse-compile modularity-mirror-spec)]
    (is (= 'ns        (first (:ns-form r))))
    (is (= 'defrecord (first (:record-form r))))
    (is (= 'defmethod (first (:defmethod-form r))))))

;; =============================================================================
;; Error paths — every branch returns a typed :error map, never throws
;; =============================================================================

(deftest reverse-compile-missing-protocol
  (is (= :missing-protocol (:error (rc/reverse-compile {})))))

(deftest reverse-compile-malformed-protocol
  (is (= :malformed-protocol
         (:error (rc/reverse-compile {:protocol "no-slash"})))))

(deftest reverse-compile-missing-impl-name
  (is (= :missing-impl-name
         (:error (rc/reverse-compile {:protocol "a/B"})))))

(deftest reverse-compile-missing-target-ns
  (is (= :missing-target-ns
         (:error (rc/reverse-compile {:protocol  "a/B"
                                      :impl-name "X"})))))

(deftest reverse-compile-missing-factory-mm
  (is (= :missing-factory-mm
         (:error (rc/reverse-compile {:protocol  "a/B"
                                      :impl-name "X"
                                      :target-ns "x.y"})))))

(deftest reverse-compile-malformed-factory-mm
  (is (= :malformed-factory-mm
         (:error (rc/reverse-compile {:protocol   "a/B"
                                      :impl-name  "X"
                                      :target-ns  "x.y"
                                      :factory-mm "no-slash"})))))

(deftest reverse-compile-missing-dispatch-key
  (is (= :missing-dispatch-key
         (:error (rc/reverse-compile {:protocol     "a/B"
                                      :impl-name    "X"
                                      :target-ns    "x.y"
                                      :factory-mm   "a/m"})))))

(deftest reverse-compile-missing-method-specs
  (is (= :missing-method-specs
         (:error (rc/reverse-compile {:protocol     "a/B"
                                      :impl-name    "X"
                                      :target-ns    "x.y"
                                      :factory-mm   "a/m"
                                      :dispatch-key :k})))))

(deftest reverse-compile-empty-method-specs
  (is (= :missing-method-specs
         (:error (rc/reverse-compile {:protocol     "a/B"
                                      :impl-name    "X"
                                      :target-ns    "x.y"
                                      :factory-mm   "a/m"
                                      :dispatch-key :k
                                      :method-specs []})))))

(deftest reverse-compile-never-throws-on-junk
  (is (some? (:error (rc/reverse-compile nil))))
  (is (some? (:error (rc/reverse-compile {:foo :bar}))))
  (is (some? (:error (rc/reverse-compile {:protocol 42})))))
