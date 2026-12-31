;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.inject-dependency-scan-test
  "Coverage for the `inject-dependency` recipe: what it reports, what it
   refuses, and the fact that it does NOT re-report another recipe's territory.

   Three things are pinned separately, because they fail for different reasons:
   the vocabulary split (a component root vs a built-in effect root), the seam
   classification (no collaborator parameter vs a half-applied one), and the
   review-only contract at the apply pipeline's default threshold."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.recipes.apply-harness :as harness]
            [hive-carto.cartography.recipes.builtin]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-carto.cartography.recipes.inject-dependency-scan :as dip]
            [hive-shape.rewrite.effect-vocab :as vocab]))

;; =============================================================================
;; Vocabulary fixture
;; =============================================================================

(def ^:private test-scope
  "Scope key the fixture's component roots are registered under. A scope of its
   own, so the registration never leaks into ::global or another test."
  ::inject-dependency-test)

(def ^:private component-roots
  "The component roots this test declares. The BUILT-IN vocabulary holds none:
   every built-in root is clojure.core, clojure.java, a clock or a socket, which
   `component-qn?` excludes on purpose. A project declares its own components
   through `vocab/register-provider!`, exactly as here."
  {"acme.db/read"     :io
   "acme.db/transact" :io
   "acme.store/read"  :io})

(defn- with-component-vocabulary
  "Register `component-roots` under `test-scope` and bind it as the active scope
   for the test body; remove them afterwards."
  [f]
  (vocab/register-provider! component-roots {:scope test-scope})
  (try
    (binding [vocab/*scope* test-scope] (f))
    (finally (vocab/unregister-provider! component-roots test-scope))))

(use-fixtures :each with-component-vocabulary)

;; =============================================================================
;; Fixture namespace
;; =============================================================================

(def ^:private fixture
  "A namespace covering every path the scanner distinguishes: an unanchored
   component dependency, a half-applied seam, a fully parameterised (clean) fn,
   a defn whose only effects are built-in core roots (make-pure's territory),
   and a clock call (ttrack's)."
  (str "(ns fixture.inject-dependency)\n"
       "\n"
       ";; unanchored: reaches a component through a namespace\n"
       "(defn find-order [id]\n"
       "  (db/read id))\n"
       "\n"
       ";; half-applied: one collaborator is a parameter, another is not\n"
       "(defn place [fetch sku]\n"
       "  (db/transact {:sku sku :price (fetch sku)}))\n"
       "\n"
       ";; clean: the only collaborator IS the parameter\n"
       "(defn price-of [fetch sku]\n"
       "  (fetch sku))\n"
       "\n"
       ";; make-pure's territory: built-in core roots, no component\n"
       "(defn tally [a]\n"
       "  (swap! a inc)\n"
       "  (println a))\n"
       "\n"
       ";; ttrack's territory: a clock, not a component\n"
       "(defn stamp []\n"
       "  (System/currentTimeMillis))\n"))

(defn- hits-of [source] (dip/scan-source source))

(defn- hit-named
  "The hit whose enclosing defn is named `n`."
  [source n]
  (first (filter #(= n (:enclosing-fn %)) (hits-of source))))

(defn- kind-of [source n] (get-in (hit-named source n) [:classification :kind]))

;; =============================================================================
;; Detection
;; =============================================================================

(deftest detects-an-unanchored-component-dependency
  (testing "the defn reaches a component and takes no parameter for it"
    (let [hit (hit-named fixture "find-order")]
      (is (some? hit))
      (is (= :unanchored-effect-dependency (:kind (:classification hit))))
      (is (= ["db/read"] (get-in hit [:classification :details :component-calls]))))))

(deftest detects-a-half-applied-seam
  (testing "one collaborator is already a parameter; the other is not"
    (let [hit (hit-named fixture "place")]
      (is (= :asymmetric-seam (:kind (:classification hit))))
      (is (= ["db/transact"] (get-in hit [:classification :details :component-calls])))
      (is (= ["fetch"] (get-in hit [:classification :details :injected]))))))

;; =============================================================================
;; Refusals: work already done, and another recipe's territory
;; =============================================================================

(deftest a-fully-parameterised-defn-is-clean
  (testing "the only collaborator is the parameter: nothing to inject"
    (is (nil? (hit-named fixture "price-of")))))

(deftest built-in-core-effects-are-not-dependencies
  (testing "atom/swap!/println belong to make-pure, not to DIP"
    (is (nil? (hit-named fixture "tally")))))

(deftest a-clock-is-not-a-component
  (testing "System/currentTimeMillis is ttrack-port-* territory"
    (is (nil? (hit-named fixture "stamp")))))

(deftest a-namespace-qualified-call-that-is-not-a-root-is-not-a-hit
  (testing "an arbitrary ns-qualified call is not a dependency just by shape"
    (is (nil? (hit-named "(ns a)\n(defn f [x] (helper/other x))\n" "f")))))

;; =============================================================================
;; The vocabulary split
;; =============================================================================

(deftest component-tags-excludes-platform-and-builtin-roots
  (let [tags (dip/component-tags)]
    (testing "built-in effect roots are excluded"
      (is (nil? (get tags "swap!")))
      (is (nil? (get tags "println")))
      (is (nil? (get tags "slurp")))
      (is (nil? (get tags "currentTimeMillis"))))
    (testing "a component root registered in the effective vocabulary is kept"
      (is (= :io (get tags "read")))
      (is (= :io (get tags "transact"))))
    (testing "outside the registering scope the component roots are absent"
      (is (nil? (get (dip/component-tags (vocab/effective-roots :hive-shape.rewrite.effect-vocab/global))
                     "transact"))))))

(deftest component-qn?-splits-a-component-from-a-platform-call
  (testing "a real namespace of another component"
    (is (true? (dip/component-qn? "hive.store.core/read"))))
  (testing "platform namespaces and bare classes"
    (is (false? (dip/component-qn? "clojure.core/swap!")))
    (is (false? (dip/component-qn? "java.time.Instant/now")))
    (is (false? (dip/component-qn? "System/currentTimeMillis")))
    (is (false? (dip/component-qn? nil)))))

;; =============================================================================
;; Review-only contract
;; =============================================================================

(deftest every-suggestion-is-review-only
  (testing "no hit offers a body: an arity change is not a local edit"
    (let [hits (hits-of fixture)]
      (is (seq hits))
      (doseq [hit hits]
        (is (nil? (get-in hit [:suggestion :new-body])) (pr-str hit))
        (is (str/starts-with? (get-in hit [:suggestion :reason]) "inject-dependency:")
            (pr-str hit))))))

(deftest the-default-apply-is-a-no-op
  (testing "nothing is mutated at the pipeline's 0.85 threshold"
    (is (= fixture (harness/apply-recipe-to-source :inject-dependency fixture))))
  (testing "and even an explicit low threshold mutates nothing"
    (is (= fixture (harness/apply-recipe-to-source :inject-dependency fixture
                                                  {:threshold 0.0})))))

(deftest confidences-sit-under-the-auto-approve-threshold
  (is (< dip/unanchored-confidence 0.85))
  (is (< dip/asymmetric-confidence 0.85))
  (is (= [] (harness/approved-matches
             (harness/scan-matches :inject-dependency fixture)))))

;; =============================================================================
;; Gates
;; =============================================================================

(deftest unparseable-source-yields-no-hits
  (is (= [] (dip/scan-source "(defn broken ["))))

(deftest blank-or-missing-input-is-empty
  (is (= [] (dip/scan-source "")))
  (is (= [] (dip/scan-source nil))))

(deftest scan-file-reports-a-missing-path-loudly
  (is (some? (:error (dip/scan-file {}))))
  (is (some? (:error (dip/scan-file {:file "/nonexistent/nope.clj"})))))

(deftest scan-file-reads-a-real-file
  (let [tmp (doto (java.io.File/createTempFile "inject-dependency" ".clj")
              (.deleteOnExit))
        path (.getAbsolutePath tmp)]
    (spit tmp "(ns probe)\n(defn f [x] (store/read x))\n")
    (let [hit (first (dip/scan-file {:file path}))]
      (is (= path (:file hit)))
      (is (= "f" (:enclosing-fn hit))))))

;; =============================================================================
;; Registration
;; =============================================================================

(deftest recipe-is-registered-review-only
  (testing "discoverable by name, beside the builtins"
    (let [entry (registry/get-recipe "inject-dependency")]
      (is (some? entry))
      (is (fn? (:scan-fn entry)))
      (is (seq (:patterns entry)))
      (is (str/includes? (:description entry) "REVIEW-ONLY")))))
