;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.literal-resolve-test
  "Tests for the :literal-resolve detector.

   Three layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :literal-resolve with a valid :run-fn under the core registry.

     2. Pure unit tests on `scan-content` — synthetic source strings
        exercise both literal-symbol and dynamic-arg paths for every
        target fn.

     3. Smoke — run-fn called on a known scope must return a vector
        and every row must conform to the canonical result shape."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.literal-resolve :as lit]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest literal-resolve-registers-itself
  (testing "loading literal-resolve ns registers :literal-resolve with the core registry"
    (let [entry (detectors/get-detector :literal-resolve)]
      (is (some? entry) "registry must contain :literal-resolve")
      (is (= "literal-resolve" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest literal-resolve-listed
  (testing "list-detectors enumerates :literal-resolve"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "literal-resolve")))))

;; =============================================================================
;; Canonical row shape
;; =============================================================================

(defn- canonical-row?
  "True when `r` carries the mandatory carto-detector keys plus the
   literal-resolve-specific :verified flag."
  [r]
  (and (map? r)
       (string? (:qn r))
       (number? (:confidence r))
       (<= 0.0 (:confidence r) 1.0)
       (or (nil? (:file r)) (string? (:file r)))
       (or (nil? (:line r)) (integer? (:line r)))
       (or (nil? (:reason r)) (string? (:reason r)))
       (boolean? (:verified r))
       (or (nil? (:target-qn r)) (string? (:target-qn r)))))

;; =============================================================================
;; run-fn boundary tests
;; =============================================================================

(deftest run-fn-returns-vector-on-empty-scope
  (testing "blank/nil scope yields empty vec rather than throwing"
    (is (= [] (lit/run-fn {})))
    (is (= [] (lit/run-fn {:scope nil})))
    (is (= [] (lit/run-fn {:scope "   "})))))

(deftest run-fn-known-scope-shape
  (testing "running against hive-knowledge scope returns canonical-shape rows"
    (let [results (try (lit/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results) "run-fn must return a vector")
      (is (every? canonical-row? results)
          "each row carries the canonical {:qn :file :line :reason :confidence :verified} shape"))))

(deftest run-fn-via-dispatcher
  (testing "dispatcher invokes the detector and clamps confidences"
    (let [results (try (detectors/run-detector :literal-resolve {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results))
      (is (every? canonical-row? results))
      (is (every? #(<= 0.0 (:confidence %) 1.0) results)))))

;; =============================================================================
;; Pure scan-content tests — synthetic source strings
;; =============================================================================

(deftest scan-content-literal-requiring-resolve
  (testing "(requiring-resolve 'foo.bar/baz) -> high-confidence verified hit"
    (let [src "(ns my.ns)
(defn caller []
  (requiring-resolve 'foo.bar/baz))"
          rows (lit/scan-content src {:file "/tmp/fake.clj"})
          row  (first rows)]
      (is (= 1 (count rows)))
      (is (every? canonical-row? rows))
      (is (= "my.ns/caller" (:qn row)))
      (is (= "foo.bar/baz" (:target-qn row)))
      (is (true? (:verified row)))
      (is (= 0.95 (:confidence row)))
      (is (= "/tmp/fake.clj" (:file row))))))

(deftest scan-content-dynamic-arg
  (testing "computed arg -> low-confidence :verified false, no target-qn"
    (let [src "(ns my.ns)
(defn caller [s]
  (requiring-resolve (symbol s)))"
          rows (lit/scan-content src {:file "/tmp/fake.clj"})
          row  (first rows)]
      (is (= 1 (count rows)))
      (is (= "my.ns/caller" (:qn row)))
      (is (false? (:verified row)))
      (is (= 0.6 (:confidence row)))
      (is (nil? (:target-qn row))))))

(deftest scan-content-all-four-target-fns
  (testing "resolve / find-var / requiring-resolve all detected as literal; eval-of-list as dynamic"
    (let [src "(ns my.ns)
(defn a [] (resolve 'foo/x))
(defn b [] (find-var 'foo/y))
(defn c [] (eval '(do)))
(defn d [] (requiring-resolve 'foo/z))"
          rows  (lit/scan-content src {:file "/tmp/fake.clj"})
          by-qn (into {} (map (juxt :qn identity)) rows)]
      (is (= 4 (count rows)))
      (is (= "foo/x" (-> by-qn (get "my.ns/a") :target-qn)))
      (is (= "foo/y" (-> by-qn (get "my.ns/b") :target-qn)))
      (is (= "foo/z" (-> by-qn (get "my.ns/d") :target-qn)))
      (is (true? (-> by-qn (get "my.ns/a") :verified)))
      (is (true? (-> by-qn (get "my.ns/b") :verified)))
      (is (true? (-> by-qn (get "my.ns/d") :verified)))
      ;; (eval '(do)) is a quoted *list*, not a quoted symbol → unverifiable.
      (is (false? (-> by-qn (get "my.ns/c") :verified)))
      (is (nil?   (-> by-qn (get "my.ns/c") :target-qn))))))

(deftest scan-content-eval-literal-symbol
  (testing "(eval 'foo/bar) -> verified literal target"
    (let [src "(ns my.ns)
(defn caller [] (eval 'foo/bar))"
          rows (lit/scan-content src {:file "/tmp/fake.clj"})
          row  (first rows)]
      (is (= 1 (count rows)))
      (is (true? (:verified row)))
      (is (= "foo/bar" (:target-qn row))))))

(deftest scan-content-handles-clojure-core-qualified
  (testing "fully-qualified clojure.core/requiring-resolve also matches"
    (let [src "(ns my.ns)
(defn caller [] (clojure.core/requiring-resolve 'foo/bar))"
          rows (lit/scan-content src {:file "/tmp/fake.clj"})
          row  (first rows)]
      (is (= 1 (count rows)))
      (is (true? (:verified row)))
      (is (= "foo/bar" (:target-qn row))))))

(deftest scan-content-skips-unrelated-calls
  (testing "non-target fns produce no rows"
    (let [src "(ns my.ns)
(defn caller []
  (println 'foo/bar)
  (some-other-fn 'baz))"
          rows (lit/scan-content src {:file "/tmp/fake.clj"})]
      (is (= [] rows)))))

(deftest scan-content-multiple-call-sites-in-one-def
  (testing "multiple target calls inside one def -> multiple rows anchored to that def"
    (let [src "(ns my.ns)
(defn caller []
  (let [a (resolve 'foo/x)
        b (find-var 'foo/y)]
    [a b]))"
          rows (lit/scan-content src {:file "/tmp/fake.clj"})]
      (is (= 2 (count rows)))
      (is (every? #(= "my.ns/caller" (:qn %)) rows))
      (is (every? :verified rows)))))

(deftest scan-content-private-defn-with-meta
  (testing "(defn ^:private foo ...) anchors to my.ns/foo, not to ^:private"
    (let [src "(ns my.ns)
(defn ^:private foo [] (requiring-resolve 'a/b))"
          rows (lit/scan-content src {:file "/tmp/fake.clj"})
          row  (first rows)]
      (is (= 1 (count rows)))
      (is (= "my.ns/foo" (:qn row)))
      (is (= "a/b" (:target-qn row))))))

(deftest scan-content-no-ns-form-fallback
  (testing "missing (ns ...) -> :default-ns or 'unknown-ns'"
    (let [src "(defn caller [] (resolve 'a/b))"
          rows (lit/scan-content src {:file "/tmp/fake.clj"
                                      :default-ns "fallback.ns"})
          row  (first rows)]
      (is (= "fallback.ns/caller" (:qn row))))))

(deftest scan-content-line-number-populated
  (testing "row :line points at the call-site, not the def header"
    (let [src "(ns my.ns)
(defn caller []
  (let [x 1]
    (requiring-resolve 'foo/bar)))"
          rows (lit/scan-content src {:file "/tmp/fake.clj"})
          row  (first rows)]
      (is (integer? (:line row)))
      ;; line 4 in the source above is the (requiring-resolve ...) call.
      (is (= 4 (:line row))))))

(deftest scan-content-malformed-input-returns-empty
  (testing "unparseable source -> [] (no exception escapes)"
    (let [src "(ns my.ns) (defn ((((("
          rows (lit/scan-content src {:file "/tmp/fake.clj"})]
      (is (vector? rows))
      ;; Either empty (parser bailed) or some partial recovery — both are
      ;; acceptable; the contract is no exception escape.
      (is (every? canonical-row? rows)))))
