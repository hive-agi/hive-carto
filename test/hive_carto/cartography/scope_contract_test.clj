;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope-contract-test
  "Contract-driven facets for scope canonicalization `cartography.scope`, read
   back from its own `m/=>` contracts through `contract-io`. The existing
   scope-trifecta / scope-universe / alias-cache-coherence tests keep the
   KG-backed bucketing cases; this ns pins the resolver algebra and gates
   contract coverage over the file."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [hive-test.golden :refer [deftest-golden]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: prefer-nearer-declaration returns one of its two candidates, the
;; other when one is nil, and the inference when they agree.
(hst/deftrifecta-from-schema nearer-declaration-picks-a-candidate
  scope/prefer-nearer-declaration
  {:in  [:cat scope/PathLike
         [:maybe [:string {:gen/elements ["hive-carto" "hive-mcp" "hive"]}]]
         [:maybe [:string {:gen/elements ["hive-carto" "hive-mcp" "hive"]}]]]
   :out (cio/out #'scope/prefer-nearer-declaration)
   :rel (fn [[_ inferred declared] out]
          (cond (nil? inferred)       (= out declared)
                (nil? declared)       (= out inferred)
                (= inferred declared) (= out inferred)
                :else                 (contains? #{inferred declared} out)))
   :n-cases 8
   :num-tests 200})

;; The golden is NOT a trifecta facet: the seeded PathLike paths ("src/a.clj",
;; "/tmp") resolve against the JVM cwd and the host's real manifests, so a
;; snapshot of them recorded whatever workspace enclosed the checkout (under a
;; local `hive` workspace "hive-mcp" won, in a bare CI checkout "hive"). This
;; golden walks a manifest tree it builds itself, under project ids no host
;; declares, and records paths relative to that tree.

(def ^:private nearer-fixture-manifests
  {"ws/.hive-project.edn"        "{:project-id \"scope-golden-ws\"}"
   "ws/member/.hive-project.edn" "{:project-id \"scope-golden-member\"}"})

(def ^:private nearer-fixture-cases
  "label -> [path relative to the fixture root (nil = no path), inferred, declared]."
  {:member-declared-nearer ["ws/member/src/a.clj" "scope-golden-ws" "scope-golden-member"]
   :workspace-file         ["ws/src/b.clj" "scope-golden-ws" "scope-golden-member"]
   :inferred-is-nearer     ["ws/member/src/a.clj" "scope-golden-member" "scope-golden-ws"]
   :inferred-undeclared    ["ws/member/src/a.clj" "scope-golden-elsewhere" "scope-golden-member"]
   :outside-any-manifest   ["loose/c.clj" "scope-golden-ws" "scope-golden-member"]
   :no-path                [nil "scope-golden-ws" "scope-golden-member"]
   :agree                  ["ws/member/src/a.clj" "scope-golden-member" "scope-golden-member"]
   :only-declared          ["ws/member/src/a.clj" nil "scope-golden-member"]
   :only-inferred          ["ws/member/src/a.clj" "scope-golden-ws" nil]
   :neither                ["ws/member/src/a.clj" nil nil]})

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(defn- nearer-snapshot
  "Every fixture case run against a freshly built manifest tree."
  []
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "carto-scope-nearer" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try
      (doseq [[rel body] nearer-fixture-manifests]
        (let [f (io/file root rel)] (io/make-parents f) (spit f body)))
      (into (sorted-map)
            (map (fn [[label [rel inferred declared]]]
                   [label {:in  [rel inferred declared]
                           :out (scope/prefer-nearer-declaration
                                 (some->> rel (io/file root) str) inferred declared)}]))
            nearer-fixture-cases)
      (finally (delete-tree! root)))))

(deftest-golden nearer-declaration-picks-a-candidate-golden
  "test/golden/carto/scope-prefer-nearer.edn"
  (nearer-snapshot))

;; THEOREM: canonical-pid passes nil and blank scopes through unchanged and
;; answers a string for any non-blank one.
(hst/deftrifecta-from-schema canonical-pid-keeps-blanks
  scope/canonical-pid
  {:in  (cio/in #'scope/canonical-pid)
   :out (cio/out #'scope/canonical-pid)
   :rel (fn [[sc] out]
          (if (or (nil? sc) (.isBlank ^String sc)) (= out sc) (string? out)))
   :num-tests 100})

(deftest resolve-scope-shapes
  (is (= {:pid nil :scopes nil} (scope/resolve-scope nil)))
  (is (= {:pid nil :scopes nil} (scope/resolve-scope "  ")))
  (let [{:keys [pid scopes]} (scope/resolve-scope "hive-carto")]
    (is (= "hive-carto" pid))
    (is (= "hive-carto" (first scopes)) "the bucket always holds the pid itself"))
  (is (= :scope/bad-input (:error (scope/canonical nil)))))

(deftest caches-and-listeners
  (is (nat-int? (scope/clear-alias-cache!)))
  (is (nat-int? (scope/clear-project-dir-cache!)))
  (is (= "/d" (scope/cached-project-dir "cov-scope-probe" (constantly "/d"))))
  (is (= "/d" (scope/cached-project-dir "cov-scope-probe" (constantly "/other"))) "a hit is memoized")
  (is (nil? (scope/cached-project-dir "cov-scope-miss" (constantly nil))))
  (is (contains? (scope/project-dir-cache-snapshot) "cov-scope-miss") "a miss is memoized too")
  (is (nat-int? (scope/invalidate-on-scan! "cov-scope-probe")))
  (is (not (contains? (scope/project-dir-cache-snapshot) "cov-scope-probe")))
  (let [hits (atom 0)]
    (scope/add-manifest-listener! ::probe #(swap! hits inc))
    (scope/invalidate-on-manifest-change!)
    (scope/remove-manifest-listener! ::probe)
    (scope/invalidate-on-manifest-change!)
    (is (= 1 @hits) "a removed listener no longer runs")))

(deftest-contract-coverage every-scope-fn-is-contracted
  {:paths  ["src/hive_carto/cartography/scope.clj"]
   :exempt {}})
