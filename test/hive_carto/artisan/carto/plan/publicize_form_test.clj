;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.publicize-form-test
  "Contract for promoting a moved form out of privacy.

   extract-namespace leaves the source namespace an alias shim
   `(def ^:private x target-ns/x)`. A qualified symbol cannot resolve a
   PRIVATE var in another namespace, so if the moved form stays private the
   source file no longer loads at all. Promoting the target is what makes the
   shim legal.

   Privacy is spelled two ways — the op symbol (`defn-`, `defmacro-`) and
   metadata (`^:private`, `^{:private true}`) — and only the first was being
   undone, so a moved `(def ^:private x …)` produced source that failed to
   compile."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.plan.ns-refs :as ns-refs]))

(defn- pub [s] (ns-refs/publicize-form s))

(deftest the-op-symbol-spelling-is-promoted
  (is (= "(defn foo [] 1)" (pub "(defn- foo [] 1)")))
  (is (= "(defmacro bar [] 1)" (pub "(defmacro- bar [] 1)"))))

(deftest the-metadata-spelling-is-promoted
  (testing "the ^:private shorthand — the shape that broke the shim"
    (is (= "(def x 1)" (pub "(def ^:private x 1)"))))
  (testing "a metadata MAP keeps every other key"
    (is (= "(def ^{:doc \"d\"} x 1)" (pub "(def ^{:private true :doc \"d\"} x 1)"))))
  (testing "a map that held nothing else collapses to the bare name"
    (is (= "(def x 1)" (pub "(def ^{:private true} x 1)"))))
  (testing "defn written with metadata rather than defn-"
    (is (= "(defn f [] 1)" (pub "(defn ^:private f [] 1)")))))

(deftest stacked-metadata-is-handled-in-either-order
  (is (= "(def ^:dynamic x 1)" (pub "(def ^:private ^:dynamic x 1)")))
  (is (= "(def ^:dynamic x 1)" (pub "(def ^:dynamic ^:private x 1)"))))

(deftest a-public-form-is-returned-byte-identical
  (testing "no privacy to undo means no rewrite at all — formatting survives"
    (doseq [s ["(def x 1)"
               "(defn f\n  \"doc\"\n  [a b]\n  (+ a b))"
               "(def ^:dynamic *x* 1)"
               "(defmethod f :k [_] 1)"]]
      (is (= s (pub s))))))

(deftest malformed-input-is-returned-unchanged-never-thrown
  (doseq [s ["" "not-a-list" "(unbalanced" ":keyword"]]
    (is (= s (pub s)) (str "input: " (pr-str s)))))

(deftest the-promoted-form-makes-the-alias-shim-legal
  (testing "the whole point: after promotion `target-ns/x` resolves"
    (let [moved (pub "(def ^:private secret 42)")]
      (is (not (re-find #":private" moved))
          "a shim (def ^:private secret other.ns/secret) cannot reach a
           private var, so the moved form must not stay private"))))
