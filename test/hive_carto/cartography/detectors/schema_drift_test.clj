;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.schema-drift-test
  "Signature-drift detector (SCHEMA-AA-6): flags attached function-schemas whose
   declared arity differs from the subject defn's actual arity — the two-sided
   complement of orphaned-schema.

   Isolated — cq/carto-search is stubbed to a single ephemeral tmp file, never a
   live scope. Every case is exercised through the public run-fn so the whole
   slurp → all-schemas → declared/actual arity → drift pipeline is covered."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.schema-drift :as sd]))

(def ^:private sample-src
  (str "(ns my.drift\n"
       "  (:require [malli.core :as m]\n"
       "            [clojure.spec.alpha :as s]))\n\n"
       ;; DRIFT — defn takes 2, malli schema declares 1
       "(defn foo [a b] (+ a b))\n"
       "(m/=> foo [:=> [:cat :int] :int])\n\n"
       ;; OK — arities match
       "(defn bar [x] x)\n"
       "(m/=> bar [:=> [:cat :string] :string])\n\n"
       ;; SKIP — variadic defn (& rest)
       "(defn baz [a & r] r)\n"
       "(m/=> baz [:=> [:cat :int] :int])\n\n"
       ;; SKIP — multi-arity malli :function schema
       "(defn q [a] a)\n"
       "(m/=> q [:function [:=> [:cat :int] :int] [:=> [:cat :int :int] :int]])\n\n"
       ;; DRIFT — spec :args (s/cat) declares 1, defn takes 2
       "(defn sp [a b] a)\n"
       "(s/fdef sp :args (s/cat :a int?) :ret int?)\n\n"
       ;; DRIFT — malli :catn declares 2, defn takes 1
       "(defn cn [a] a)\n"
       "(m/=> cn [:=> [:catn [:x :int] [:y :int]] :int])\n\n"
       ;; SKIP — variadic malli cat child ([:* …])
       "(defn va [a] a)\n"
       "(m/=> va [:=> [:cat :int [:* :string]] :int])\n\n"
       ;; SKIP — destructured defn param
       "(defn de [{:keys [x]}] x)\n"
       "(m/=> de [:=> [:cat :map] :int])\n\n"
       ;; SKIP — orphan (no defn); that is orphaned-schema's job
       "(m/=> gone [:=> [:cat :int] :int])\n"))

(def ^:private cljc-src
  "Reader-conditional .cljc source: the subject defn's BODY is `#?(:clj … :cljs …)`,
   which clojure.core/read-string refuses to read at all."
  (str "(ns my.rc\n"
       "  (:require [malli.core :as m]))\n\n"
       ;; DRIFT — defn takes 2, schema declares 1
       "(defn rc [a b]\n"
       "  #?(:clj (+ a b) :cljs (+ a b)))\n"
       "(m/=> rc [:=> [:cat :int] :int])\n"))

(defn- tmp-src!
  ([content] (tmp-src! content ".clj"))
  ([content ext]
   (let [f (doto (java.io.File/createTempFile "schema-drift-" ext) .deleteOnExit)]
     (spit f content)
     (.getAbsolutePath f))))

(defn- run-over
  ([content] (run-over content ".clj"))
  ([content ext]
   (let [file (tmp-src! content ext)]
     (with-redefs [cq/carto-search (fn [_] [{:file file}])]
       {:file file :findings (sd/run-fn {:scope "drift-test"})}))))

(deftest flags-only-genuine-drift
  (testing "exactly the mechanically-provable arity mismatches are flagged"
    (let [subjects (into #{} (map :subject) (:findings (run-over sample-src)))]
      (is (= #{"foo" "sp" "cn"} subjects))
      (testing "ambiguous / matched / orphaned subjects stay silent"
        (doseq [q ["bar" "baz" "q" "va" "de" "gone"]]
          (is (not (contains? subjects q)) (str q " must not be flagged")))))))

(deftest arity-numbers-and-finding-shape
  (let [{:keys [file findings]} (run-over sample-src)
        by-subj (into {} (map (juxt :subject identity)) findings)]
    (testing "malli drift carries both arities + canonical detector keys"
      (let [f (by-subj "foo")]
        (is (= 1 (:schema-arity f)))
        (is (= 2 (:defn-arity f)))
        (is (= "my.drift/foo" (:qn f)))
        (is (= file (:file f)))
        (is (number? (:line f)))
        (is (= 0.9 (:confidence f)))
        (is (re-find #"schema drift" (:reason f)))))
    (testing ":catn counts named args"
      (is (= 2 (:schema-arity (by-subj "cn"))))
      (is (= 1 (:defn-arity (by-subj "cn")))))
    (testing "spec s/cat pair-count is the declared arity"
      (is (= 1 (:schema-arity (by-subj "sp"))))
      (is (= 2 (:defn-arity (by-subj "sp")))))))

(deftest reader-conditional-defn-arity
  (testing "a .cljc defn whose body is a reader conditional still resolves its
            arity — was silently empty while read-string owned the defn side"
    (let [{:keys [findings]} (run-over cljc-src ".cljc")
          f (first findings)]
      (is (= 1 (count findings)))
      (is (= "rc" (:subject f)))
      (is (= 1 (:schema-arity f)))
      (is (= 2 (:defn-arity f)))
      (is (= "my.rc/rc" (:qn f)))))
  (testing "an ns-qualified subject is never matched against a same-named local defn"
    (let [src (str "(ns my.rc\n"
                   "  (:require [malli.core :as m]))\n\n"
                   "(defn rc [a b] (+ a b))\n"
                   "(m/=> other.ns/rc [:=> [:cat :int] :int])\n")]
      (is (= [] (:findings (run-over src))))))
  (testing "the def-shaped head gate admits defmacro, not arbitrary call forms"
    (let [src (str "(ns my.mac\n"
                   "  (:require [malli.core :as m]))\n\n"
                   "(defmacro mm [a b] (list '+ a b))\n"
                   "(m/=> mm [:=> [:cat :int] :int])\n")
          f   (first (:findings (run-over src)))]
      (is (= "mm" (:subject f)))
      (is (= 1 (:schema-arity f)))
      (is (= 2 (:defn-arity f))))))

(deftest scratch-copy-under-a-wrapper-never-decides-the-arity
  (testing "a stale (comment …) copy preceding the real defn must not FABRICATE
            a drift — hive-shape's outline surfaces wrapper-nested defs, and the
            first-anchor-wins lookup used to pick the scratch one"
    (let [src (str "(ns my.sh\n"
                   "  (:require [malli.core :as m]))\n\n"
                   "(comment\n"
                   "  (defn foo [a b c] (+ a b c)))\n\n"
                   ;; the LIVE defn agrees with the schema: zero drift here
                   "(defn foo [a] a)\n"
                   "(m/=> foo [:=> [:cat :int] :int])\n")]
      (is (= [] (:findings (run-over src))))))
  (testing "an ambiguous subject degrades to silence, never to a guess"
    (let [src (str "(ns my.sh2\n"
                   "  (:require [malli.core :as m]))\n\n"
                   "(when true\n"
                   "  (defn foo [a b c] (+ a b c)))\n\n"
                   "(defn foo [a b] (+ a b))\n"
                   "(m/=> foo [:=> [:cat :int] :int])\n")]
      (is (= [] (:findings (run-over src)))))))

(deftest blank-scope-yields-no-findings
  (is (= [] (sd/run-fn {:scope "   "})))
  (is (= [] (sd/run-fn {:scope nil}))))

(deftest registered-in-detector-registry
  (testing "loading the detector ns registers it under :schema-drift"
    (is (some? (core/get-detector :schema-drift)))
    (is (= "schema-drift" (:name (core/get-detector :schema-drift))))
    (is (= #{:scope} (:params-keys (:footprint (core/get-detector :schema-drift)))))))
