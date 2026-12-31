;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.lang.go-test
  "The Go tier probe.

   The FIRST test is the one that runs unstubbed, and it is the important one:
   the namespace must LOAD and answer a verdict rather than throw, whether or
   not hive-shape-go is on the classpath. hive-carto does not depend on it, so
   the usual answer is :skip; a local.deps.edn override that supplies the tier
   is an equally valid configuration and must report :ok. The test reads which
   configuration it is in and asserts the right answer for it, because an
   unconditional absence assertion measures the classpath and not the probe.

   The remaining tests inject `try-resolve`, because the present and the lying
   cases cannot be produced on a classpath that lacks the library, and taking
   it as a test dependency would decide the first test's configuration for it."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.resolve :as hcr]
            [hive-carto.cartography.lang.go :as go]))

(def ^:private stub-descriptor
  {:language   :go
   :extensions #{"go"}
   :comment    {:line "//" :block ["/*" "*/"]}
   :render     {:file 'stub.render/render-file :node 'stub.render/render}
   :extent     'stub.edit/decl-extent
   :edit       {:replace-decl      'stub.edit/replace-decl
                :replace-decl-with 'stub.edit/replace-decl-with
                :insert-decl-after 'stub.edit/insert-decl-after}
   :verify     'stub.edit/verify
   :validate   'stub.schema/node?
   :formatter  {:command "gofmt" :role :oracle}
   :parse      nil})

(defn- stub-entry-symbols
  "Stands in for the descriptor's own enumeration."
  [d]
  (->> (tree-seq coll? #(if (map? %) (vals %) (seq %)) d)
       (filter symbol?)
       distinct
       vec))

(defn- resolver
  "A `try-resolve` stand-in. The two descriptor symbols answer with real vars;
   every other symbol resolves iff it is in `resolvable`."
  ([] (resolver (set (stub-entry-symbols stub-descriptor))))
  ([resolvable]
   (fn [sym]
     (condp = sym
       go/descriptor-sym    #'stub-descriptor
       go/entry-symbols-sym #'stub-entry-symbols
       (when (contains? resolvable sym) #'stub-descriptor)))))

(deftest the-real-classpath-is-reported-honestly
  ;; Unstubbed. The ONLY test here that reads the real classpath, so what it
  ;; may assert depends on that classpath. hive-carto does not depend on
  ;; hive-shape-go, but running this suite under a local.deps.edn override
  ;; that puts the tier on the path is normal. Asserting ABSENCE
  ;; unconditionally made this a test OF THE CLASSPATH rather than of the
  ;; probe, and it went red for exactly that reason and no other.
  ;;
  ;; What holds in both configurations, and is the thing worth gating: the
  ;; namespace LOADS, the probe does not throw, and it answers the truth about
  ;; what it found.
  (let [r        (go/report)
        present? (some? (hcr/try-resolve go/descriptor-sym))]
    (is (contains? #{:ok :skip :fail} (:status r))
        "the probe answers a verdict rather than throwing")
    (if present?
      (testing "the tier IS on the classpath (a local.deps.edn override)"
        (is (= :ok (:status r)))
        (is (true? (go/available?)))
        (is (= :go (get-in r [:details :language])))
        (is (some? (go/descriptor)))
        (is (some? (go/entry [:render :file]))))
      (testing "the tier is absent, which is hive-carto's own dependency set"
        (is (= :skip (:status r)))
        (is (= :dependency-missing (get-in r [:details :reason])))
        (testing "and it names what it could not find, so the message is actionable"
          (is (= [go/descriptor-sym go/entry-symbols-sym]
                 (get-in r [:details :missing]))))
        (is (false? (go/available?)))
        (is (nil? (go/descriptor)))
        (is (nil? (go/entry [:render :file])))))))

(deftest a-present-tier-reports-what-it-can-do
  (with-redefs [hcr/try-resolve (resolver)]
    (let [r (go/report)]
      (is (= :ok (:status r)))
      (is (true? (go/available?)))
      (is (= :go (get-in r [:details :language])))
      (is (= 8 (get-in r [:details :entry-points])))
      (testing "and what it CANNOT do is named, not left to be discovered"
        (is (= [:no-parser] (get-in r [:details :limits])))))))

(deftest a-tier-that-names-a-var-it-does-not-have-FAILS
  ;; The reason skip and fail are separate verdicts. An absent library is a
  ;; configuration; a descriptor that advertises an entry point it cannot
  ;; deliver is a broken release, and reporting it as :skip would hide that
  ;; behind a message about the classpath.
  (let [broken (disj (set (stub-entry-symbols stub-descriptor)) 'stub.edit/verify)]
    (with-redefs [hcr/try-resolve (resolver broken)]
      (let [r (go/report)]
        (is (= :fail (:status r)))
        (is (= :entry-point-missing (get-in r [:details :reason])))
        (is (= ['stub.edit/verify] (get-in r [:details :missing])))
        (is (false? (go/available?)))))))

(deftest the-enumeration-is-the-descriptor-s-own
  ;; Carto spells ONE namespace. An entry point added on the other side is
  ;; probed here without an edit, which is what stops the two lists diverging
  ;; the way verify.rungs and verify.typed once did.
  (let [grown (assoc stub-descriptor :parse 'stub.parse/parse-file)]
    (with-redefs [stub-descriptor grown
                  hcr/try-resolve (resolver (set (stub-entry-symbols grown)))]
      (let [r (go/report)]
        (is (= 9 (get-in r [:details :entry-points]))
            "the new symbol is probed although this namespace never named it")
        (is (= [] (get-in r [:details :limits]))
            "and the tier limit is lifted by the same fact"))))

  (testing "a grown descriptor whose new entry does not resolve FAILS"
    (let [grown (assoc stub-descriptor :parse 'stub.parse/parse-file)]
      (with-redefs [stub-descriptor grown
                    hcr/try-resolve (resolver (set (stub-entry-symbols stub-descriptor)))]
        (is (= :fail (:status (go/report))))))))

(deftest an-entry-is-addressed-by-what-it-does
  (with-redefs [hcr/try-resolve (resolver)]
    (testing "the caller names a path in the descriptor, never a foreign var"
      (is (some? (go/entry [:render :file])))
      (is (some? (go/entry [:verify]))))
    (testing "an absent capability answers nil rather than a var that cannot work"
      (is (nil? (go/entry [:parse]))))))
