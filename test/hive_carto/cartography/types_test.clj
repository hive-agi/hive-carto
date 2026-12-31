(ns hive-carto.cartography.types-test
  "Laws and behaviour for the type-dialect registry.

   The LSP suite ITERATES the registered chain rather than naming dialects, so
   a dialect added later is held to the same contract without editing a test."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.types.candidate :as cand]
            [hive-carto.cartography.types.dialects.all :as all]
            [hive-carto.cartography.types.ports :as ports]
            [hive-carto.cartography.types.query :as q]
            [hive-carto.cartography.types.registry :as registry]
            [hive-carto.cartography.verify.vocabulary :as vocab]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.types.dialects.polyglot :as poly]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def hostile
  "Inputs a dialect must survive. Includes non-maps and maps whose every key
   is missing: `recognize` is called on whatever the tiers produce, and a tier
   that changed shape must degrade to an abstention, never to a throw."
  [nil {} {:qn nil} {:form-type "def"} {:form-type "=>"} {:form 42}
   {:form '(def X [:map])} {:head-ns "t" :form-type "ann"}
   {:qn "a/b" :form-type "defrecord"} {:label "Interface"}
   {:form-type "def" :head-ns "s"} "not-a-map" 42 [1 2 3]
   {:form '(m/=> f)} {:form '()} {:form-type "defspec"}])

(def sample-source
  "One synthetic file carrying every built-in notation, plus a decoy: a vector
   def whose head keyword is NOT a malli head."
  (str "(ns foo.bar)\n"
       "(t/defalias A (t/U ':x ':y))\n"
       "(def S [:map [:a :int]])\n"
       "(def notaschema [:get \"/\" h])\n"
       "(m/=> f [:=> :cat :any])\n"
       "(s/fdef g :args :any)\n"
       "(defrecord R [a])\n"
       "(a/defn kern [x] x)"))

;; ---------------------------------------------------------------------------
;; LSP — every registered dialect, not a named list
;; ---------------------------------------------------------------------------

(deftest recognize-is-total-over-hostile-input
  (doseq [d (all/default-dialects)
          c hostile]
    (let [r (try (ports/recognize d c)
                 (catch Throwable t {::threw (ex-message t)}))]
      (is (or (nil? r) (and (map? r) (not (contains? r ::threw))))
          (str (ports/dialect-id d) " must answer a TypeFact or nil for " (pr-str c))))))

(deftest dialect-ids-are-unique-and-stable
  (let [ds  (all/default-dialects)
        ids (mapv ports/dialect-id ds)]
    (is (= (count ids) (count (set ids))) "ids collide; the registry would lose one")
    (is (= ids (mapv ports/dialect-id ds)) "dialect-id must not vary between calls")))

(deftest a-recognized-fact-carries-a-registered-tier
  (let [tiers (set (vocab/tier-keys))]
    (doseq [d (all/default-dialects)
            c hostile
            :let [f (ports/recognize d c)]
            :when f]
      (is (contains? tiers (:tier f))
          (str (ports/dialect-id d) " answered an unregistered tier " (:tier f))))))

(deftest the-chain-installs-in-precedence-order
  (all/install!)
  (is (= [:malli :clojure-spec :typed-clojure :ansatz
          :hive-schemas :clojure-host :lang-tier :polyglot]
         (registry/registered))))

(deftest classify-always-answers-a-map
  (doseq [c hostile]
    (is (map? (registry/classify* c))
        (str "classify* must be total; " (pr-str c) " broke it"))))

(deftest a-throwing-dialect-costs-only-its-own-answer
  (let [boom (reify ports/ITypeDialect
               (dialect-id [_] ::boom)
               (recognize [_ _] (throw (ex-info "boom" {}))))]
    (try
      ;; FRONT: an appended dialect is never reached for a candidate an
      ;; earlier one already claims, so appending would prove nothing here.
      (registry/register-first! boom)
      (let [{:keys [fact rejected]} (registry/classify* {:form-type "defrecord" :qn "n/R"})]
        (is (= :clojure-host (:dialect fact))
            "a later dialect must still answer after an earlier one threw")
        (is (some #(= ::boom (:dialect %)) rejected)
            "the throwing dialect must be REPORTED, not silently skipped"))
      (finally (registry/deregister! ::boom)))))

;; ---------------------------------------------------------------------------
;; Recognition
;; ---------------------------------------------------------------------------

(deftest every-builtin-notation-is-recognized-from-source
  (let [facts (:facts (q/classify (cand/source->candidates {:file "/tmp/x.clj"} sample-source)
                                  :source))]
    (is (= [[:typed-clojure :alias "A"]
            [:malli :schema "S"]
            [:malli :contract "f"]
            [:clojure-spec :contract "g"]
            [:clojure-host :record "R"]
            [:ansatz :kernel "kern"]]
           (mapv (juxt :dialect :type-kind :name) facts)))))

(deftest a-vector-def-with-a-foreign-head-is-not-claimed-as-a-schema
  (let [cands (cand/source->candidates {:file "/tmp/x.clj"} sample-source)
        facts (:facts (q/classify cands :source))]
    (testing "the decoy produced a candidate but no fact"
      (is (= 7 (count cands)))
      (is (= 6 (count facts)))
      (is (not-any? #(= "notaschema" (:name %)) facts)))))

(deftest an-annotation-names-the-var-it-annotates-as-its-subject
  (let [facts (:facts (q/classify
                       (cand/source->candidates
                        {:file "/tmp/x.clj"}
                        "(ns foo.bar)\n(t/ann ^:no-check malli.core/form t/Any)")
                       :source))]
    (is (= "malli.core/form" (:subject (first facts)))
        "an annotation on ANOTHER ns's var must keep that var's qn as subject")))

;; ---------------------------------------------------------------------------
;; Projection
;; ---------------------------------------------------------------------------

(def contract-source-leg
  {:dialect :malli :type-kind :contract :tier :malli
   :qn "n/f" :subject "n/f" :file "a.clj"})

(def contract-index-leg
  {:dialect :malli :type-kind :contract :tier :malli
   :qn "n/=>:f" :subject "n/f" :file "a.clj"})

(def alias-fact
  {:dialect :typed-clojure :type-kind :alias :tier :typed :qn "n/T" :file "a.clj"})

(deftest the-two-legs-spellings-of-one-contract-collapse
  (is (= [contract-source-leg alias-fact]
         (q/dedupe-facts [contract-source-leg contract-index-leg alias-fact]))
      "a contract is identified by its SUBJECT; the qn is per-leg spelling"))

(deftest ladder-evidence-is-total-over-the-order
  (let [p (q/ladder-profile [contract-source-leg alias-fact] (vocab/ladder-order))]
    (is (= (set (vocab/ladder-order)) (set (keys (:evidence p))))
        "a rung with no evidence must read 0, never go absent")
    (is (= 0 (get-in p [:evidence :proof])))
    (is (= :typed (:highest p)))
    (is (= :static-index (:evidence/rung p))
        "the claim is what is WRITTEN, never what a verifier discharged")))

(deftest an-empty-ladder-names-no-highest-rung
  (let [p (q/ladder-profile [] (vocab/ladder-order))]
    (is (nil? (:highest p)))
    (is (every? zero? (vals (:evidence p))))))

(deftest qn-matches-a-fact-by-its-subject-as-well-as-its-own-name
  (is (q/matches? contract-index-leg {:qn "n/f"})
      "asking for the fn must find the contract ON it")
  (is (q/matches? contract-index-leg {:qn "n/=>:f"}))
  (is (not (q/matches? contract-index-leg {:qn "n/other"}))))

(deftest filter-values-are-accepted-in-every-spelling
  (is (= [:malli :malli :malli nil nil :malli :typed]
         (mapv q/->kw [":malli" "malli" :malli nil "" 'malli "  :typed "]))))

(deftest count-is-the-full-total-even-when-the-listing-is-capped
  (let [facts (repeat 5 alias-fact)
        a     (q/project (vec facts) {:limit 2} (vocab/ladder-order))]
    (is (= 5 (:count a)))
    (is (= 2 (count (:types a))))
    (is (true? (:truncated? a)))))

(deftest a-tier-filter-selects-one-rung
  (let [a (q/project [contract-source-leg alias-fact] {:tier "typed"} (vocab/ladder-order))]
    (is (= 1 (:count a)))
    (is (= {:typed 1} (:by-tier a)))))

;; ---------------------------------------------------------------------------
;; Normalization
;; ---------------------------------------------------------------------------

(deftest qn-splits-the-way-clojure-reads-a-symbol
  (is (= "acme.core" (cand/qn-ns "acme.core/f")))
  (is (nil? (cand/qn-ns "bare")))
  (is (= "f" (cand/qn-name "acme.core/f")))
  (is (nil? (cand/qn-ns nil))))

(deftest lang-comes-from-the-extension-and-is-never-guessed
  (is (= "clj" (cand/lang-of "/a/b.clj")))
  (is (= "ts" (cand/lang-of "/a/b.ts")))
  (is (nil? (cand/lang-of "/a/b.unknown")))
  (is (nil? (cand/lang-of nil))))

(deftest form-symbols-drops-reader-artifacts
  (is (not-any? #{"quote"} (cand/form-symbols '(t/defalias A (t/U ':x ':y))))
      "':x reads as (quote :x); quote is not a type reference"))

(deftest unreadable-source-yields-what-was-read-not-an-exception
  (is (vector? (cand/source->candidates {:file "/tmp/x.clj"} "(ns a)\n(def x 1)\n(defn broken ["))))

(deftest polyglot-keys-are-kinds-the-provider-can-promote
  (testing "no dead key: promotion tags an entry (name (:kind form)), so a key
            that is an engine LABEL rather than a promoted kind can never match"
    (let [promoted (into #{} (map name) (vals (:label->kind cbm/row-spec)))]
      (is (seq promoted))
      (doseq [k (keys poly/kind->type-kind)]
        (is (contains? promoted k)
            (str "polyglot dialect key " (pr-str k) " is not a kind any "
                 "provider promotes — it is unreachable, not merely unused")))))

  (testing "the three kinds a real Go scope actually carries are covered"
    (doseq [k ["type" "interface" "class"]]
      (is (contains? poly/kind->type-kind k)))))
