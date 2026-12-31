;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.deps-test
  "Focused proofs for dependency-plane evidence and advisory edits."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.relocate.core.deps :as deps]
            [hive-test.mutation :as mut]))

(def ^:private source-repo
  {:repo/id :acme/source
   :repo/root "/repos/source"
   :repo/source-roots ["src"]})

(def ^:private target-repo
  {:repo/id :acme/target
   :repo/root "/repos/target"
   :repo/source-roots ["src"]})

(defn- repo [id]
  {:repo/id id
   :repo/root (str "/repos/" (name id))
   :repo/source-roots ["src"]})

(defn- ref-evidence
  ([probe to]
   (ref-evidence probe "consumer.core/use" to 7))
  ([probe from to line]
   {:ref/probe probe
    :ref/from from
    :ref/to to
    :ref/file "/repos/consumer/src/consumer/core.clj"
    :ref/line line}))

(defn- declared-dep
  ([lib coordinate]
   (declared-dep lib coordinate :committed nil))
  ([lib coordinate target alias]
   {:dep-decl/lib lib
    :dep-decl/coord coordinate
    :dep-decl/target target
    :dep-decl/manifest "/repos/consumer/deps.edn"
    :dep-decl/alias alias}))

(def ^:private exact-source-dep
  (declared-dep 'acme/source
                {:coord/type :coord/mvn :coord/value "1.2.3"}))

(def ^:private evidence-facts
  [{:consumer-fact/repo (repo :consumer/a)
    :consumer-fact/refs [(ref-evidence :cut-edge "acme.source/core")
                         (ref-evidence :cut-edge "acme.source/core")]
    :consumer-fact/deps []}
   {:consumer-fact/repo (repo :consumer/b)
    :consumer-fact/refs [(ref-evidence :kondo-ref "acme.source/api")
                         (ref-evidence :cut-edge "acme.source/core")]
    :consumer-fact/deps []}
   {:consumer-fact/repo (repo :consumer/c)
    :consumer-fact/refs [(ref-evidence :kondo-ref "consumer.c/use" "acme.source/api" 9)
                         (ref-evidence :cut-edge "consumer.c/use" "acme.source/core" 8)]
    :consumer-fact/deps [exact-source-dep exact-source-dep]}
   {:consumer-fact/repo (repo :consumer/zero)
    :consumer-fact/refs [(ref-evidence :cut-edge "")]
    :consumer-fact/deps [(declared-dep 'other/source
                                       {:coord/type :coord/mvn :coord/value "9"})]}])

(deftest dependency-identification-is-conservative
  (testing "qualified repo ids require exact qualified library identity"
    (is (deps/dependency-on-repo? source-repo exact-source-dep))
    (is (not (deps/dependency-on-repo?
              source-repo
              (declared-dep 'other/source
                            {:coord/type :coord/mvn :coord/value "1"})))))

  (testing "local roots identify the source independently of library spelling"
    (is (deps/dependency-on-repo?
         source-repo
         (declared-dep 'anything/local
                       {:coord/type :coord/local :coord/value "/repos/source/"}
                       :override nil))))

  (testing "basename fallback remains available only for an unqualified repo id"
    (is (deps/dependency-on-repo?
         (assoc source-repo :repo/id :source)
         (declared-dep 'other/source
                       {:coord/type :coord/mvn :coord/value "1"})))))

(deftest consumer-index-counts-only-positive-independent-probes
  (let [consumers (deps/consumer-index source-repo evidence-facts)]
    (testing "zero-evidence candidates are omitted and output is stable by repo id"
      (is (= [:consumer/a :consumer/b :consumer/c]
             (mapv #(get-in % [:consumer/repo :repo/id]) consumers))))

    (testing "one, two and three positive probes yield 1/3, 2/3 and 1 confidence"
      (is (= [#{:cut-edge}
              #{:cut-edge :kondo-ref}
              #{:cut-edge :kondo-ref :dep-coord}]
             (mapv :consumer/probes consumers)))
      (is (= [(/ 1.0 3.0) (/ 2.0 3.0) 1.0]
             (mapv :consumer/confidence consumers))))

    (testing "duplicate boundary evidence is canonicalized"
      (is (= 1 (count (:consumer/references (first consumers)))))
      (is (= 1 (count (:consumer/dependencies (last consumers))))))))

(deftest consumer-index-is-deterministic-under-fact-order
  (is (= (deps/consumer-index source-repo evidence-facts)
         (deps/consumer-index source-repo (reverse evidence-facts)))))

(defn- consumer
  [id dependencies]
  {:consumer/repo (repo id)
   :consumer/probes #{:cut-edge}
   :consumer/confidence (/ 1.0 3.0)
   :consumer/references [(ref-evidence :cut-edge "acme.source/core")]
   :consumer/dependencies dependencies})

(def ^:private consumers-for-delta
  [(consumer :consumer/missing [])
   (consumer :consumer/already
             [(declared-dep 'acme/target
                            {:coord/type :coord/mvn :coord/value "0.9"})])
   (consumer :consumer/collision
             [(declared-dep 'other/target
                            {:coord/type :coord/mvn :coord/value "0.9"})])])

(deftest dep-delta-is-report-only-sorted-and-idempotence-aware
  (let [delta (deps/dep-delta target-repo consumers-for-delta)]
    (testing "exactly declared target dependencies need no edit"
      (is (= [:consumer/collision :consumer/missing]
             (mapv :dep/repo delta))))

    (testing "a qualified basename collision does not suppress the required edit"
      (is (some #(= :consumer/collision (:dep/repo %)) delta)))

    (testing "two-arity planning uses an uncommitted local override"
      (is (every? #(= :add (:dep/action %)) delta))
      (is (every? #(= 'acme/target (:dep/lib %)) delta))
      (is (every? #(= :override (:dep/target %)) delta))
      (is (every? #(= {:coord/type :coord/local
                       :coord/value "/repos/target"}
                      (:dep/coord %))
                  delta)))))

(deftest coordinate-kind-determines-the-only-safe-target
  (let [c [(consumer :consumer/missing [])]
        target-of (fn [coordinate]
                    (:dep/target (first (deps/dep-delta target-repo coordinate c))))]
    (is (= :committed (target-of {:coord/type :coord/mvn :coord/value "2.0"})))
    (is (= :committed (target-of {:coord/type :coord/git
                                  :coord/value {:git/sha "deadbeef"}})))
    (is (= :override (target-of {:coord/type :coord/local
                                 :coord/value "/work/target"})))
    (is (= :override (target-of {:coord/type :coord/opaque
                                 :coord/value "unknown"})))))

(deftest enrich-manifest-attaches-evidence-without-changing-other-fields
  (let [manifest {:manifest/id :plan-1}
        consumers [(consumer :consumer/missing [])]
        enriched (deps/enrich-manifest manifest target-repo consumers)]
    (is (= :plan-1 (:manifest/id enriched)))
    (is (= consumers (:manifest/consumers enriched)))
    (is (= (deps/dep-delta target-repo consumers)
           (:manifest/dep-delta enriched)))))

;; Capture originals before hive-test temporarily rebinds target Vars.
(def ^:private dependency-on-repo* deps/dependency-on-repo?)
(def ^:private consumer-index* deps/consumer-index)
(def ^:private dep-delta* deps/dep-delta)

(mut/deftest-mutations qualified-lib-collision-mutant-is-caught
  hive-carto.relocate.core.deps/dependency-on-repo?
  [["basename-only"
    (fn [repo-ref dep]
      (= (deps/artifact-name (:repo/id repo-ref))
         (deps/artifact-name (:dep-decl/lib dep))))]]
  (fn []
    (is (dependency-on-repo* source-repo exact-source-dep))
    (is (not (deps/dependency-on-repo?
              source-repo
              (declared-dep 'other/source
                            {:coord/type :coord/mvn :coord/value "1"}))))))

(mut/deftest-mutations confidence-mutant-is-caught
  hive-carto.relocate.core.deps/consumer-index
  [["all-positive-consumers-claim-full-confidence"
    (fn [source facts]
      (mapv #(assoc % :consumer/confidence 1.0)
            (consumer-index* source facts)))]]
  (fn []
    (is (= [(/ 1.0 3.0) (/ 2.0 3.0) 1.0]
           (mapv :consumer/confidence
                 (deps/consumer-index source-repo evidence-facts))))))

(mut/deftest-mutations coordinate-target-mutants-are-caught
  hive-carto.relocate.core.deps/dep-delta
  [["always-committed"
    (fn [& args]
      (mapv #(assoc % :dep/target :committed)
            (apply dep-delta* args)))]
   ["always-override"
    (fn [& args]
      (mapv #(assoc % :dep/target :override)
            (apply dep-delta* args)))]]
  (fn []
    (let [c [(consumer :consumer/missing [])]]
      (is (= :override
             (:dep/target (first (deps/dep-delta target-repo c)))))
      (is (= :committed
             (:dep/target
              (first
               (deps/dep-delta target-repo
                               {:coord/type :coord/mvn :coord/value "2.0"}
                               c))))))))
