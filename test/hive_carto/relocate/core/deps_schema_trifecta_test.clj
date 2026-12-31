;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.deps-schema-trifecta-test
  "Generated schema facets plus dependency-plane boundary impossibilities."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.relocate.core.schema :as schema]
            [hive-schemas.test :as hst]
            [malli.core :as m]))

(hst/deftrifecta-from-schema consumer-value
  clojure.core/identity
  {:in schema/Consumer
   :out schema/Consumer
   :rel (fn [in out] (= in out))
   :mutation true})

;; DepDelta is a vector, so key-removal mutation has no derivable target. Its
;; element union receives explicit mutation/rejection coverage below.
(hst/deftrifecta-from-schema dep-delta-value
  clojure.core/identity
  {:in schema/DepDelta
   :out schema/DepDelta
   :rel (fn [in out] (= in out))
   :mutation false})

(def ^:private repo-ref
  {:repo/id :consumer/app
   :repo/root "/repos/app"
   :repo/source-roots ["src"]})

(def ^:private ref-evidence
  {:ref/probe :cut-edge
   :ref/from "consumer.app/use"
   :ref/to "acme.source/api"
   :ref/file "/repos/app/src/consumer/app.clj"
   :ref/line 7})

(def ^:private consumer
  {:consumer/repo repo-ref
   :consumer/probes #{:cut-edge}
   :consumer/confidence (/ 1.0 3.0)
   :consumer/references [ref-evidence]
   :consumer/dependencies []})

(defn- dep-edit [target coordinate]
  {:dep/action :add
   :dep/repo :consumer/app
   :dep/lib 'acme/target
   :dep/target target
   :dep/coord coordinate
   :dep/reason :relocation-consumer})

(deftest consumer-requires-positive-bounded-evidence
  (testing "one positive probe at minimum confidence is representable"
    (is (m/validate schema/Consumer consumer)))

  (testing "zero probes and zero confidence are unrepresentable"
    (is (not (m/validate schema/Consumer
                         (assoc consumer :consumer/probes #{}))))
    (is (not (m/validate schema/Consumer
                         (assoc consumer :consumer/confidence 0.0)))))

  (testing "confidence cannot exceed complete three-probe coverage"
    (is (not (m/validate schema/Consumer
                         (assoc consumer :consumer/confidence 1.0001)))))

  (testing "reference evidence must name a non-empty target"
    (is (not (m/validate schema/Consumer
                         (assoc consumer
                                :consumer/references
                                [(assoc ref-evidence :ref/to "")]))))))

(deftest committed-edits-admit-only-portable-coordinates
  (testing "Maven and git coordinates may target committed deps.edn"
    (is (m/validate schema/DepEdit
                    (dep-edit :committed
                              {:coord/type :coord/mvn :coord/value "2.0"})))
    (is (m/validate schema/DepEdit
                    (dep-edit :committed
                              {:coord/type :coord/git
                               :coord/value {:git/sha "deadbeef"}}))))

  (testing "local and opaque coordinates cannot target committed deps.edn"
    (is (not (m/validate schema/DepEdit
                         (dep-edit :committed
                                   {:coord/type :coord/local
                                    :coord/value "/work/target"}))))
    (is (not (m/validate schema/DepEdit
                         (dep-edit :committed
                                   {:coord/type :coord/opaque
                                    :coord/value "unknown"}))))))

(deftest override-edits-admit-all-coordinate-kinds
  (doseq [coordinate [{:coord/type :coord/local :coord/value "/work/target"}
                      {:coord/type :coord/mvn :coord/value "2.0"}
                      {:coord/type :coord/git
                       :coord/value {:git/sha "deadbeef"}}
                      {:coord/type :coord/opaque :coord/value "unknown"}]]
    (is (m/validate schema/DepEdit (dep-edit :override coordinate)))))

(deftest dep-delta-is-a-closed-vector-of-edits
  (let [edit (dep-edit :override
                       {:coord/type :coord/local :coord/value "/work/target"})]
    (is (m/validate schema/DepDelta []))
    (is (m/validate schema/DepDelta [edit]))
    (is (not (m/validate schema/DepDelta (list edit))))
    (is (not (m/validate schema/DepDelta [(assoc edit :dep/typo true)])))))
