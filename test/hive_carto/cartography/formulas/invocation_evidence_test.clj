;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.invocation-evidence-test
  "Trifecta + behavioural tests for the classpath Evidence -> JavaInvocation
   classpath bridge (`invocation/evidence-entries`)."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]
            [hive-carto.cartography.formulas.classpath :as cp]
            [hive-carto.cartography.formulas.invocation :as subject]))

(defn evidence
  "Resolved Evidence admitting `entries` ([path provenance] pairs)."
  [entries]
  {:resolver cp/resolver-identity
   :status (if (seq entries) :resolved :shortfall)
   :project-root "/work/proj"
   :aliases []
   :entries (mapv (fn [[p prov]] {:raw p :path p :provenance prov}) entries)
   :refused []
   :shortfalls (if (seq entries) [] [:no-admissible-entries])
   :classpath ""})

(defn bridge
  [entries]
  (subject/evidence-entries (evidence entries)))

(defn summarize
  [result]
  (if (r/err? result)
    {:error (:error result) :reasons (mapv :reason (:reasons result))}
    {:entries (mapv (juxt :path :provenance) (:ok result))}))

(def cases
  {:materialized [["/tmp/hive-formula-verify-abc/src" :materialized-root]]
   :target [["/work/proj/src" :scoped-target-source]
            ["/work/libs/dsl/src" :workspace-local-root]
            ["/home/u/.m2/repository/a/b/1/b-1.jar" :maven-artifact]
            ["/home/u/.gitlibs/libs/x/y/abc" :gitlib-artifact]]
   :unmapped [["/work/proj/src" :host-runtime]]
   :unclean [["/work/proj/../etc" :scoped-target-source]]
   :empty []})

(def entry-gen
  (gen/tuple (gen/elements ["/work/proj/src" "/tmp/hive-formula-verify-abc/x"
                            "/home/u/.m2/repository/a/b/1/b-1.jar"
                            "/work/a:b" "/work/proj/../up"])
             (gen/elements (conj cp/provenances :unknown))))

(defn bridge-ok?
  "Every result either is a vector of valid ProvenancedEntries, one per
   evidence entry, or names a reason."
  [entries]
  (let [result (bridge entries)]
    (if (r/ok? result)
      (and (= (count entries) (count (:ok result)))
           (every? #(m/validate subject/ProvenancedEntry %) (:ok result)))
      (seq (:reasons result)))))

(deftrifecta evidence-to-invocation-classpath
  hive-carto.cartography.formulas.invocation-evidence-test/bridge
  {:golden-path "test/golden/formulas/invocation_evidence.edn"
   :cases cases
   :xf summarize
   :gen (gen/vector entry-gen 0 6)
   :pred bridge-ok?
   :property-type :pred
   :num-tests 100
   :mutations
   [["drop-unmapped"
     (fn [entries]
       (r/ok (vec (keep (fn [[p prov]]
                          (when-let [mapped (get subject/evidence-provenance prov)]
                            {:path p :provenance mapped}))
                        entries))))]
    ["everything-is-session"
     (fn [entries]
       (r/ok (mapv (fn [[p _]] {:path p :provenance :session}) entries)))]]})

(deftest shortfall-evidence-is-refused
  (let [result (subject/evidence-entries
                (assoc (evidence [["/work/proj/src" :scoped-target-source]])
                       :status :shortfall
                       :shortfalls [:refused-entries]))]
    (is (= :invocation/invalid (:error result)))
    (is (= [:refused-entries] (:shortfalls (first (:reasons result)))))))

(deftest bridged-entries-build-a-java-invocation
  (let [entries (:ok (bridge [["/tmp/hive-formula-verify-abc/src" :materialized-root]
                              ["/work/proj/src" :scoped-target-source]]))
        inv (subject/java-invocation
             {:java "/usr/lib/jvm/java/bin/java"
              :jvm-opts ["-Xmx1g"]
              :classpath entries
              :main {:mode :clojure-main
                     :ns 'hive-carto.cartography.formulas.verification-worker}
              :request "request.edn"
              :response "response.edn"
              :cwd {:path "/tmp/hive-formula-verify-abc"
                    :provenance :session}
              :capabilities #{}})]
    (is (r/ok? inv) (pr-str inv))
    (is (= [:session :target-project]
           (mapv :provenance (get-in inv [:ok :classpath]))))))
