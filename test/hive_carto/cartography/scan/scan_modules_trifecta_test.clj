;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.scan-modules-trifecta-test
  "Focused unit tests for the three pure modules the CPPB-triad decomposition
 split out of the scan facade, which until
   now were covered only through the seam/integration suite
:

   - scan.discovery  : by-file->file-ns projection.
   - scan.collectors : grade-cljel dual-tier stamp, build-collectors base-tier
                       pass-through when there are no cljel files.
   - scan.result     : qns->ns-index grouping, assemble shared keys.

   Plain-data inputs only; the collector shims are injected stubs."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.scan.collectors :as collectors]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.scan.result :as result]))

;; ---------------------------------------------------------------------------
;; scan.result/qns->ns-index

(def ^:private qn-cases
  [[]
   ["a.b/f"]
   ["a.b/f" "a.b/g" "c/h"]
   ["noslash" "a/x"]
   ["/leading" "a.b/f"]
   ["a.b/f" "a.b/f"]])

(def ^:private QnCase (into [:enum] qn-cases))

(defn- ns-index-law
  "Every qn with a '/' after position 0 lands under its ns, and nothing else
   appears: the union of the index is exactly those qns."
  [in out]
  (let [kept (set (filter #(pos? (.lastIndexOf ^String % "/")) in))]
    (and (= kept (set (mapcat val out)))
         (every? (fn [[ns qns]]
                   (every? #(= ns (subs % 0 (.lastIndexOf ^String % "/"))) qns))
                 out))))

(hst/deftrifecta-from-schema qns->ns-index-contract
  #'result/qns->ns-index
  {:in QnCase
   :out [:map-of :string [:set :string]]
   :rel ns-index-law
   :contract true
   :num-tests 40
   :seed 0
   :n-cases 6})

(deftest qns->ns-index-groups-by-last-slash
  (is (= {"a.b" #{"a.b/f" "a.b/g"} "c" #{"c/h"}}
         (result/qns->ns-index ["a.b/f" "a.b/g" "c/h" "bare"]))))

;; ---------------------------------------------------------------------------
;; scan.discovery/by-file->file-ns

(deftest by-file->file-ns-takes-the-first-var-defs-ns
  (is (= {"/p/a.clj" "a" "/p/b.cljel" "b.core"}
         (discovery/by-file->file-ns
          {"/p/a.clj"   [{:ns 'a :name 'f} {:ns 'other :name 'g}]
           "/p/b.cljel" [{:ns "b.core" :name 'h}]})))
  (testing "empty input projects to an empty map"
    (is (= {} (discovery/by-file->file-ns {})))))

;; ---------------------------------------------------------------------------
;; scan.collectors/grade-cljel

(deftest grade-cljel-stamps-source-type-and-confidence
  (let [edges [{:from "a/f" :to "b/g" :confidence 1.0 :source-type :lsp}
               {:from "a/f" :to "c/h"}]
        out   (collectors/grade-cljel 0.9 edges)]
    (is (vector? out))
    (is (every? #(= :cljel-static (:source-type %)) out))
    (is (every? #(= 0.9 (:confidence %)) out))
    (testing "the rest of each edge is untouched"
      (is (= (map #(select-keys % [:from :to]) edges)
             (map #(select-keys % [:from :to]) out)))))
  (is (= [] (collectors/grade-cljel 0.95 []))))

;; ---------------------------------------------------------------------------
;; scan.collectors/build-collectors — no cljel files: base tiers pass through

(deftest build-collectors-without-cljel-passes-the-base-tiers-through
  (let [call-edge  {:from "a/f" :to "a/g" :relation :calls}
        proto-edge {:from "a/R" :to "a/P" :relation :implements}
        edn-edge   {:from "cfg" :to "a/f" :relation :references}
        ;; var-defs also feeds the protocol containment collector, so it is a
        ;; real (header-free) row vector rather than a bare sentinel keyword.
        vd         [{:ns 'a :name 'f :defined-by 'clojure.core/defn :file "file:///a.clj"}]
        cs         (collectors/build-collectors
                    {:call-graph     ::cg
                     :var-defs       vd
                     :file-ns        {}
                     :fs-walked-fns  {}
                     :edn-trees-data ::edn
                     :collect-call   (fn [cg _ids] (if (= ::cg cg) [call-edge] []))
                     :collect-proto  (fn [v _ids] (if (= vd v) [proto-edge] []))
                     :collect-edn    (fn [t _ids] (if (= ::edn t) [edn-edge] []))})]
    (testing "every closure the core consumes is present"
      (is (every? fn? ((juxt :collect-call-fn :collect-proto-fn :collect-mxo-fn
                             :collect-edn-fn :collect-schema-fn :collect-render-fn) cs))))
    (testing "no cljel files: the analyzer never ran"
      (is (nil? (:cljel-call-graph cs))))
    (testing "the injected base collectors receive the scan's own inputs"
      (is (= [call-edge] (vec ((:collect-call-fn cs) #{"a/f"}))))
      (is (= [proto-edge] (vec ((:collect-proto-fn cs) #{"a/R"}))))
      (is (= [edn-edge] (vec ((:collect-edn-fn cs) #{"a/f"})))))))

;; ---------------------------------------------------------------------------
;; scan.result/assemble

(deftest assemble-carries-the-shared-keys
  (let [core-r {:all-ids [1 2 3] :edge-count 7}
        out    (result/assemble core-r {:errors ["e"] :warnings ["w"]} nil)]
    (is (= 3 (:snippets out)))
    (is (= 7 (:edges out)))
    (is (= 0 (:reconciled out)) "a nil reconcile count reads as zero")
    (is (= ["e"] (:errors out)))
    (is (= ["w"] (:warnings out)))
    (is (contains? out :edge-classes))
    (is (contains? out :needs-rescan))))
