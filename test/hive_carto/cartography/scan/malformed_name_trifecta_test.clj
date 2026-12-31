;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.malformed-name-trifecta-test
  "Malformed outline names cross the collector, batch loop and result boundary
   as explicit failures; valid snippets and clean-file behavior stay unchanged."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.parser-pool.worker :as worker]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-carto.cartography.scan.diagnostics :as diagnostics]
            [hive-carto.cartography.scan.loop :as scan-loop]
            [hive-carto.cartography.scan.result :as result]))

(def ^:private file-path "src/demo/core.clj")
(def ^:private namespace-name "demo.core")

(defn scan-projection
  "Run the incremental collector and the shared caller/result rail with all IO
   stubbed. This is the single subject for golden and property facets."
  [forms]
  (let [collected (collect/forms->entries forms file-path namespace-name)
        batch     (diagnostics/merge-collected-file
                   {:entries {} :errors []} file-path collected)
        pulled?   (atom false)
        core      (scan-loop/scan-project-core*
                   {:pull-batch-fn (fn [] (when-not @pulled?
                                           (reset! pulled? true) batch))
                    :embed-fn (fn [entries]
                                (into {} (map (fn [[qn _]] [qn (str "id:" qn)])) entries))
                    :mem-check-fn (constantly {:level :ok :heap-pct 10})
                    :collect-call-fn (constantly [])
                    :collect-proto-fn (constantly [])
                    :collect-mxo-fn (constantly [])
                    :write-edges-fn (fn [edges]
                                      {:requested (count edges) :committed (count edges)})})
        diag      (result/assemble-diagnostics
                   {:kind :rescan :files 1 :forms (count (:all-ids core))
                    :edges 1 :call-graph-input-size 1 :core-r core
                    :split-cljel? false})
        report    (result/assemble core diag 0)
        malformed (:malformed-form-names report)]
    {:entries (:entries batch)
     :failure-names (mapv :name (:form-name-failures core))
     :malformed-form-names malformed
     :needs-rescan (:needs-rescan report)
     :certified-files (vec (sort (:certified-files core)))
     :warnings (:warnings report)}))

(def ^:private valid-names
  #{"alpha" "beta-2" "reset!" "valid?" "x->y"})

(def ^:private malformed-names
  ["^:private leaked" "two names" " " "^meta"])

(def ^:private gen-forms
  (gen/vector
   (gen/let [form-name (gen/elements (concat valid-names malformed-names))
             line      (gen/choose 1 100)]
     {:name form-name :type :defn :line line :arities []})
   0 10))

(defn- valid-then-failures?
  [forms {:keys [entries failure-names malformed-form-names needs-rescan
                 certified-files]}]
  (let [valid   (filter (comp valid-names :name) forms)
        invalid (remove (comp valid-names :name) forms)]
    (and (= (set (map #(str namespace-name "/" (:name %)) valid)) (set (keys entries)))
         (= (mapv :name invalid) failure-names)
         (= (count invalid) (:count malformed-form-names 0))
         (= (boolean (seq invalid)) needs-rescan)
         (= (if (seq invalid) [] [file-path]) certified-files))))

(deftrifecta malformed-name-failure-rail
  hive-carto.cartography.scan.malformed-name-trifecta-test/scan-projection
  {:golden-path "test/golden/cartography/scan/malformed-form-names.edn"
   :cases {:valid [{:name "alpha" :type :defn :line 3 :arities []}]
           :mixed [{:name "alpha" :type :defn :line 3 :arities []}
                   {:name "^:private leaked" :type :defn :line 7 :arities []}
                   {:name "beta-2" :type :def :line 11}]
           :bounded (mapv (fn [n]
                            {:name (str "bad name " n) :type :defn :line n})
                          (range 1 8))}
   :gen gen-forms
   :pred (fn [forms]
           (valid-then-failures? forms (scan-projection forms)))
   :property-type :totality
   :num-tests 100})

(deftest sample-is-bounded-but-count-is-total
  (let [out (scan-projection (mapv (fn [n]
                                     {:name (str "bad name " n) :line n})
                                   (range 1 8)))]
    (is (= 7 (get-in out [:malformed-form-names :count])))
    (is (= 5 (count (get-in out [:malformed-form-names :sample]))))
    (is (= 7 (count (:failure-names out))))))

(deftest semantic-merge-preserves-the-failure-rail
  (let [collected (collect/forms->entries
                   [{:name "^:private leaked" :line 7}] file-path namespace-name)
        merged    (collect/merge-var-def-entries
                   collected [{:ns 'demo.core :name 'semantic :row 9}]
                   file-path namespace-name)]
    (is (= ["^:private leaked"]
           (mapv :name (collect/collection-failures merged))))
    (is (contains? merged "demo.core/semantic"))))

(deftest warm-pool-uses-the-same-failure-rail
  (testing "the full-scan worker preserves the same explicit value and valid entry"
    (let [collected (worker/collect-from-outline
                     {:outline {:forms [{:name "alpha" :type :defn :arities []}
                                        {:name "two names" :line 8}]}
                      :ns-name namespace-name
                      :signature-fn (fn [_] "(defn alpha [])")
                      :file file-path})
          batch     (diagnostics/merge-parser-reply
                     {:entries {} :errors []}
                     {:adt/variant :result/ok :file file-path :entries collected})]
      (is (= ["two names"] (mapv :name (collect/collection-failures collected))))
      (is (= ["two names"] (mapv :name (:form-name-failures batch))))
      (is (contains? (:entries batch) "demo.core/alpha"))
      (is (empty? (:parsed-files batch))))))
