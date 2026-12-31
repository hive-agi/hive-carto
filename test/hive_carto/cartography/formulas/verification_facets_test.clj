;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.verification-facets-test
  "hive-test facets for the formula verifier `formulas.verification`, over its
   pure seams only: path canonicalization and coverage anchors (property +
   golden), and the conservative facet-coverage projection (golden). The
   sandboxed-JVM paths stay with verification-test / -process-test /
   -worker-test."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.cartography.formulas.verification :as v]))

(def ^:private gen-seg (gen/elements ["src" "a" "b-c" "x.clj" "d_e.cljc"]))

(def ^:private gen-rel (gen/fmap #(str/join "/" %) (gen/vector gen-seg 1 4)))

;; PROPERTY: canonicalizing a safe relative path is idempotent, and its anchor
;; is file: plus that canonical path.
(defspec canonical-file-is-idempotent 300
  (prop/for-all [p gen-rel]
    (let [c (v/canonical-file p)]
      (and (= c (v/canonical-file c))
           (= (str "file:" c) (v/file-anchor p))))))

(deftest unsafe-paths-are-refused
  (doseq [bad ["" "../x.clj" "/abs/x.clj"]]
    (is (thrown? clojure.lang.ExceptionInfo (v/canonical-file bad)) bad)))

(deftest-golden facet-coverage-is-conservative
  "test/golden/carto/formula-verification-facet-coverage.edn"
  (let [session {:changed-anchors ["a/b" "file:src/c.clj"]
                 :files [{:role :test :anchor "a/b"} {:role :test :anchor "z/z"}
                         {:role :source :anchor "file:src/c.clj"}]}]
    {:ok       (v/facet-coverage session {:tests {:observed? true :status :ok}})
     :failed   (v/facet-coverage session {:tests {:observed? true :status :fail}})
     :unobserved (v/facet-coverage session {:tests {:observed? false}})}))
