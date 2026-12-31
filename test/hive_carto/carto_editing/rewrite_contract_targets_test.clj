;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.rewrite-contract-targets-test
  "Gap 1 of an earlier bug report: a symbol rename must reach the
   TARGET position of every contract/annotation spine — m/=>, s/fdef, t/ann
   and t/defalias — and leave the rest of each spine byte-identical."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.carto-editing.rewrite :as rw]))

(defn rename-in-spine
  "Rewrite a.b/f -> a.c/f across a file holding `spine` and a caller; return
   the rewritten file text."
  [spine]
  (let [f (doto (java.io.File/createTempFile "rewrite-contract" ".clj")
            (spit (str "(ns foo.contracts)\n\n" spine "\n\n(defn g [x] (a.b/f x))\n")))]
    (try
      (rw/apply-edit-script! {:where {:pattern 'a.b/f :paths [(.getAbsolutePath f)]}
                              :to 'a.c/f}
                             {:root (.getParent f)})
      (slurp f)
      (finally (io/delete-file f true)))))

(deftrifecta contract-target-rename
  rename-in-spine
  {:golden-path "test/golden/carto_editing/rewrite-contract-targets.edn"
   :cases {:malli    "(m/=> a.b/f [:=> [:cat :int] :int])"
           :spec     "(s/fdef a.b/f :args (s/cat :x int?) :ret int?)"
           :typed    "(t/ann a.b/f [Int :-> Int])"
           :defalias "(t/defalias a.b/f (t/U Int))"}
   :gen (gen/elements ["(m/=> a.b/f :any)" "(s/fdef a.b/f :ret any?)"
                       "(t/ann a.b/f t/Any)"])
   :pred (fn [text] (and (not (str/includes? text "a.b/f"))
                         (str/includes? text "a.c/f")))
   :num-tests 10
   :mutations [["no-rename" (fn [_] "(s/fdef a.b/f :ret any?)\n(defn g [x] (a.c/f x))")]
               ["caller-only" (fn [_] "(t/ann a.b/f t/Any)\n(defn g [x] (a.c/f x))")]]})

(deftest fdef-keeps-the-rest-of-its-spine
  (is (= (str "(ns foo.contracts)\n\n(s/fdef a.c/f :args (s/cat :x int?) :ret int?)\n\n"
              "(defn g [x] (a.c/f x))\n")
         (rename-in-spine "(s/fdef a.b/f :args (s/cat :x int?) :ret int?)"))))
