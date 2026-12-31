;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.lsp-source-ext-trifecta-test
  "Trifecta contract for the analyzer-dialect boundary of a scan
.

   Subject: `kondo-data/clj-file?` and `discovery/discover-missed-clj` both
   ask hive-shape's `lsp-source-ext?` whether the analyzer surfaces var-defs
   for a path. The subject projects one path to the verdict of BOTH call
   sites, so a drift between them shows up as a golden or property failure.

   Facets:
   - golden:   stable verdicts over every tracked dialect and a few non-code paths
   - property: total over generated paths, and the two call sites agree
   - mutation: an admit-everything and a reject-everything boundary are caught"
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.scan.kondo-data :as kd]))

(defn run-boundary
  "Verdict of both analyzer-boundary call sites for `path`:
   {:clj-file? bool :discovered? bool}."
  [path]
  {:clj-file?   (kd/clj-file? path)
   :discovered? (contains? (discovery/discover-missed-clj
                            {:candidates [path]
                             :existing-file-ns #{}
                             :exists-fn (constantly true)
                             :clj-ns-fn (constantly "acme.core")})
                           path)})

(def ^:private cases
  {:clj    "src/acme/core.clj"
   :cljc   "src/acme/core.cljc"
   :cljs   "src/acme/core.cljs"
   :cljd   "src/acme/core.cljd"
   :cljel  "src/acme/core.cljel"
   :edn    "deps.edn"
   :md     "README.md"
   :py     "src/acme/core.py"
   :no-ext "Makefile"})

(def ^:private gen-path
  (gen/fmap (fn [[stem ext]] (str "src/" stem ext))
            (gen/tuple gen/string-alphanumeric
                       (gen/elements [".clj" ".cljc" ".cljs" ".cljd" ".cljel"
                                      ".edn" ".bb" ".md" ".py" ""]))))

(defn- verdicts-agree?
  "Property predicate (receives OUTPUT): both call sites give one boolean answer."
  [out]
  (and (boolean? (:clj-file? out))
       (= (:clj-file? out) (:discovered? out))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta analyzer-boundary-contract
  hive-carto.cartography.scan.lsp-source-ext-trifecta-test/run-boundary
  {:golden-path   "test/golden/scan/lsp-source-ext-boundary.edn"
   :cases         cases
   :gen           gen-path
   :pred          verdicts-agree?
   :property-type :pred
   :num-tests     100
   :mutations
   [["admit-everything" (fn [_path] {:clj-file? true :discovered? true})]
    ["reject-everything" (fn [_path] {:clj-file? false :discovered? false})]]})
