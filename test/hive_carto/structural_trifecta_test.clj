;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.structural-trifecta-test
  "Schema-derived facets for the `structural` facade, driven by its `m/=>`
   contracts. The facade installs hive-carto's own hive-shape provider on
   first use, so these run in a bare JVM with no host boot."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.structural :as st]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: a parsed qn re-joins to the qn it came from.
(hst/deftrifecta-from-schema parse-qn-round-trips
  st/parse-qn
  {:in  (cio/in #'st/parse-qn)
   :out (cio/out #'st/parse-qn)
   :rel (fn [[qn] out]
          (or (nil? out) (= qn (str/join "/" (take 2 out)))))
   :num-tests 100})

;; THEOREM: an outline of source text names its ns or answers nil.
(hst/deftrifecta-from-schema file-outline-is-a-map-or-nil
  st/file-outline
  {:in  (cio/in #'st/file-outline)
   :out (cio/out #'st/file-outline)
   :rel (fn [_ out] (or (nil? out) (contains? out :forms)))
   :num-tests 100})

(deftest-golden structural-reads-of-a-literal-source
  "test/golden/hive-carto/structural-reads.edn"
  (let [src "(ns a.b (:require [c.d :as d]))\n(defn f [x] (d/g x))\n(defmethod m :k [_] 1)"]
    {:parse-qn    [(st/parse-qn "a.b/f") (st/parse-qn "a.b/m:k") (st/parse-qn "nope")]
     :extract     (select-keys (st/extract-form {:source src :name "f"}) [:form-str :type :name])
     :missing     (contains? (st/extract-form {:source src :name "zz"}) :error)
     :ns-name     (:ns-name (st/ns-declaration {:source src}))
     :outline-ns  (:ns (st/file-outline src))
     :forms       (count (:forms (st/file-outline src)))}))

(deftest ensure-provider-is-idempotent
  (is (nil? (st/ensure-provider!)))
  (is (nil? (st/ensure-provider!))))
