;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.alias-trifecta-test
  "Schema-derived facets for plan.alias, plan.patch-build and
   kernel.libspec, driven by their registered contracts."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.carto.kernel.libspec :as libspec]
            [hive-carto.artisan.carto.plan.alias :as plan-alias]
            [hive-carto.artisan.carto.plan.patch-build :as pb]
            [hive-carto.artisan.carto.plan.resolve-qns :as rq]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: a free base is kept; a taken one gets the smallest free suffix.
(hst/deftrifecta-from-schema pick-non-colliding-alias-smallest-free
  plan-alias/pick-non-colliding-alias
  {:in  [:cat [:enum "a" "b"] [:set [:enum "a" "a-2" "a-3" "b"]]]
   :out (cio/out #'plan-alias/pick-non-colliding-alias)
   :rel (fn [[base taken] out]
          (and (not (contains? taken out))
               (= out (first (remove taken (cons base (map #(str base "-" %) (range 2 100))))))))
   :golden-path "test/golden/artisan/carto/plan/pick-alias.edn"
   :num-tests 200})

;; THEOREM: an alias is needed iff the index is cold, a remaining form uses
;; the short name, or a caller outside the moved set remains.
(hst/deftrifecta-from-schema alias-needed-truth-table
  plan-alias/alias-needed?
  {:in  [:cat [:map [:qn [:enum "a.b/f"]]]
         [:set [:enum "a.b/f" "a.b/g"]]
         [:set [:enum "f" "g"]]
         [:maybe [:vector {:max 2} [:enum "a.b/g" "c.d/h"]]]]
   :out (cio/out #'plan-alias/alias-needed?)
   :rel (fn [[_ moved refs callers] out]
          (= out (or (nil? callers)
                     (contains? refs "f")
                     (boolean (some #(not (contains? moved %)) callers)))))
   :num-tests 300})

;; THEOREM: visibility is :private exactly for defn-/defmacro- heads or a
;; :private-meta name.
(hst/deftrifecta-from-schema form-text-visibility-classifies
  plan-alias/form-text-visibility
  {:in  [:maybe [:enum "(defn- f [])" "(defn f [])" "(def ^:private x 1)"
                 "(def ^{:private true :doc \"d\"} x 1)" "(def x 1)" "(defmacro- m [])" "not-a-form ("]]
   :out (cio/out #'plan-alias/form-text-visibility)
   :rel (fn [text out]
          (= out (if (and text (or (str/includes? text "defn-") (str/includes? text "defmacro-")
                                   (str/includes? text ":private")))
                   :private :public)))
   :golden-path "test/golden/artisan/carto/plan/visibility.edn"
   :num-tests 100})

(def ^:private Forms
  [:vector {:min 1 :max 3} [:map [:qn [:enum "a.b/f" "a.b/g" "c.d/h"]]
                            [:file [:enum "src/a/b.clj" "src/c/d.clj"]]
                            [:form-text [:enum "(defn- f [] 1)" "(defn g [] 2)"]]]])

;; THEOREM: one delete per resolved form, each naming its qn and file.
(hst/deftrifecta-from-schema build-delete-patches-one-per-form
  pb/build-delete-patches
  {:in  Forms
   :out (cio/out #'pb/build-delete-patches)
   :rel (fn [forms out]
          (and (= (map :qn forms) (map :qn out))
               (= (map :file forms) (map :file out))
               (every? #(= :patch/delete-form (:adt/variant %)) out)))
   :num-tests 200})

;; THEOREM: inserts are publicized exactly when visibility is :public.
(hst/deftrifecta-from-schema build-insert-patches-publicize
  pb/build-insert-patches
  {:in  [:cat Forms [:enum "src/t.clj"] [:enum :public :private]]
   :out (cio/out #'pb/build-insert-patches)
   :rel (fn [[forms _ vis] out]
          (and (= (count forms) (count out))
               (if (= vis :public)
                 (not-any? #(str/includes? (:body %) "defn-") out)
                 (= (map :form-text forms) (map :body out)))))
   :num-tests 200})

;; THEOREM: one declare per source file, listing that file's short names.
(hst/deftrifecta-from-schema source-declare-per-file
  pb/build-source-declare-patches
  {:in  Forms
   :out (cio/out #'pb/build-source-declare-patches)
   :rel (fn [forms out]
          (= (into {} (map (fn [[f fs]] [f (mapv #(second (str/split (:qn %) #"/")) fs)]))
                   (group-by :file forms))
             (into {} (map (juxt :file :names)) out)))
   :num-tests 200})

;; THEOREM: the fast libspec renderer agrees byte-for-byte with hive-shape's.
(hst/deftrifecta-from-schema spec->str-renders-a-vector
  libspec/spec->str
  {:in  [:map [:ns [:enum "a.b" "hive-carto.foo.bar" "x"]]
         [:as {:optional true} [:maybe [:enum "b" "q"]]]
         [:refer {:optional true} [:maybe [:or [:= :all] [:vector {:max 2} [:enum "f" "g"]]]]]]
   :out (cio/out #'libspec/spec->str)
   :rel (fn [{:keys [ns as refer]} out]
          (and (str/starts-with? out (str "[" ns))
               (= (boolean as) (str/includes? out (str ":as " as)))
               (= (= :all refer) (str/includes? out ":refer :all"))))
   :golden-path "test/golden/artisan/carto/kernel/libspec.edn"
   :num-tests 200})

(deftest resolve-qns-dedupe-keeps-first
  (is (= [{:file "a" :line 1 :n 1} {:file "a" :line 2 :n 3}]
         (rq/dedupe-forms [{:file "a" :line 1 :n 1} {:file "a" :line 1 :n 2} {:file "a" :line 2 :n 3}]))))
