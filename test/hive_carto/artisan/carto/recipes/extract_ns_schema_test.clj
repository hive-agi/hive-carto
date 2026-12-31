;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.extract-ns-schema-test
  "extract-namespace carries a moved defn's attached (m/=> …) schema into the
   target ns (append) + malli require, and strips it from source.

   Isolated — an ephemeral tmp project skeleton under java.io.tmpdir; the
   patch is applied via apply-patch! sans :scope (no KG verify-isomorphism)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.recipes.extract-ns :as extract-ns]
            [hive-carto.carto-editing.attached-schema :as as]
            [hive-carto.carto-editing.satellite-sites :as sites]
            [hive-carto.carto-editing.patch-apply :as pa]))

(defn- ns->seg [ns-str]
  (-> ns-str (str/replace "." "/") (str/replace "-" "_")))

(defn- mk-project [source-ns target-ns source-body]
  (let [tag     (str (System/currentTimeMillis) "-" (rand-int 1000000))
        dir     (str (System/getProperty "java.io.tmpdir") "/xns-" tag)
        src     (str dir "/src/" (ns->seg source-ns) ".clj")
        tgt     (str dir "/src/" (ns->seg target-ns) ".clj")]
    (io/make-parents src)
    (spit src source-body)
    {:dir dir :src-file src :target-file tgt}))

(def ^:private source-body
  (str "(ns mm.core\n  (:require [malli.core :as m]))\n\n"
       "(defn foo [x] (inc x))\n\n"
       "(defn bar [x] (dec x))\n\n"
       "(m/=> foo [:=> [:cat :int] :int])\n\n"
       "(m/=> bar [:=> [:cat :int] :int])\n"))

(defn- ops-of [patch* variant]
  (->> (patch/flatten-patch patch*)
       (filterv #(= variant (:adt/variant %)))))

(deftest extract-carries-schema-into-target-patch-data
  (testing "patch inserts foo's schema into target + target requires malli.core"
    (let [{:keys [src-file target-file]} (mk-project "mm.core" "mm.ext" source-body)
          p       (extract-ns/extract-namespace
                   {:source-qns  ["mm.core/foo"]
                    :target-ns   "mm.ext"
                    :target-file target-file
                    :source-file src-file
                    :alias-mode  :none
                    :scope       "xns-test"})
          inserts (ops-of p :patch/insert-form)
          _creates (ops-of p :patch/delete-form)
          create  (first (ops-of p :patch/create-file))]
      (is (not (:error p)) (pr-str p))
      (is (some #(str/includes? (str (:body %)) "(m/=> foo") inserts)
          "foo's schema inserted into target")
      (is (not (some #(str/includes? (str (:body %)) "(m/=> bar") inserts))
          "bar's schema NOT carried (bar not moved)")
      (is (str/includes? (str (:ns-form create)) "malli.core")
          "target ns-form requires malli.core"))))

(deftest extract-carries-schema-end-to-end
  (testing "apply-patch! moves foo + its schema, strips schema from source"
    (let [{:keys [src-file target-file]} (mk-project "mm.core" "mm.ext" source-body)
          p (extract-ns/extract-namespace
             {:source-qns  ["mm.core/foo"]
              :target-ns   "mm.ext"
              :target-file target-file
              :source-file src-file
              :alias-mode  :none
              :scope       "xns-test"})
          r (pa/apply-patch! p {})]
      (is (not (= :rollback (:error r))) (pr-str r))
      (let [tgt (slurp target-file)
            src (slurp src-file)]
        (is (str/includes? tgt "(defn foo") "foo defn moved to target")
        (is (str/includes? tgt "(m/=> foo") "foo schema carried to target")
        (is (str/includes? tgt "malli.core") "target requires malli.core")
        (is (not (str/includes? src "(m/=> foo")) "foo schema stripped from source")
        (is (str/includes? src "(m/=> bar") "bar schema stays (bar not moved)")
        (is (str/includes? src "(defn bar") "bar defn stays in source")))))

;; ---------------------------------------------------------------------------
;; SCHEMA-1C/W3 — the cross-file half. A contract for mm.core/foo written in a
;; SIBLING ns is REPOINTED where it lives, and the sibling gains the require
;; that repoint makes it depend on.
;;
;; foreign-sites is graph-first and no carto store is registered in a test JVM,
;; so it is stubbed with a satellite parsed out of the real sibling source by
;; the real parser: the resolver has its own tests, what is unproven here is
;; that extract-ns CONSUMES the seam and discharges both halves.
;; ---------------------------------------------------------------------------

(def ^:private sibling-body
  (str "(ns mm.sib\n  (:require [malli.core :as m]\n            [mm.core :as core]))\n\n"
       "(m/=> core/foo [:=> [:cat :int] :int])\n\n"
       "(defn own [x] x)\n"))

(defn- with-sibling
  "Write a sibling file next to `src-file` and return its path."
  [src-file]
  (let [sib (str/replace src-file #"core\.clj$" "sib.clj")]
    (spit sib sibling-body)
    sib))

(defn- stub-foreign [sib-file]
  (fn [_opts]
    (mapv #(assoc % :file sib-file)
          (as/attached-schemas sibling-body "mm.core/foo"))))

(deftest extract-repoints-a-siblings-contract-and-requires-the-target
  (testing "patch data carries both halves of the cross-file rule"
    (let [{:keys [src-file target-file]} (mk-project "mm.core" "mm.ext" source-body)
          sib (with-sibling src-file)
          p   (with-redefs [sites/foreign-sites (stub-foreign sib)]
                (extract-ns/extract-namespace
                 {:source-qns  ["mm.core/foo"]
                  :target-ns   "mm.ext"
                  :target-file target-file
                  :source-file src-file
                  :alias-mode  :none
                  :scope       "xns-test"}))
          repoints (ops-of p :patch/replace-form)
          reqs     (ops-of p :patch/add-require)]
      (is (not (:error p)) (pr-str p))
      (is (some #(and (= sib (get-in % [:target :file]))
                      (str/includes? (str (:new-body %)) "mm.ext/foo"))
                repoints)
          "the sibling's contract is repointed at the new ns, in place")
      (is (not (some #(str/includes? (str (:new-body %)) "core/foo") repoints))
          "no repoint leaves the old alias-qualified spelling behind")
      (is (some #(and (= sib (:file %)) (= "mm.ext" (:ns %))) reqs)
          "the sibling gains a require of the ns its repointed contract now names"))))

(deftest extract-repointed-sibling-is-loadable-on-disk
  (testing "end to end: the sibling names mm.ext AND requires it"
    (let [{:keys [src-file target-file]} (mk-project "mm.core" "mm.ext" source-body)
          sib (with-sibling src-file)
          p   (with-redefs [sites/foreign-sites (stub-foreign sib)]
                (extract-ns/extract-namespace
                 {:source-qns  ["mm.core/foo"]
                  :target-ns   "mm.ext"
                  :target-file target-file
                  :source-file src-file
                  :alias-mode  :none
                  :scope       "xns-test"}))
          r   (pa/apply-patch! p {})]
      (is (not= :rollback (:error r)) (pr-str r))
      (let [out (slurp sib)]
        (is (str/includes? out "mm.ext/foo")
            "sibling contract repointed at the extracted ns")
        (is (not (str/includes? out "core/foo"))
            "old spelling gone")
        (is (str/includes? out "mm.ext")
            "sibling requires the ns it now names")
        (is (str/includes? out "(defn own") "sibling keeps its own content")
        (is (re-find #"\(:require[^)]*\[?mm\.ext" (str/replace out "\n" " "))
            "mm.ext appears inside the sibling's :require, not only in the body")))))
