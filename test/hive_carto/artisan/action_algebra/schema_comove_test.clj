;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.schema-comove-test
  "SCHEMA-AA-1: the Action-Algebra move-form co-moves a form's attached
   function-schema satellites (m/=> / s/fdef) — stripped from source, carried
   to the destination with their require, as one atomic patch. The satellite is
   nameless (unindexed by carto), associated to its subject symbol, so without
   this the move would orphan the contract (see cartography.detectors.orphaned-schema)."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.core :as core]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.carto-editing.patch :as cep]
            [hive-carto.carto-editing.patch-apply :as pa]
            [hive-carto.artisan.carto.kernel.patch :as kpatch]))

(defn- tmp [content]
  (let [dir (str (System/getProperty "java.io.tmpdir") "/schco-" (java.util.UUID/randomUUID))]
    (.mkdirs (java.io.File. dir))
    (let [p (str dir "/f.clj")] (spit p content) p)))

(def ^:private src-text
  "(ns foo\n  (:require [malli.core :as m]))\n\n(defn g [] 1)\n\n(m/=> g [:=> [:cat] :int])\n\n(defn h [] 2)\n")

(defn- move-ctx
  [to-file schemas]
  (let [schema-specs (vec (keep :require schemas))]
    {:source            {"foo/g" "(defn g [] 1)"}
     :proposed          {"foo/g" "(defn g [] 1)"}
     :move/to-ns        "dest"
     :move/target       {:status :existing :file to-file :ns "dest"}
     :move/requirements {:status :resolved
                         :all (into #{} (map :ns) schema-specs)
                         :source-specs schema-specs
                         :target-specs []
                         :present-specs []
                         :add-specs schema-specs
                         :conflicts []
                         :missing-source-nses #{}}
     :schemas           {"foo/g" schemas}}))

(deftest compile-action-move-form-emits-schema-comove-ops
  (testing "move-form with ctx :schemas emits delete(:with-schemas?) + insert(defn)
            + insert(satellite) + add-require(schema ns)"
    (let [act (action/action :action/move-form {:qn "foo/g" :to-file "/dest.clj"})
          schemas [{:text    "(m/=> g [:=> [:cat] :int])"
                    :require {:ns "malli.core" :as "m"}}]
          ctx (move-ctx "/dest.clj" schemas)
          res (core/compile-action act ctx)
          ops (mapv (fn [o] [(:adt/variant o)
                             (select-keys o [:qn :with-schemas? :file :body :ns :as])])
                    (kpatch/flatten-patch (:ok res)))]
      (is (r/ok? res))
      (is (= 4 (count ops)))
      (is (= :patch/delete-form (ffirst ops)))
      (is (true? (:with-schemas? (second (first ops))))
          "the delete strips the satellite from source")
      (is (some (fn [[v m]] (and (= v :patch/insert-form)
                                 (= (:body m) "(m/=> g [:=> [:cat] :int])"))) ops)
          "satellite inserted into destination")
      (is (some (fn [[v m]] (and (= v :patch/add-require)
                                 (= (:ns m) "malli.core") (= (:as m) "m"))) ops)
          "schema require added to destination"))))

(deftest move-form-with-no-schema-is-plain
  (testing "a form without attached schemas emits the unchanged 2-op move
            (delete without :with-schemas?, insert) — no behaviour change"
    (let [act (action/action :action/move-form {:qn "foo/g" :to-file "/dest.clj"})
          ctx (move-ctx "/dest.clj" [])
          res (core/compile-action act ctx)
          ops (kpatch/flatten-patch (:ok res))]
      (is (r/ok? res))
      (is (= 2 (count ops)))
      (is (not (:with-schemas? (first ops))) "plain delete when no satellites"))))

(deftest move-form-apply-co-moves-satellite
  (testing "applying the move patch strips defn+satellite from source and lands
            defn+satellite+require in the destination"
    (let [src   (tmp src-text)
          dst   (tmp "(ns bar)\n\n(defn other [] 0)\n")
          patch (cep/concat-patch
                 (cep/carto-patch :patch/delete-form {:qn "foo/g" :file src :with-schemas? true})
                 (cep/carto-patch :patch/insert-form {:file dst :body "(defn g [] 1)" :after nil})
                 (cep/carto-patch :patch/insert-form {:file dst :body "(m/=> g [:=> [:cat] :int])" :after nil})
                 (cep/carto-patch :patch/add-require {:file dst :ns "malli.core" :as "m"}))
          res   (pa/apply-patch! patch {})
          src'  (slurp src)
          dst'  (slurp dst)]
      (is (r/ok? res))
      (is (not (str/includes? src' "defn g")) "defn stripped from source")
      (is (not (str/includes? src' "m/=> g")) "satellite stripped from source")
      (is (str/includes? src' "defn h") "sibling form untouched")
      (is (str/includes? dst' "(defn g [] 1)") "defn landed in destination")
      (is (str/includes? dst' "(m/=> g [:=> [:cat] :int])") "satellite landed in destination")
      (is (str/includes? dst' "[malli.core :as m]") "schema require added to destination"))))

(deftest delete-form-with-schemas-is-opt-in
  (testing ":with-schemas? absent leaves the satellite in place — the 17
            delete-form-file callers are unaffected"
    (let [src  (tmp src-text)
          op   (cep/carto-patch :patch/delete-form {:qn "foo/g" :file src})
          res  (pa/execute-op! op nil)
          src' (slurp src)]
      (is (r/ok? res))
      (is (not (str/includes? src' "defn g")) "defn deleted")
      (is (str/includes? src' "m/=> g") "satellite PRESERVED without :with-schemas?"))))
