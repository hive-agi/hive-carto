;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.schema-comove-invert-test
  "SCHEMA-AA-4 leg (b): the move-form frozen inverse reconstructs a co-moved
   schema satellite. Before this, adding a satellite regressed reversibility —
   the nameless satellite insert-form had no :created qn, so invert-with-state
   degraded the WHOLE inverse to :needs-state and `plan` reported
   :reversible? false / :inverse-kind :none for a move that a plain move
   reported reversible.

   The inverse reconstructs the satellite as a unit: the source delete-form
   (:with-schemas?) inverse re-inserts defn AND satellites into source; the
   destination defn insert inverts to a :with-schemas? delete that strips defn
   + satellite from dest; each satellite insert + the schema require add invert
   to :empty. Pure verdict-shape targets + an end-to-end forward/inverse
   round-trip on ephemeral files."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.action-algebra.core :as aac]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.carto-editing.patch-apply :as pa]))

(defn- tmp! [content pfx]
  (let [t (doto (java.io.File/createTempFile pfx ".clj") .deleteOnExit)]
    (spit t content)
    (.getAbsolutePath t)))

(defn- move-ctx
  [source-file target-file]
  (let [schema-spec {:ns "malli.core" :as "m"}]
    {:source            {"foo/g" "(defn g [] 1)"}
     :proposed          {"foo/g" "(defn g [] 1)"}
     :file-of           {"foo/g" source-file}
     :effect-set        {"foo/g" #{}}
     :requires          {"foo/g" #{}}
     :move/to-ns        "dest"
     :move/target       {:status :existing :file target-file :ns "dest"}
     :move/requirements {:status :resolved
                         :all #{"malli.core"}
                         :source-specs [schema-spec]
                         :target-specs []
                         :present-specs []
                         :add-specs [schema-spec]
                         :conflicts []
                         :missing-source-nses #{}}
     :schemas           {"foo/g" [{:text    "(m/=> g [:=> [:cat] :int])"
                                    :require schema-spec}]}}))

(def ^:private sat-ctx (move-ctx "/tmp/src.clj" "/tmp/dest.clj"))

(defn- plain-ctx [ctx]
  (-> ctx
      (dissoc :schemas)
      (assoc :move/requirements {:status :resolved
                                 :all #{}
                                 :source-specs []
                                 :target-specs []
                                 :present-specs []
                                 :add-specs []
                                 :conflicts []
                                 :missing-source-nses #{}})))

(deftest move-with-satellite-is-reversible
  (testing "a move carrying a satellite is as reversible as a plain move"
    (let [act (action/action :action/move-form {:qn "foo/g" :to-file "/tmp/dest.clj"})
          v   (:ok (aac/plan act sat-ctx))]
      (is (:reversible? v) "satellite move is reversible (not degraded to :needs-state)")
      (is (= :snapshot-patch (:inverse-kind v)))
      (is (= :reversible (:inverse-status v)) "no op left un-inverted"))))

(deftest move-satellite-inverse-shape
  (testing "inverse strips defn+satellite from dest (:with-schemas?) and
            re-inserts defn+satellite into source"
    (let [act (action/action :action/move-form {:qn "foo/g" :to-file "/tmp/dest.clj"})
          v   (:ok (aac/plan act sat-ctx))
          ops (patch/flatten-patch (:inverse v))
          del (some #(when (= :patch/delete-form (:adt/variant %)) %) ops)
          ins (filterv #(= :patch/insert-form (:adt/variant %)) ops)]
      (is (some? del) "inverse deletes the moved form from dest")
      (is (= "dest/g" (:qn del)) "delete targets the destination qn")
      (is (:with-schemas? del) "the delete co-strips the satellite from dest")
      (is (some #(str/includes? (str (:body %)) "(defn g") ins) "defn re-inserted")
      (is (some #(str/includes? (str (:body %)) "(m/=> g") ins) "satellite re-inserted")
      (is (every? #(= "/tmp/src.clj" (:file %)) ins) "re-inserts target the source file"))))

(deftest plain-move-inverse-unchanged
  (testing "a move with NO satellite keeps the plain 2-op inverse (regression guard)"
    (let [act (action/action :action/move-form {:qn "foo/g" :to-file "/tmp/dest.clj"})
          v   (:ok (aac/plan act (plain-ctx sat-ctx)))
          ops (patch/flatten-patch (:inverse v))
          del (some #(when (= :patch/delete-form (:adt/variant %)) %) ops)]
      (is (:reversible? v))
      (is (= :snapshot-patch (:inverse-kind v)))
      (is (= [:patch/delete-form :patch/insert-form] (mapv :adt/variant ops)))
      (is (not (:with-schemas? del)) "no :with-schemas? strip when there was no satellite"))))

(deftest move-satellite-forward-then-inverse-round-trips
  (testing "apply forward then inverse: satellite ends back in source, dest clean"
    (let [src (tmp! (str "(ns foo\n  (:require [malli.core :as m]))\n\n"
                         "(defn g [] 1)\n\n(m/=> g [:=> [:cat] :int])\n\n(defn h [] 2)\n")
                    "aa4-src-")
          dst (tmp! "(ns bar)\n\n(defn other [] 0)\n" "aa4-dst-")
          ctx (assoc (move-ctx src dst)
                     :move/to-ns "bar"
                     :move/target {:status :existing :file dst :ns "bar"})
          act (action/action :action/move-form {:qn "foo/g" :to-file dst})
          v   (:ok (aac/plan act ctx))]
      (with-redefs [hive-carto.carto-editing.patch-apply/qn->file
                    (fn [q _] (when (= q "foo/g") src))]
        (pa/apply-patch! (:patch v) {}))
      (let [src1 (slurp src) dst1 (slurp dst)]
        (is (not (str/includes? src1 "defn g")) "forward: defn left source")
        (is (not (str/includes? src1 "m/=> g")) "forward: satellite left source")
        (is (str/includes? dst1 "(defn g") "forward: defn in dest")
        (is (str/includes? dst1 "(m/=> g") "forward: satellite in dest"))
      (with-redefs [hive-carto.carto-editing.patch-apply/qn->file
                    (fn [q _] (when (= q "bar/g") dst))]
        (pa/apply-patch! (:inverse v) {}))
      (let [src2 (slurp src) dst2 (slurp dst)]
        (is (str/includes? src2 "(defn g") "inverse: defn restored to source")
        (is (str/includes? src2 "(m/=> g") "inverse: satellite restored to source")
        (is (str/includes? src2 "(defn h") "inverse: sibling form intact")
        (is (not (str/includes? dst2 "defn g")) "inverse: defn removed from dest")
        (is (not (str/includes? dst2 "m/=> g")) "inverse: satellite removed from dest")
        (is (str/includes? dst2 "(defn other") "inverse: dest original untouched")))))
