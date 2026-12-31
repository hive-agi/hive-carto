;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.move-form-invert-test
  "AAMCP-F2d: the move-form inverse must not over-report `reversible?`.

   The forward move is `delete-form {qn}` ++ `insert-form {file body}`. The
   inverse deletes the relocated form, so it needs the qn the form lives under
   AFTER the move — i.e. <destination-ns>/<name>. The destination is captured
   in ctx as `:move/to-ns` (resolve-ctx reads the to-file's real (ns ..) form).
   `:to-file` is a PATH and must NEVER be glued to the name to fabricate a qn:
   that produced a path-shaped qn no undo could resolve, while `plan` still
   claimed `reversible? true`. Absent `:move/to-ns`, the inverse must honestly
   degrade to :needs-state. Pure target — literal ctx, zero IO."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.artisan.action-algebra.core :as aac]
            [hive-carto.artisan.action-algebra.invert :as invert]))

(defn- move-action [qn to-file]
  {:adt/type :Action :adt/variant :action/move-form :qn qn :to-file to-file})

(defn- move-ctx
  "Fully resolved pure ctx for an existing, dependency-free destination."
  [target]
  {:source            {"a.b/foo" "(defn foo [] 1)"}
   :proposed          {"a.b/foo" "(defn foo [] 1)"}
   :file-of           {"a.b/foo" "a/b.clj"}
   :effect-set        {"a.b/foo" #{}}
   :requires          {"a.b/foo" #{}}
   :move/to-ns        (:ns target)
   :move/target       target
   :move/requirements {:status :resolved
                       :all #{}
                       :source-specs []
                       :target-specs []
                       :present-specs []
                       :add-specs []
                       :conflicts []
                       :missing-source-nses #{}}})

(defn- delete-qn
  "The qn the inverse's delete-form op targets, or nil."
  [inverse]
  (->> (patch/flatten-patch inverse)
       (filter #(= :patch/delete-form (:adt/variant %)))
       first :qn))

(deftest created-qn-built-from-dest-ns-not-path
  (testing "with :move/to-ns resolved, the inverse deletes <dest-ns>/<name>"
    (let [action (move-action "a.b/foo" "src/x/y.clj")
          ctx    (move-ctx {:status :existing :file "src/x/y.clj" :ns "x.y"})
          v      (:ok (aac/plan action ctx))]
      (is (:reversible? v))
      (is (= :snapshot-patch (:inverse-kind v)))
      (is (= "x.y/foo" (delete-qn (:inverse v)))
          "delete targets the destination NAMESPACE qn, not the to-file path")
      (is (not= "src/x/y.clj/foo" (delete-qn (:inverse v)))
          "the path-shaped qn (the F2d bug) is never produced"))))

(deftest missing-target-is-explicitly-refused
  (testing "a missing target file has no executable patch or inverse"
    (let [action (move-action "a.b/foo" "src/x/y.clj")
          ctx    (move-ctx {:status :missing :file "src/x/y.clj" :ns "x.y"})
          v      (:ok (aac/plan action ctx))]
      (is (nil? (:patch v)))
      (is (= :needs-target (get-in v [:patch-status :error])))
      (is (= :existing-target-file (get-in v [:patch-status :need])))
      (is (false? (:reversible? v))
          "reversible? is not over-reported when no move can execute")
      (is (nil? (:inverse v)))
      (is (= :none (:inverse-kind v)))
      (is (= :no-patch (:inverse-status v))
          "the target refusal is surfaced before inverse construction"))))

(deftest state-for-created-uses-ns
  (testing "state-for derives :created from :move/to-ns, nil when absent"
    (let [action (move-action "a.b/foo" "src/x/y.clj")]
      (is (= ["x.y/foo"]
             (:created (invert/state-for action {:move/to-ns "x.y"}))))
      (is (= [nil]
             (:created (invert/state-for action {})))
          "no path-shaped qn fallback"))))

(deftest full-move-inverse-round-trips-shape
  (testing "inverse is [delete dest-qn, insert original-file original-body]"
    (let [action (move-action "a.b/foo" "src/x/y.clj")
          ctx    (move-ctx {:status :existing :file "src/x/y.clj" :ns "x.y"})
          v      (:ok (aac/plan action ctx))
          ops    (patch/flatten-patch (:inverse v))]
      (is (r/ok? (invert/inverse-for action (:patch v) ctx)))
      (is (= [:patch/delete-form :patch/insert-form] (mapv :adt/variant ops))
          "undo unwinds: delete the moved form, then re-insert the original")
      (let [ins (first (filter #(= :patch/insert-form (:adt/variant %)) ops))]
        (is (= "a/b.clj" (:file ins)) "re-inserts into the original file")
        (is (= "(defn foo [] 1)" (:body ins)))))))
