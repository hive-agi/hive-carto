;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.rename-schema-test
  "rename-symbol (KG mode) rewrites the subject of an attached (m/=> old …)
   schema so the contract tracks its renamed target.

   Isolated — KG resolution (resolve-qn, carto-callers) is stubbed and the
   source is an ephemeral tmp file. Asserts on patch DATA (rename-symbol is a
   pure builder); positional-replace apply-correctness is covered by the
   patch-apply-positional keystone tests."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.read :as queries]
            [hive-carto.artisan.carto.plan.resolve-qns :as resolve-qns]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.artisan.carto.recipes.rename :as rename]))

(def ^:private src-body
  (str "(ns my.app.core)\n\n"                 ; line 1
       "(defn old-fn [x] (inc x))\n\n"        ; line 3
       "(defn caller [y] (old-fn y))\n\n"     ; line 5
       "(m/=> old-fn [:=> [:cat :int] :int])\n")) ; line 7

(defn- tmp! [content]
  (let [f (doto (java.io.File/createTempFile "rename-schema-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(defn- replace-ops [p]
  (->> (patch/flatten-patch p)
       (filterv #(= :patch/replace-form (:adt/variant %)))))

(deftest kg-rename-emits-positional-schema-replace
  (testing "rename-symbol builds a positional replace that renames the schema subject"
    (let [file (tmp! src-body)
          resolve* (fn [qn _scope]
                     (when (= qn "my.app.core/old-fn")
                       {:qn qn :file file :line 3
                        :form-text "(defn old-fn [x] (inc x))"}))]
      (with-redefs [resolve-qns/resolve-qn resolve*
                    queries/carto-callers  (fn [_] [])]
        (let [p       (rename/rename-symbol {:qn "my.app.core/old-fn" :new-name "new-fn"
                                             :scope "rn-test"})
              ops     (replace-ops p)
              def-op  (some #(when (= "my.app.core/old-fn" (:qn %)) %) ops)
              sch-op  (some #(when (str/includes? (str (:new-body %)) "(m/=> new-fn") %) ops)]
          (is (some? def-op) "def replace present")
          (is (str/includes? (str (:new-body def-op)) "(defn new-fn") "defn renamed")
          (is (some? sch-op) "schema replace present with renamed subject")
          (is (not (str/includes? (str (:new-body sch-op)) "old-fn")) "no stale subject in schema body")
          (let [tgt (:target sch-op)]
            (is (= :target/file-position (:adt/variant tgt)) "schema targeted positionally")
            (is (= file (:file tgt)) "schema replace targets the source file")
            (is (= 7 (:line tgt)) "schema replace anchored at the schema's line")))))))

(deftest kg-rename-no-schema-emits-no-schema-op
  (testing "a symbol with no attached schema emits only the def/caller replaces"
    (let [file (tmp! (str "(ns my.app.core)\n\n(defn lonely [x] (inc x))\n"))
          resolve* (fn [qn _scope]
                     (when (= qn "my.app.core/lonely")
                       {:qn qn :file file :line 3
                        :form-text "(defn lonely [x] (inc x))"}))]
      (with-redefs [resolve-qns/resolve-qn resolve*
                    queries/carto-callers  (fn [_] [])]
        (let [p   (rename/rename-symbol {:qn "my.app.core/lonely" :new-name "solo"
                                         :scope "rn-test"})
              ops (replace-ops p)]
          (is (some #(= "my.app.core/lonely" (:qn %)) ops) "def replace present")
          (is (not (some #(= :target/file-position (:adt/variant (:target %))) ops))
              "no positional schema op when there is no schema"))))))

;; ---------------------------------------------------------------------------
;; SCHEMA-AA-7 — same-physical-line double satellites
;; ---------------------------------------------------------------------------

(deftest kg-rename-schema-target-carries-col
  (testing "positional schema replace anchors on (line, col) so same-line forms disambiguate"
    (let [file (tmp! src-body)
          resolve* (fn [qn _scope]
                     (when (= qn "my.app.core/old-fn")
                       {:qn qn :file file :line 3 :form-text "(defn old-fn [x] (inc x))"}))]
      (with-redefs [resolve-qns/resolve-qn resolve*
                    queries/carto-callers  (fn [_] [])]
        (let [p      (rename/rename-symbol {:qn "my.app.core/old-fn" :new-name "new-fn"
                                            :scope "rn-test"})
              sch-op (some #(when (str/includes? (str (:new-body %)) "(m/=> new-fn") %)
                            (replace-ops p))
              tgt    (:target sch-op)]
          (is (= 7 (:line tgt)))
          (is (pos-int? (:col tgt)) "schema target carries a start column"))))))

(deftest same-line-double-satellite-both-renamed
  (testing "two satellites on ONE physical line are BOTH co-renamed, not silently corrupted"
    ;; `(m/=> f …) (s/fdef f …)` share line 5. The col-less positional replace
    ;; used to resolve BOTH ops to the first form → op2 clobbered op1 (malli
    ;; satellite destroyed, spec subject left stale). f→renamed is length-changing,
    ;; so it also exercises the descending-[line col] apply order.
    (let [src  (str "(ns my.app.core)\n\n"
                    "(defn f [x] x)\n\n"
                    "(m/=> f [:=> [:cat :int] :int]) (s/fdef f :ret int?)\n")
          file (tmp! src)
          resolve* (fn [qn _scope]
                     (when (= qn "my.app.core/f")
                       {:qn qn :file file :line 3 :form-text "(defn f [x] x)"}))]
      (with-redefs [resolve-qns/resolve-qn resolve*
                    queries/carto-callers  (fn [_] [])]
        (let [p        (rename/rename-symbol {:qn "my.app.core/f" :new-name "renamed" :scope "rn-test"})
              ;; Isolate the positional schema ops (they carry file+line+col);
              ;; the qn-keyed def/caller replaces need a live store to resolve a
              ;; file and are out of scope for this same-line apply regression.
              sch-ops  (filterv #(= :target/file-position (:adt/variant (:target %)))
                                (patch/flatten-patch p))]
          (is (= 2 (count sch-ops)) "one positional op per same-line satellite")
          (patch-apply/apply-patch! (apply patch/concat-patch sch-ops) {})
          (let [out (slurp file)]
            (is (str/includes? out "(m/=> renamed [:=> [:cat :int] :int]) (s/fdef renamed :ret int?)")
                "both same-line satellites renamed on one line")
            (is (not (str/includes? out "=> f ")) "no stale malli subject")
            (is (not (str/includes? out "fdef f ")) "no stale spec subject")))))))
