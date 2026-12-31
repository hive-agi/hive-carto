;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.schema-comove-verb-test
  "SCHEMA-AA-2: the schema-satellite discipline holds across the relocating /
   renaming Action-Algebra verbs beyond move-form (AA-1).

   rename-symbol — the AA plan co-carries the (m/=> subj …)/(s/fdef subj …)
   satellite by rewriting its SUBJECT in place: resolve-ctx routes rename
   through the carto rename composite (which emits a positional/nameless
   replace for the satellite) and core/plan preserves it into the verdict
   patch. No AA-specific code path exists — the substrate already does it;
   these tests lock it against regression.

   extract-effect-to-boundary — the subject STAYS in source (made pure, SAME
   name + arglist); only the hoisted effect moves to a NEW boundary fn. So the
   subject's schema is a co-INVARIANT: it must stay in source, never orphaned
   to the boundary nor duplicated. These guard that invariant.

   Isolated — KG resolution (carto-definition, carto-callers, resolve-qn) is
   stubbed and sources are ephemeral tmp files."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.resolve-ctx :as rctx]
            [hive-carto.artisan.action-algebra.core :as aacore]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.carto.read :as cq]
            [hive-carto.artisan.carto.plan.resolve-qns :as rq]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.recipes.rename :as rename]
            [hive-carto.carto-editing.patch-apply :as pa]))

(defn- tmp! [content pfx]
  (let [t (doto (java.io.File/createTempFile pfx ".clj") .deleteOnExit)]
    (spit t content)
    (.getAbsolutePath t)))

(defn- flat [p] (patch/flatten-patch p))
(defn- replace-ops [p] (filterv #(= :patch/replace-form (:adt/variant %)) (flat p)))

;; =============================================================================
;; rename-symbol — the satellite subject follows the rename (co-move)
;; =============================================================================

(def ^:private rename-src
  (str "(ns my.app.core\n  (:require [malli.core :as m]))\n\n"
       "(defn old-fn [x] (inc x))\n\n"
       "(defn caller [y] (old-fn y))\n\n"
       "(m/=> old-fn [:=> [:cat :int] :int])\n"))

(deftest aa-rename-plan-co-carries-schema-subject
  (testing "resolve-ctx(:action/rename-symbol) → core/plan carries a positional
            replace that renames the m/=> subject old-fn → new-fn"
    (let [f (tmp! rename-src "aa2-rename-")]
      (with-redefs [cq/carto-definition (fn [{:keys [qn]}]
                                          (when (= qn "my.app.core/old-fn")
                                            [{:qn qn :file f}]))
                    cq/carto-callers    (fn [_] [])
                    rq/resolve-qn       (fn [qn _]
                                          (when (= qn "my.app.core/old-fn")
                                            {:qn        qn :file f :line 4
                                             :form-text "(defn old-fn [x] (inc x))"}))]
        (let [ctx (rctx/resolve-ctx {:qn "my.app.core/old-fn" :new-name "new-fn"
                                     :scope "aa2-rn" :verb :action/rename-symbol})
              act (action/action :action/rename-symbol
                                 {:qn "my.app.core/old-fn" :new-name "new-fn"})
              res (aacore/plan act ctx)
              ops (replace-ops (:patch (:ok res)))
              sch (some #(when (str/includes? (str (:new-body %)) "(m/=> new-fn") %) ops)]
          (is (r/ok? res) "plan ok")
          (is (contains? ctx :lowered) "rename lowered into ctx")
          (is (some #(str/includes? (str (:new-body %)) "(defn new-fn") ops) "defn renamed")
          (is (some? sch) "schema-subject rewrite carried in the plan patch")
          (is (not (str/includes? (str (:new-body sch)) "old-fn")) "no stale subject in schema")
          (is (= :target/file-position (:adt/variant (:target sch))) "schema targeted positionally")
          (is (= f (:file (:target sch))) "positional replace targets the source file"))))))

(deftest aa-rename-no-schema-has-no-positional-op
  (testing "a symbol with no attached schema plans without any positional op"
    (let [f (tmp! "(ns my.app.core)\n\n(defn lonely [x] (inc x))\n" "aa2-nosch-")]
      (with-redefs [cq/carto-definition (fn [{:keys [qn]}]
                                          (when (= qn "my.app.core/lonely")
                                            [{:qn qn :file f}]))
                    cq/carto-callers    (fn [_] [])
                    rq/resolve-qn       (fn [qn _]
                                          (when (= qn "my.app.core/lonely")
                                            {:qn        qn :file f :line 3
                                             :form-text "(defn lonely [x] (inc x))"}))]
        (let [ctx (rctx/resolve-ctx {:qn "my.app.core/lonely" :new-name "solo"
                                     :scope "aa2-rn" :verb :action/rename-symbol})
              act (action/action :action/rename-symbol
                                 {:qn "my.app.core/lonely" :new-name "solo"})
              res (aacore/plan act ctx)
              ops (flat (:patch (:ok res)))]
          (is (r/ok? res))
          (is (not (some #(= :target/file-position (:adt/variant (:target %))) ops))
              "no positional schema op when there is no schema"))))))

;; =============================================================================
;; extract-effect-to-boundary — the schema is a co-invariant, stays in source
;; =============================================================================

(def ^:private ee-src
  (str "(ns mm.core\n  (:require [malli.core :as m]))\n\n"
       "(defn charge [amount]\n  (send-payment! amount)\n  :ok)\n\n"
       "(m/=> charge [:=> [:cat :int] :keyword])\n"))

(def ^:private ee-bnd "(ns mm.boundary)\n\n(defn existing [] 0)\n")

(defn- ee-compile [bf]
  (let [act (action/action :action/extract-effect-to-boundary
                           {:qn "mm.core/charge" :boundary-ns "mm.boundary"})
        ctx {:proposed {"mm.core/charge" "(defn charge [amount]\n  :ok)"
                        "mm.boundary"    "(defn charge-io [amount]\n  (send-payment! amount))"}
             :file-of  {"mm.boundary" bf}}]
    (aacore/compile-action act (assoc ctx :action act))))

(deftest aa-extract-effect-emits-no-schema-ops
  (testing "extract-effect compiles to exactly defn-replace + boundary-insert;
            no op touches the m/=> satellite (subject stays, schema invariant)"
    (let [bf   (tmp! ee-bnd "aa2-ee-bnd-")
          pres (ee-compile bf)
          ops  (flat (:ok pres))]
      (is (r/ok? pres))
      (is (= 2 (count ops)) "no schema strip/insert added")
      (is (= #{:patch/replace-form :patch/insert-form} (set (map :adt/variant ops))))
      (is (not (some #(str/includes? (str %) "m/=>") ops))
          "no schema op emitted — the subject stays, its schema is a co-invariant"))))

(deftest aa-extract-effect-keeps-schema-in-source
  (testing "apply leaves the m/=> schema in source (subject stays pure); never
            orphaned to nor duplicated in the boundary file"
    (let [sf   (tmp! ee-src "aa2-ee-src-")
          bf   (tmp! ee-bnd "aa2-ee-bnd-")
          pres (ee-compile bf)]
      (with-redefs [hive-carto.carto-editing.patch-apply/qn->file
                    (fn [qn _] (when (= qn "mm.core/charge") sf))]
        (let [applied (pa/apply-patch! (:ok pres) {})
              src' (slurp sf)
              bnd' (slurp bf)]
          (is (nil? (:error applied)) (pr-str applied))
          (is (str/includes? src' "(m/=> charge") "schema stays in source")
          (is (str/includes? src' "(defn charge") "subject defn stays in source")
          (is (not (str/includes? src' "send-payment!")) "source made pure")
          (is (str/includes? bnd' "charge-io") "hoisted effect landed in boundary")
          (is (not (str/includes? bnd' "m/=>")) "schema NOT duplicated to boundary"))))))

;; =============================================================================
;; s/fdef parity + multi-satellite drift-immunity — exercised through the SAME
;; carto rename composite the AA path lowers rename through. Separate-line
;; satellites are drift-immune: descending-line positional replaces + the fact
;; that qn/positional rewrites preserve line count (rewrite-clj z/root-string
;; never adds/removes newlines), so absolute-line targets never shift.
;; (Same-PHYSICAL-line double satellites are a known low-sev hardening gap —
;; tracked separately; non-idiomatic and absent from real Clojure.)
;; =============================================================================

(defn- rename-apply!
  "Apply the composite rename of `qn`→`new-name` against the ephemeral `file`,
   stubbing KG resolution (single def, no callers). Returns the mutated source."
  [qn new-name def-text line file]
  (with-redefs [rq/resolve-qn (fn [q _] (when (= q qn)
                                          {:qn q :file file :line line :form-text def-text}))
                cq/carto-callers (fn [_] [])
                hive-carto.carto-editing.patch-apply/qn->file (fn [q _] (when (= q qn) file))]
    (let [p (rename/rename-symbol {:qn qn :new-name new-name :scope "aa2-rn"})]
      (pa/apply-patch! p {})
      (slurp file))))

(def ^:private sfdef-src
  (str "(ns my.app.core\n  (:require [clojure.spec.alpha :as s]))\n\n"
       "(defn old-fn [x] (inc x))\n\n"
       "(s/fdef old-fn :args (s/cat :x int?) :ret int?)\n"))

(deftest aa-rename-co-renames-s-fdef-satellite
  (testing "rename co-carries an (s/fdef subj …) satellite identically to m/=>"
    (let [f   (tmp! sfdef-src "aa2-sfdef-")
          out (rename-apply! "my.app.core/old-fn" "new-fn"
                             "(defn old-fn [x] (inc x))" 4 f)]
      (is (str/includes? out "(s/fdef new-fn") "s/fdef subject renamed")
      (is (str/includes? out "(defn new-fn") "defn renamed")
      (is (not (str/includes? out "old-fn")) "no stale subject anywhere"))))

(def ^:private multi-sat-src
  (str "(ns my.app.core\n  (:require [malli.core :as m]\n"
       "            [clojure.spec.alpha :as s]))\n\n"
       "(defn old-fn [x] (inc x))\n\n"
       "(m/=> old-fn [:=> [:cat :int] :int])\n\n"
       "(s/fdef old-fn :args (s/cat :x int?) :ret int?)\n"))

(deftest aa-rename-co-renames-both-separate-line-satellites
  (testing "a subject carrying BOTH (m/=> subj) and (s/fdef subj) on separate
            lines co-renames both, no line drift (descending positional replaces)"
    (let [f      (tmp! multi-sat-src "aa2-multi-")
          before (count (str/split-lines (slurp f)))
          out    (rename-apply! "my.app.core/old-fn" "new-fn"
                                "(defn old-fn [x] (inc x))" 5 f)]
      (is (str/includes? out "(m/=> new-fn") "malli satellite renamed")
      (is (str/includes? out "(s/fdef new-fn") "spec satellite renamed")
      (is (not (str/includes? out "old-fn")) "no stale subject in any satellite")
      (is (= before (count (str/split-lines out))) "no line drift"))))
