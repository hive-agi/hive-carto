;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.patch-apply-anchor-test
  "Regression: :patch/insert-form and :patch/replace-form must resolve
   anchors through the same `hive-knowledge.structural.anchor` projection.

   Bug (pre-fix):
     A user fed by carto_search (which emits qualified names) would pass
     `:after \"my.ns/alpha\"` to a :patch/insert-form op and get an
     'Anchor form not found' failure, because the raw qn was forwarded to
     `extract-form-by-name` without projection. Meanwhile :patch/replace-form
     always normalised its :qn via `anchor/->short-name` and succeeded with
     the same symbol — the two ops diverged on the same input.

   Fix:
     patch_apply.clj now pipes `:after` (insert-form) and `:anchor-before`
     (alias-def) through `qn->name`, the same projection used by
     replace-form. insert-form and write-form are now locked to identical
     anchor semantics: qn-shaped OR short-shaped strings resolve to the
     same target."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.carto-editing.queries :as queries]
            [hive-carto.carto-editing.behavior-iso :as bi]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.form-ops :as form-ops]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private src-two-defns
  (str "(ns my.app.core)\n\n"
       "(defn alpha [x] (inc x))\n\n"
       "(defn beta  [y] (dec y))\n"))

(defn- temp-clj-file
  [content]
  (let [f (doto (java.io.File/createTempFile "patch-apply-anchor-" ".clj")
            .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

;; =============================================================================
;; :patch/insert-form accepts qn-shaped :after (locks to write-form semantics)
;; =============================================================================

(deftest insert-form-patch-accepts-qn-shaped-after
  (testing ":patch/insert-form with qn-shaped :after resolves the same as short-shaped"
    (let [path-qn    (temp-clj-file src-two-defns)
          path-short (temp-clj-file src-two-defns)
          patch-qn   (patch/carto-patch :patch/insert-form
                                        {:file  path-qn
                                         :body  "(defn gamma [z] z)"
                                         :after "my.app.core/alpha"})
          patch-short (patch/carto-patch :patch/insert-form
                                         {:file  path-short
                                          :body  "(defn gamma [z] z)"
                                          :after "alpha"})
          res-qn    (patch-apply/execute-op! patch-qn)
          res-short (patch-apply/execute-op! patch-short)]
      (is (not (r/err? res-qn))
          "qn-shaped :after must not error — anchor normalised to short")
      (is (not (r/err? res-short))
          "short-shaped :after baseline works")
      (is (str/includes? (slurp path-qn) "gamma")
          "gamma inserted when :after is qn-shaped")
      (is (str/includes? (slurp path-short) "gamma")
          "gamma inserted when :after is short-shaped")
      ;; Both results structurally equivalent — same insertion point
      (let [lines-qn    (str/split-lines (slurp path-qn))
            lines-short (str/split-lines (slurp path-short))
            gamma-qn    (some (fn [[i l]] (when (str/includes? l "gamma") i))
                              (map-indexed vector lines-qn))
            gamma-short (some (fn [[i l]] (when (str/includes? l "gamma") i))
                              (map-indexed vector lines-short))]
        (is (= gamma-qn gamma-short)
            "gamma lands on the same line regardless of anchor shape")))))

(deftest insert-form-patch-nil-after-still-appends-eof
  (testing "nil :after passes through normalisation unchanged — appends at EOF"
    (let [path  (temp-clj-file src-two-defns)
          patch (patch/carto-patch :patch/insert-form
                                   {:file  path
                                    :body  "(defn gamma [z] z)"
                                    :after nil})
          res   (patch-apply/execute-op! patch)]
      (is (not (r/err? res)) "nil :after must not error")
      (let [lines (str/split-lines (slurp path))]
        ;; gamma should be last non-blank top-level form
        (is (str/includes? (last (remove str/blank? lines)) "gamma")
            "nil :after still appends at EOF after normalisation pass")))))

(deftest insert-form-patch-accepts-the-ns-form-as-anchor
  (testing "`<ns>/ns` resolves as an :after anchor and is not shortened"
    (let [path  (temp-clj-file src-two-defns)
          patch (patch/carto-patch :patch/insert-form
                                   {:file  path
                                    :body  "(def ^:private banner \"hi\")"
                                    :after "my.app.core/ns"})
          res   (patch-apply/execute-op! patch)]
      (is (not (r/err? res))
          "qn of the ns form must resolve, not shorten to the bare type")
      (let [lines (str/split-lines (slurp path))
            banner-at (some (fn [[i l]] (when (str/includes? l "banner") i))
                            (map-indexed vector lines))
            alpha-at  (some (fn [[i l]] (when (str/includes? l "alpha") i))
                            (map-indexed vector lines))]
        (is (some? banner-at) "the inserted form is present")
        (is (< banner-at alpha-at)
            "and lands directly after the ns form, ahead of the first defn")))))

(deftest insert-form-patch-before-inserts-ahead-of-anchor
  (testing ":patch/insert-form :before threads through the batch path and inserts ahead of the anchor (not EOF)"
    (let [path  (temp-clj-file src-two-defns)
          patch (patch/carto-patch :patch/insert-form
                                   {:file   path
                                    :body   "(defn gamma [z] z)"
                                    :before "my.app.core/beta"})
          res   (patch-apply/execute-op! patch)]
      (is (not (r/err? res))
          ":before must resolve — the batch path now threads it instead of dropping to EOF")
      (let [src   (slurp path)
            g-idx (str/index-of src "gamma")
            b-idx (str/index-of src "(defn beta")]
        (is (and g-idx b-idx (< g-idx b-idx))
            "gamma lands BEFORE beta — not appended at EOF (the forward-ref bug)")))))

;; =============================================================================
;; Cross-op divergence lock — handle-insert-form and handle-write-form MUST
;; treat qn and short inputs identically at the anchor boundary.
;; =============================================================================

(deftest handle-insert-form-qn-and-short-agree
  (testing "handle-insert-form produces identical output for qn and short :after"
    (let [path-qn    (temp-clj-file src-two-defns)
          path-short (temp-clj-file src-two-defns)
          fake-resolve (fn [_sym] nil)] ; disable event core — spit fallback
      (with-redefs [common/try-resolve fake-resolve]
        (form-ops/handle-insert-form
         {:file path-qn :new-body "(defn gamma [z] z)"
          :after "my.app.core/alpha"})
        (form-ops/handle-insert-form
         {:file path-short :new-body "(defn gamma [z] z)"
          :after "alpha"}))
      (is (= (slurp path-qn) (slurp path-short))
          "qn-shaped and short-shaped :after must produce byte-identical output"))))

(deftest handle-insert-form-qn-and-short-agree-on-before
  (testing "handle-insert-form produces identical output for qn and short :before"
    (let [path-qn    (temp-clj-file src-two-defns)
          path-short (temp-clj-file src-two-defns)
          fake-resolve (fn [_sym] nil)]
      (with-redefs [common/try-resolve fake-resolve]
        (form-ops/handle-insert-form
         {:file path-qn :new-body "(defn gamma [z] z)"
          :before "my.app.core/beta"})
        (form-ops/handle-insert-form
         {:file path-short :new-body "(defn gamma [z] z)"
          :before "beta"}))
      (is (= (slurp path-qn) (slurp path-short))
          "qn-shaped and short-shaped :before must agree"))))

;; =============================================================================
;; Clear error for missing anchor (post-normalisation)
;; =============================================================================

(deftest insert-form-patch-missing-anchor-errors-clearly
  (testing "missing anchor form produces an error that names the short-name"
    (let [path  (temp-clj-file src-two-defns)
          patch (patch/carto-patch :patch/insert-form
                                   {:file  path
                                    :body  "(defn gamma [z] z)"
                                    :after "my.app.core/does-not-exist"})
          res   (patch-apply/execute-op! patch)]
      (is (r/err? res) "non-existent anchor produces r/err")
      (let [detail (str (:detail res))]
        ;; Post-normalisation the anchor is the short-name; the error
        ;; surfaces that exact token so the user sees what was searched.
        (is (str/includes? detail "does-not-exist")
            "error mentions the short-name portion of the qn anchor")))))

;; =============================================================================
;; :patch/alias-def anchor-before normalisation
;; =============================================================================

(deftest alias-def-patch-accepts-qn-shaped-anchor-before
  (testing ":patch/alias-def with qn-shaped :anchor-before resolves correctly"
    (let [path  (temp-clj-file src-two-defns)
          patch (patch/carto-patch :patch/alias-def
                                   {:file          path
                                    :name          "alpha-alias"
                                    :target-qn     "other.ns/alpha-impl"
                                    :visibility    :public
                                    :anchor-before "my.app.core/beta"})
          res   (patch-apply/execute-op! patch)]
      (is (not (r/err? res))
          "qn-shaped :anchor-before must resolve — same semantics as replace-form")
      (is (str/includes? (slurp path) "alpha-alias")
          "alias-def inserted on success"))))

;; =============================================================================
;; B5 — apply-patch! routing: verify-iso-and-behavior when :samples-by-qn given
;; =============================================================================

(deftest apply-patch-default-routes-to-verify-isomorphism
  (testing "no :samples-by-qn → routes to verify-isomorphism (back-compat)"
    (let [path   (temp-clj-file src-two-defns)
          called (atom nil)
          patch  (patch/carto-patch :patch/replace-form
                                    {:qn       "my.app.core/alpha"
                                     :file     path
                                     :new-body "(defn alpha [x] (inc x))"})]
      (with-redefs [queries/verify-isomorphism
                    (fn [_args] (reset! called :iso) (r/ok {:isomorphic? true}))
                    bi/verify-iso-and-behavior
                    (fn [_args] (reset! called :iso+beh) (r/ok {}))]
        (patch-apply/apply-patch! patch {:scope "test"})
        (is (= :iso @called)
            "default opts must keep the iso-only path; behavior-iso is opt-in")))))

(deftest apply-patch-routes-to-iso-and-behavior-when-samples-supplied
  (testing ":samples-by-qn → routes to verify-iso-and-behavior with pre-bindings"
    (let [path     (temp-clj-file src-two-defns)
          captured (atom nil)
          patch    (patch/carto-patch :patch/replace-form
                                      {:qn       "my.app.core/alpha"
                                       :file     path
                                       :new-body "(defn alpha [x] (inc x))"})
          samples  {"my.app.core/alpha" [[1] [2]]}]
      (with-redefs [bi/verify-iso-and-behavior
                    (fn [args] (reset! captured args) (r/ok {:isomorphic? true
                                                             :behavior-equivalent? true}))]
        (patch-apply/apply-patch! patch {:scope         "test"
                                          :samples-by-qn samples
                                          :epsilon       1e-9
                                          :skip-qns      ["my.app.core/skipme"]})
        (let [args @captured]
          (is (some? args) "verify-iso-and-behavior must be invoked")
          (is (= samples (:samples-by-qn args)))
          (is (= 1e-9 (:epsilon args)))
          (is (= ["my.app.core/skipme"] (:skip-qns args)))
          (is (contains? args :pre-bindings)
              "pre-bindings captured BEFORE op apply must be threaded in"))))))

;; CARTO-refactor-tx regression: collect-affected-files must snapshot the same
;; path execute-op! writes (explicit :file + real scope).

(deftest apply-patch-rolls-back-explicit-file-on-verify-failure
  (testing "verify fault restores a replace-form's explicit :file — no silent corruption"
    (let [path     (temp-clj-file src-two-defns)
          captured (atom nil)
          patch    (patch/carto-patch :patch/replace-form
                                      {:qn       "my.app.core/alpha"
                                       :file     path
                                       :new-body "(defn alpha [x] (* x 100))"})]
      (with-redefs [queries/verify-isomorphism
                    (fn [args]
                      (reset! captured args)
                      (r/err :iso/not-isomorphic {:reason :test-forced}))]
        (let [res (patch-apply/apply-patch! patch {:scope "test"})]
          (is (r/err? res) "forced verify fault must surface as an error")
          ;; (1) Corruption guard — the on-disk edit is actually reverted.
          (is (= src-two-defns (slurp path))
              "rollback must restore the file execute-op! wrote (its explicit :file was snapshotted)")
          (is (not (str/includes? (slurp path) "100"))
              "the replace-form new-body must NOT remain on disk after rollback")
          ;; (2) Stale-KG guard — verify saw the real changed file, not a nil-scope path.
          (is (some #{path} (:changed-files @captured))
              "verify must receive the explicit :file in :changed-files"))))))

(deftest apply-patch-budget-exhaustion-is-inconclusive-not-failed
  (testing "a budget-exhausted verify rolls back with a DISTINCT :verify-inconclusive reason (unverified != violated)"
    (let [path  (temp-clj-file src-two-defns)
          patch (patch/carto-patch :patch/replace-form
                                   {:qn       "my.app.core/alpha"
                                    :file     path
                                    :new-body "(defn alpha [x] (* x 100))"})]
      (with-redefs [queries/verify-isomorphism
                    (fn [_args]
                      (r/err :iso/budget-exhausted
                             {:isomorphic? :unknown :verify-inconclusive? true}))]
        (let [res (patch-apply/apply-patch! patch {:scope "test"})]
          (is (r/err? res) "still an error — never apply an unverified change")
          (is (= :verify-inconclusive (:error res))
              "budget exhaustion surfaces as :verify-inconclusive, not :verify-failed")
          (is (= src-two-defns (slurp path))
              "rolled back — the file is restored (no unverified change on disk)"))))))

;; =============================================================================
;; defmethod anchors — `ns/multi::dispatch` must address THAT defmethod
;;
;; Fixture line map (1-based), relied on by the insert-line assertions:
;;    1 (ns fx.core)
;;    3 (defmulti render ...)
;;    5 (defmethod render :audio ...)
;;  7-10 (defmethod render :ffmpeg ...)   <- multi-line, ends on 10
;;   12 (defmethod render [:a :b] ...)
;;   14 (defmethod render "str-key" ...)
;;   16 (defn tail ...)
;; =============================================================================

(def ^:private src-multimethod
  (str "(ns fx.core)\n"
       "\n"
       "(defmulti render (fn [s] (:kind s)))\n"
       "\n"
       "(defmethod render :audio [s] (:a s))\n"
       "\n"
       "(defmethod render :ffmpeg\n"
       "  [s]\n"
       "  (let [x (:x s)]\n"
       "    (str x \"!\")))\n"
       "\n"
       "(defmethod render [:a :b] [s] s)\n"
       "\n"
       "(defmethod render \"str-key\" [s] s)\n"
       "\n"
       "(defn tail [z] z)\n"))

(defn- preview-text
  "handle-insert-form in preview mode — the JSON payload, no disk write."
  [params]
  (:text (form-ops/handle-insert-form (assoc params :preview? true))))

(defn- insert-line-of
  [text]
  (some-> (re-find #"\"insert-line\":(\d+)" text) second parse-long))

(deftest anchor-name-keeps-the-dispatch-suffix
  (testing "the anchor projection shared by insert-form and :patch/insert-form"
    (is (= "render::ffmpeg" (patch-apply/anchor-name "fx.core/render::ffmpeg"))
        "a defmethod qn keeps its ::dispatch suffix")
    (is (= "render::ffmpeg" (patch-apply/anchor-name "render::ffmpeg"))
        "short-shaped dispatch anchors pass through")
    (is (= "render" (patch-apply/anchor-name "fx.core/render"))
        "a plain qn still projects to its short name")
    (is (= "my.app.core/ns" (patch-apply/anchor-name "my.app.core/ns"))
        "a `<ns>/ns` qn is passed through whole")
    (is (nil? (patch-apply/anchor-name nil)) "nil anchor means EOF")
    (is (nil? (patch-apply/anchor-name "   ")) "blank anchor means EOF")
    (is (= "fx.core/" (patch-apply/anchor-name "fx.core/"))
        "unparseable address syntax is NOT silently dropped to nil (which appends at EOF)")))

(deftest insert-form-after-a-defmethod-anchors-on-that-defmethod
  (testing ":after \"ns/multi::dispatch\" lands after the defmethod's LAST line"
    (let [path (temp-clj-file src-multimethod)
          text (preview-text {:file path :new-body "(defn added [q] q)"
                              :after "fx.core/render::ffmpeg"})]
      (is (= 11 (insert-line-of text))
          "inserts after line 10, the closing line of the :ffmpeg defmethod")
      (is (not= 4 (insert-line-of text))
          "and NOT after the defmulti on line 3 — the ::dispatch suffix was dropped"))))

(deftest insert-form-before-a-defmethod-anchors-on-that-defmethod
  (testing ":before \"ns/multi::dispatch\" lands ahead of the defmethod, not the defmulti"
    (let [path (temp-clj-file src-multimethod)
          text (preview-text {:file path :new-body "(defn added [q] q)"
                              :before "fx.core/render::ffmpeg"})]
      (is (= 7 (insert-line-of text))
          "inserts at the :ffmpeg defmethod's own start line")
      (is (not= 3 (insert-line-of text))
          "and NOT ahead of the defmulti"))))

(deftest insert-form-resolves-non-keyword-dispatch-values
  (testing "vector and string dispatch values address their own defmethod"
    (let [path (temp-clj-file src-multimethod)]
      (is (= 13 (insert-line-of (preview-text {:file path :new-body "(defn added [q] q)"
                                               :after "fx.core/render::[:a :b]"})))
          "a vector dispatch value resolves")
      (is (= 15 (insert-line-of (preview-text {:file path :new-body "(defn added [q] q)"
                                               :after "fx.core/render::str-key"})))
          "a string dispatch value resolves"))))

(deftest insert-form-unknown-anchor-is-an-error-not-a-neighbour
  (testing "an anchor that does not exist fails loudly instead of anchoring elsewhere"
    (let [path    (temp-clj-file src-multimethod)
          unknown (preview-text {:file path :new-body "(defn added [q] q)"
                                 :after "fx.core/render::nope"})
          no-form (preview-text {:file path :new-body "(defn added [q] q)"
                                 :after "fx.core/no-such-form"})]
      (is (str/includes? unknown "not found")
          "an unknown dispatch value errors — it must not fall back to the defmulti")
      (is (nil? (insert-line-of unknown))
          "and nothing is planned for insertion")
      (is (str/includes? no-form "not found")
          "an unknown form name errors")
      (is (= src-multimethod (slurp path))
          "no branch touched the file"))))

(deftest insert-form-patch-anchors-on-the-named-defmethod
  (testing ":patch/insert-form threads the ::dispatch suffix through to disk"
    (let [path  (temp-clj-file src-multimethod)
          patch (patch/carto-patch :patch/insert-form
                                   {:file  path
                                    :body  "(defn added [q] q)"
                                    :after "fx.core/render::ffmpeg"})
          res   (patch-apply/execute-op! patch)]
      (is (not (r/err? res)) "a defmethod anchor resolves on the patch path")
      (let [src       (slurp path)
            added-at  (str/index-of src "(defn added")
            ffmpeg-at (str/index-of src "(defmethod render :ffmpeg")
            vector-at (str/index-of src "(defmethod render [:a :b]")]
        (is (and added-at ffmpeg-at vector-at))
        (is (< ffmpeg-at added-at vector-at)
            "the form lands between the :ffmpeg defmethod and the next one")))))

(deftest insert-form-patch-unknown-dispatch-value-errors
  (testing ":patch/insert-form refuses an unknown dispatch value"
    (let [path  (temp-clj-file src-multimethod)
          patch (patch/carto-patch :patch/insert-form
                                   {:file  path
                                    :body  "(defn added [q] q)"
                                    :after "fx.core/render::nope"})
          res   (patch-apply/execute-op! patch)]
      (is (r/err? res) "unknown dispatch value is an error, not a defmulti insert")
      (is (= src-multimethod (slurp path)) "and nothing was written"))))
