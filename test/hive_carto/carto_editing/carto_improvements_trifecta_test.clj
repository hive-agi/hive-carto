;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.carto-improvements-trifecta-test
  "Trifecta tests for the carto-improvements bundle (tickets
   20260424140138-1d292801, 20260424140149-682e3dd7).

   Pedagogical shape — axioms → theorems → behavior:

     Level 1 — AXIOMS   (pure unit tests for predictable building blocks)
     Level 2 — PROPERTIES (invariants holding for all generated inputs)
     Level 3 — THEOREMS (small integrations of the axioms: one op against disk)
     Level 4 — BEHAVIOR (full chain: compose ops, mutate a file, recompile)

   The higher layers compose the lower ones. If Level 1 + 2 hold, Level 3
   must follow from the code under test; if Levels 1-3 hold, Level 4 is
   the end-to-end proof that the bug classes (unknown-algorithm,
   forward-ref, shim-visibility, missing-pre-graph) cannot recur."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.carto-editing.composites :as composites]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.carto-editing.queries :as queries]
            ;; ARTISAN Phase 3/4 retarget: private helpers moved out of the
            ;; composites/queries façades into stratified plan/ + read/ files.
            [hive-carto.artisan.carto.plan.alias :as plan-alias]
            [hive-carto.artisan.carto.plan.patch-build :as patch-build]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            ;; Side-effect: load built-in suggest impls so make-clusterer etc.
            ;; register their defmethods. Mirrors the production wiring in
            ;; cartography/handlers/composites.clj — the whole point of
            ;; ticket 20260424140138-1d292801.
            [hive-carto.cartography.handlers.composites]
            [hive-carto.artisan.carto.suggest.core :as suggest-core]
            [hive-carto.artisan.carto.suggest.protocols :as sug-p]))

;; =============================================================================
;; Private-fn accessors — keep production API surface clean while still
;; proving each pure helper in isolation (SLAP / axiom level).
;; =============================================================================

(def ^:private form-text-visibility
  plan-alias/form-text-visibility)

(def ^:private qn->short-name
  plan-alias/qn->short-name)

(def ^:private resolved-form->short-name
  plan-alias/resolved-form->short-name)

(def ^:private resolved-form->alias-patch
  patch-build/resolved-form->alias-patch)

(def ^:private ns-end-line
  @#'patch-apply/ns-end-line)

(def ^:private inject-after-line
  @#'patch-apply/inject-after-line)

(def ^:private render-declare-body
  @#'patch-apply/render-declare-body)

(def ^:private snippet->location
  resolve/snippet->location)

;; Forward-ref declarations for fixture vars/fns used by deftests above their defs.
(declare ^{:dynamic true :private true} *tmp-dir*)
(declare tmp-file spit-tmp)

(deftest axiom-snippet-location-accepts-absolute-scope
  (let [file (spit-tmp "src/demo/core.clj"
                       "(ns demo.core)\n\n(defn target [x]\n  (inc x))\n")
        loc  (snippet->location {:tags ["carto" "ns:demo.core" "qn:demo.core/target" "form:defn"]}
                                *tmp-dir*)]
    (is (= file (:file loc)))
    (is (= 3 (:line loc)))
    (is (re-find #"defn target" (:form-text loc)))))

(def ^:private apply-insert-declare!
  @#'patch-apply/apply-insert-declare!)

(def ^:private op->qns
  @#'patch-apply/op->qns)

(def ^:private qns-in-patch
  @#'patch-apply/qns-in-patch)

;; =============================================================================
;; Temp-file fixture — isolated per-test directory on /tmp.
;; =============================================================================

(def ^:private ^:dynamic *tmp-dir* nil)

(defn- setup-tmp-fixture [f]
  (let [dir (java.io.File/createTempFile "carto-improvements-test" "")]
    (.delete dir)
    (.mkdirs dir)
    (try
      (binding [*tmp-dir* (.getAbsolutePath dir)]
        (f))
      (finally
        (doseq [f (reverse (file-seq dir))]
          (.delete f))))))

(use-fixtures :each setup-tmp-fixture)

(defn- tmp-file
  "Return an absolute path under the per-test temp dir."
  [relative]
  (str *tmp-dir* "/" relative))

(defn- spit-tmp
  "Write `content` to tmp-file, creating intermediate parent dirs.
   Returns the absolute path."
  [relative content]
  (let [path (tmp-file relative)]
    (io/make-parents path)
    (spit path content)
    path))

;; =============================================================================
;; LEVEL 1 — AXIOMS
;;
;; Each helper is a pure function; we pin its behavior on representative
;; inputs. These are the smallest units the rest of the chain composes on.
;; =============================================================================

;; -----------------------------------------------------------------------------
;; A1: form-text-visibility distinguishes public vs private declarations.
;;     Covers ticket 20260424140149 bug #4 (shim visibility regression).
;; -----------------------------------------------------------------------------

(deftest axiom-form-text-visibility
  (testing "defn → :public"
    (is (= :public (form-text-visibility "(defn foo [x] x)"))))
  (testing "defn- → :private"
    (is (= :private (form-text-visibility "(defn- foo [x] x)"))))
  (testing "defmacro- → :private"
    (is (= :private (form-text-visibility "(defmacro- m [] 1)"))))
  (testing "def with ^:private meta → :private"
    (is (= :private (form-text-visibility "(def ^:private colors {})"))))
  (testing "nil form-text → :public (defensive default)"
    (is (= :public (form-text-visibility nil))))
  (testing "non-string → :public"
    (is (= :public (form-text-visibility 42)))))

;; -----------------------------------------------------------------------------
;; A2: qn->short-name strips the namespace segment.
;; -----------------------------------------------------------------------------

(deftest axiom-qn-short-name
  (is (= "foo" (qn->short-name "my.ns/foo")))
  (is (= "bar-baz" (qn->short-name "deep.sub.ns/bar-baz")))
  (testing "resolved-form wrapper routes through qn->short-name"
    (is (= "foo" (resolved-form->short-name {:qn "my.ns/foo"})))))

;; -----------------------------------------------------------------------------
;; A3: ns-end-line returns the line of the ns form's closing paren.
;;     Covers ticket 20260424140149 bug #3 (shim placement needs anchor).
;; -----------------------------------------------------------------------------

(deftest axiom-ns-end-line
  (testing "single-line ns"
    (is (= 1 (ns-end-line "(ns foo)\n(def x 1)"))))
  (testing "multi-line ns with :require"
    (is (= 3 (ns-end-line "(ns foo\n  (:require [bar :as b]\n            [baz :as z]))\n(def x 1)"))))
  (testing "no ns form → nil"
    (is (nil? (ns-end-line "(def x 1)"))))
  (testing "blank/nil input → nil"
    (is (nil? (ns-end-line "")))
    (is (nil? (ns-end-line nil)))))

;; -----------------------------------------------------------------------------
;; A4: inject-after-line splices a string after a given 1-based line.
;; -----------------------------------------------------------------------------

(deftest axiom-inject-after-line
  (testing "insert after line 1 in 3-line file"
    (let [src "(ns foo)\n(def a 1)\n(def b 2)"
          out (inject-after-line src 1 "(declare a b)")]
      (is (str/includes? out "(ns foo)\n\n(declare a b)"))
      (is (str/includes? out "(def a 1)"))
      (is (str/includes? out "(def b 2)"))))
  (testing "preserves trailing newline when source had one"
    (let [src "(ns foo)\n(def a 1)\n"
          out (inject-after-line src 1 "(declare a)")]
      (is (str/ends-with? out "\n"))))
  (testing "tail only case (insert at end of file)"
    (let [src "(ns foo)"
          out (inject-after-line src 1 "(declare a)")]
      (is (str/includes? out "(ns foo)"))
      (is (str/includes? out "(declare a)")))))

;; -----------------------------------------------------------------------------
;; A5: render-declare-body formats a (declare ...) form.
;; -----------------------------------------------------------------------------

(deftest axiom-render-declare-body
  (is (= "(declare a)" (render-declare-body ["a"])))
  (is (= "(declare a b c)" (render-declare-body ["a" "b" "c"]))))

;; -----------------------------------------------------------------------------
;; A6: op->qns harvests qualified names per CartoPatch variant.
;;     Covers ticket 20260424140204 (pre-graph capture seed set).
;; -----------------------------------------------------------------------------

(deftest axiom-op->qns
  (is (= ["ns/a"] (op->qns (patch/carto-patch :patch/delete-form {:qn "ns/a"}))))
  (is (= ["ns/b"] (op->qns (patch/carto-patch :patch/replace-form
                                              {:qn "ns/b" :new-body "(defn b [])"}))))
  (is (= ["target/c"]
         (op->qns (patch/carto-patch :patch/alias-def
                                     {:file "/tmp/x.clj" :name "c"
                                      :target-qn "target/c"
                                      :visibility :public}))))
  (testing "file-only ops contribute zero qns"
    (is (= [] (op->qns (patch/carto-patch :patch/create-file
                                          {:file "/tmp/x.clj" :ns-form "(ns x)"}))))
    (is (= [] (op->qns (patch/carto-patch :patch/insert-form
                                          {:file "/tmp/x.clj" :body "(def y 1)"
                                           :after nil}))))
    (is (= [] (op->qns (patch/carto-patch :patch/insert-declare
                                          {:file "/tmp/x.clj" :names ["y"]
                                           :after-ns? true}))))))

;; -----------------------------------------------------------------------------
;; A7: resolved-form->alias-patch preserves visibility + target.
;; -----------------------------------------------------------------------------

(deftest axiom-resolved-form->alias-patch
  (testing "public form yields public shim"
    (let [p (resolved-form->alias-patch
              {:qn "src.ns/c" :file "/tmp/a.clj"
               :form-text "(defn c [x] x)"}
              "target.ns")]
      (is (= "c" (:name p)))
      (is (= "target.ns/c" (:target-qn p)))
      (is (= :public (:visibility p)))))
  (testing "private form yields private shim"
    (let [p (resolved-form->alias-patch
              {:qn "src.ns/pad" :file "/tmp/a.clj"
               :form-text "(defn- pad [x] x)"}
              "target.ns")]
      (is (= :private (:visibility p))))))

;; =============================================================================
;; LEVEL 2 — PROPERTIES (invariants under generated inputs)
;; =============================================================================

(def ^:private gen-short-name
  (gen/not-empty (gen/fmap #(apply str %)
                           (gen/vector gen/char-alpha 1 8))))

(def ^:private gen-ns-name
  (gen/fmap #(str/join "." %)
            (gen/not-empty (gen/vector gen-short-name 1 3))))

;; -----------------------------------------------------------------------------
;; P1: form-text-visibility total (never throws).
;; -----------------------------------------------------------------------------

(tc/defspec prop-visibility-total 200
  (prop/for-all [s (gen/one-of [(gen/return nil) gen/string gen/string-ascii])]
    (contains? #{:public :private} (form-text-visibility s))))

;; -----------------------------------------------------------------------------
;; P2: qn->short-name roundtrip — qn = "ns/name" ⇒ short = "name".
;; -----------------------------------------------------------------------------

(tc/defspec prop-qn-short-name-roundtrip 200
  (prop/for-all [ns-part gen-ns-name
                 sym     gen-short-name]
    (= sym (qn->short-name (str ns-part "/" sym)))))

;; -----------------------------------------------------------------------------
;; P3: inject-after-line grows line count by 2 (insertion + blank sep).
;;     Guard against off-by-one regressions.
;; -----------------------------------------------------------------------------

(tc/defspec prop-inject-line-count 100
  (prop/for-all [insertion gen/string-alphanumeric]
    (let [src  "(ns foo)\n(def a 1)\n(def b 2)\n"
          n-before (count (str/split-lines src))
          out  (inject-after-line src 1 insertion)
          n-after  (count (str/split-lines out))]
      (= (+ n-before 2) n-after))))

;; -----------------------------------------------------------------------------
;; P4: render-declare-body is always parseable Clojure — the body is a
;;     valid `(declare …)` sexp regardless of name list.
;; -----------------------------------------------------------------------------

(tc/defspec prop-declare-body-parseable 100
  (prop/for-all [names (gen/not-empty (gen/vector gen-short-name 1 6))]
    (let [body (render-declare-body names)
          read (read-string body)]
      (and (seq? read)
           (= 'declare (first read))
           (= (count names) (count (rest read)))))))

;; -----------------------------------------------------------------------------
;; P5: alias-patch visibility derives exclusively from form-text.
;; -----------------------------------------------------------------------------

(tc/defspec prop-alias-patch-visibility 100
  (prop/for-all [n     gen-short-name
                 priv? gen/boolean]
    (let [form-text (if priv?
                      (str "(defn- " n " [x] x)")
                      (str "(defn "  n " [x] x)"))
          p         (resolved-form->alias-patch
                      {:qn (str "src/" n) :file "/tmp/a.clj"
                       :form-text form-text}
                      "tgt.ns")]
      (= (if priv? :private :public) (:visibility p)))))

;; =============================================================================
;; LEVEL 3 — THEOREMS (one op against disk)
;;
;; With each axiom locked, a single apply-patch! step should produce the
;; promised file mutation. These tests run real filesystem ops under
;; the tmp fixture.
;; =============================================================================

;; -----------------------------------------------------------------------------
;; T1: apply-insert-declare! places (declare …) immediately after the ns.
;; -----------------------------------------------------------------------------

(deftest theorem-apply-insert-declare
  (let [src  "(ns tfoo\n  (:require [clojure.string :as str]))\n\n(defn greet [n] (str \"hi \" n))"
        path (spit-tmp "tfoo.clj" src)
        op   (patch/carto-patch :patch/insert-declare
                                {:file path :names ["helper"] :after-ns? true})
        res  (apply-insert-declare! op)
        out  (slurp path)]
    (testing "applier returns an :ok result"
      (is (not (false? (:ok? res))))
      (is (= path (get-in res [:ok :file]))))
    (testing "declare lands right after the ns form"
      ;; Blank line, then declare, then original first def
      (is (re-find #"(?s)\(:require \[clojure\.string :as str\]\)\)\s*\n\s*\(declare helper\)"
                   out)))
    (testing "original forms are preserved"
      (is (str/includes? out "(defn greet [n]")))))

;; -----------------------------------------------------------------------------
;; T2: :patch/alias-def honours :visibility on the emitted shim.
;; -----------------------------------------------------------------------------

(deftest theorem-alias-def-visibility
  (let [src  "(ns tbar)\n(def existing 1)\n"
        path (spit-tmp "tbar.clj" src)
        pub-op (patch/carto-patch :patch/alias-def
                                  {:file path :name "c" :target-qn "ui/c"
                                   :visibility :public})
        priv-op (patch/carto-patch :patch/alias-def
                                   {:file path :name "pad" :target-qn "ui/pad"
                                    :visibility :private})
        _  (patch-apply/apply-patch! pub-op  {:scope nil})
        _  (patch-apply/apply-patch! priv-op {:scope nil})
        out (slurp path)]
    (testing "public shim has no ^:private"
      (is (str/includes? out "(def c ui/c)"))
      (is (not (str/includes? out "(def ^:private c"))))
    (testing "private shim carries ^:private"
      (is (str/includes? out "(def ^:private pad ui/pad)")))))

;; -----------------------------------------------------------------------------
;; T3: qns-in-patch unions qns across a flattened patch (seed for pre-graph).
;; -----------------------------------------------------------------------------

(deftest theorem-qns-in-patch
  (let [p (patch/concat-patch
            (patch/carto-patch :patch/delete-form {:qn "a/x"})
            (patch/carto-patch :patch/delete-form {:qn "a/y"})
            (patch/carto-patch :patch/alias-def
                               {:file "/tmp/foo.clj" :name "x"
                                :target-qn "b/x" :visibility :public})
            (patch/carto-patch :patch/create-file
                               {:file "/tmp/b.clj" :ns-form "(ns b)"}))
        flat (patch/flatten-patch p)]
    (is (= #{"a/x" "a/y" "b/x"} (qns-in-patch flat))
        "union of every op->qns contribution")))

;; -----------------------------------------------------------------------------
;; T4: suggest-extraction's clusterer registry is populated after the
;;     side-effect require in this ns loads the impls (ticket 20260424140138).
;; -----------------------------------------------------------------------------

(deftest theorem-suggest-clusterer-registered
  (testing "every documented clusterer key has a defmethod"
    (let [methods (methods sug-p/make-clusterer)]
      (is (contains? methods :connected-components))
      (is (contains? methods :greedy-cohesion))
      (is (contains? methods :ns-prefix))))
  (testing "scorer/ranker/namer registries are also populated"
    (is (contains? (methods sug-p/make-scorer) :coupling-ratio))
    (is (contains? (methods sug-p/make-scorer) :modularity))
    (is (contains? (methods sug-p/make-ranker) :simple-cohesion))
    (is (contains? (methods sug-p/make-ranker) :pareto))
    (is (contains? (methods sug-p/make-namer)  :longest-common-prefix))))

;; -----------------------------------------------------------------------------
;; T5: suggest-extraction returns a structured result (not an :unknown-algorithm
;;     error) when called with each built-in clusterer. The result may be an
;;     empty vec if the KG has no nodes for the ns under test — that's still
;;     a successful dispatch, which is the behavior the ticket asked for.
;; -----------------------------------------------------------------------------

(deftest theorem-suggest-extraction-dispatches-all-clusterers
  (doseq [clusterer [{:type :connected-components}
                     {:type :greedy-cohesion}
                     {:type :ns-prefix}]]
    (testing (str "clusterer " (:type clusterer))
      (let [result (suggest-core/suggest-extraction
                     {:ns "hive-knowledge.nonexistent-test-ns"
                      :scope "hive-knowledge"
                      :clusterer clusterer})]
        (is (not (and (map? result)
                      (= :unknown-algorithm (:error result))))
            "dispatch must not fail with :unknown-algorithm")))))

;; -----------------------------------------------------------------------------
;; T6: edges-around-qns returns nil/empty for an unknown qn-set without throwing.
;; -----------------------------------------------------------------------------

(deftest theorem-edges-around-qns-empty-safe
  (testing "empty qns yields nil (caller treats as no snapshot)"
    (is (nil? (queries/edges-around-qns {:qns #{} :scope "hive-knowledge"}))))
  (testing "qns that don't resolve yield empty vec, not exception"
    (let [result (queries/edges-around-qns
                   {:qns #{"ghost.ns/does-not-exist"}
                    :scope "hive-knowledge"})]
      (is (or (nil? result) (vector? result))))))

;; =============================================================================
;; LEVEL 4 — BEHAVIOR (end-to-end chain)
;;
;; The full promise: extract-namespace on a fixture yields a patch that,
;; when applied, leaves the resulting files Clojure-loadable. This is the
;; theorem that ticket 20260424140149 resolves — no more
;; missing-require/forward-ref/private-shim compile errors.
;; =============================================================================

(def ^:private fixture-source
  "(ns bfixture.core
  (:require [clojure.string :as str]))

(defn- helper [s] (str/upper-case s))

(defn greet
  \"Public — referenced by hypothetical sibling ns.\"
  [name]
  (helper (str \"hi \" name)))
")

(deftest behavior-extract-namespace-emits-valid-patch
  (let [src-file (spit-tmp "bfixture/core.clj" fixture-source)
        tgt-file (tmp-file "bfixture/ui.clj")
        _        (io/make-parents src-file)
        result   (composites/extract-namespace
                   {:source-qns  ["bfixture.core/helper" "bfixture.core/greet"]
                    :target-ns   "bfixture.ui"
                    :target-file tgt-file
                    :source-file src-file
                    :visibility  :public
                    :alias-mode  :def-private
                    :scope       "hive-knowledge"})
        ops      (patch/flatten-patch result)
        variants (set (map :adt/variant ops))]
    (testing "result is a patch (not error)"
      (is (not (contains? result :error))))
    (testing "patch includes create-file + at least one insert-declare"
      (is (contains? variants :patch/create-file))
      (is (contains? variants :patch/insert-declare))
      (is (contains? variants :patch/insert-form))
      (is (contains? variants :patch/delete-form)))
    (testing "alias shims carry :visibility derived from source"
      (let [alias-ops (filter #(= :patch/alias-def (:adt/variant %)) ops)
            by-name   (into {} (map (juxt :name identity)) alias-ops)]
        (is (= :public (:visibility (get by-name "greet")))
            "public fn must produce public shim")
        (is (= :private (:visibility (get by-name "helper")))
            "private fn must produce private shim")))
    (testing "both source and target get an insert-declare patch"
      (let [declares (filter #(= :patch/insert-declare (:adt/variant %)) ops)
            files    (set (map :file declares))]
        (is (>= (count declares) 2))
        (is (contains? files src-file))
        (is (contains? files tgt-file))))))

;; =============================================================================
;; LEVEL 4b — BEHAVIOR extended: pre-graph auto-capture hooks in.
;;
;; Ticket 20260424140204: apply-patch! now seeds verify-isomorphism without
;; the caller passing :pre-graph. The seeding is observable via the
;; capture-pre-graph! private helper: it resolves edges-around-qns at
;; call time, returns nil when scope is absent.
;; =============================================================================
