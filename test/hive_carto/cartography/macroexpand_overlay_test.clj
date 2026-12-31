;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.macroexpand-overlay-test
  "Tests for the macroexpand-1 call-graph overlay (M1.1).

   Layers of coverage:
     1. Pure helpers — `caller-short-name`, `qualify-caller`,
        `safe-macroexpand-1`, `collect-callee-qns` exercised on
        synthetic forms with no IO.
     2. `form->edges` — driven by hand-rolled forms in this test ns
        (always loaded → ns-resolve / macroexpand-1 work) with a
        synthetic name->id map. Asserts the canonical edge map shape
        and the :macroexpanded / 0.85 provenance tags.
     3. `collect-macroexpand-edges` — empty-input safety + bad-entry
        rejection + smoke roundtrip via this very test file.

   No carto-store and no scan.clj coupling — the overlay is a pure
   function of (file-ns, name->id)."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.macroexpand-overlay :as mxo]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-shape.parse.forms :as shape-forms]))

;; =============================================================================
;; Pure helper: caller-short-name / qualify-caller
;; =============================================================================

(deftest caller-short-name-recognises-defs
  (testing "def, defn, defn-, defmacro yield the second-element name string"
    (is (= "foo"  (mxo/caller-short-name '(def foo 1))))
    (is (= "bar"  (mxo/caller-short-name '(defn bar [] 1))))
    (is (= "baz"  (mxo/caller-short-name '(defn- baz [] 1))))
    (is (= "qux"  (mxo/caller-short-name '(defmacro qux [] 1))))))

(deftest caller-short-name-rejects-non-defs
  (testing "non-def heads / non-symbol second slots → nil"
    (is (nil? (mxo/caller-short-name '(comment :hi))))
    (is (nil? (mxo/caller-short-name '(let [x 1] x))))
    (is (nil? (mxo/caller-short-name '())))
    (is (nil? (mxo/caller-short-name nil)))
    (is (nil? (mxo/caller-short-name '(defn))))))

(deftest qualify-caller-builds-ns-slash-name
  (is (= "my.ns/foo" (mxo/qualify-caller "my.ns" '(defn foo [] 1))))
  (is (nil? (mxo/qualify-caller "my.ns" '(comment :hi))))
  (is (nil? (mxo/qualify-caller "my.ns" '(let [x 1] x)))))

;; =============================================================================
;; Pure helper: safe-macroexpand-1
;; =============================================================================

(deftest safe-macroexpand-1-falls-back-on-throw
  (testing "non-form input simply round-trips (macroexpand-1 returns it)"
    (is (= 42 (mxo/safe-macroexpand-1 *ns* 42)))
    (is (= '[1 2 3] (mxo/safe-macroexpand-1 *ns* '[1 2 3])))))

(deftest safe-macroexpand-1-tolerates-nil-ns
  (testing "nil ns-obj falls back to *ns* and returns the (un)expanded form"
    (is (some? (mxo/safe-macroexpand-1 nil '(when true 1))))))

;; =============================================================================
;; Pure helper: collect-callee-qns
;; =============================================================================

(deftest collect-callee-qns-empty
  (testing "no symbols → empty sets"
    (is (= {:unquoted #{} :quoted #{}} (mxo/collect-callee-qns *ns* {} 42)))
    (is (= {:unquoted #{} :quoted #{}} (mxo/collect-callee-qns *ns* {} '[1 2 3])))))

(deftest collect-callee-qns-nil-ns
  (testing "nil ns-obj → empty sets (cannot resolve symbols)"
    (is (= {:unquoted #{} :quoted #{}}
           (mxo/collect-callee-qns nil
                                   {"clojure.core/inc" :id-inc}
                                   '(inc 1))))))

(deftest collect-callee-qns-resolves-and-filters-by-name->id
  (let [ns-obj (find-ns 'hive-carto.cartography.macroexpand-overlay-test)
        n2id  {"clojure.core/inc" :id-inc
               "clojure.core/+"   :id-plus
               "clojure.core/dec" :id-dec}]
    (testing "symbols resolving INTO name->id are kept, as :unquoted"
      (is (= #{"clojure.core/inc" "clojure.core/+"}
             (:unquoted (mxo/collect-callee-qns ns-obj n2id '(+ (inc 1) 2))))))
    (testing "symbols resolving OUTSIDE name->id are dropped"
      (is (= #{"clojure.core/inc"}
             (:unquoted (mxo/collect-callee-qns ns-obj n2id '(println (inc 1)))))))))

(deftest collect-callee-qns-tracks-quote-context
  (let [ns-obj (find-ns 'hive-carto.cartography.macroexpand-overlay-test)
        n2id  {"clojure.core/inc" :id-inc
               "clojure.core/+"   :id-plus}]
    (testing "a symbol seen ONLY inside quote is :quoted, never :unquoted"
      (is (= {:unquoted #{} :quoted #{"clojure.core/inc"}}
             (mxo/collect-callee-qns ns-obj n2id '(requiring-resolve (quote inc))))))
    (testing "a symbol seen only outside quote is :unquoted, never :quoted"
      (is (= {:unquoted #{"clojure.core/inc"} :quoted #{}}
             (mxo/collect-callee-qns ns-obj n2id '(inc 1)))))
    (testing "a symbol seen BOTH quoted and unquoted lands in both sets"
      (is (= {:unquoted #{"clojure.core/inc"} :quoted #{"clojure.core/inc"}}
             (mxo/collect-callee-qns ns-obj n2id '(do (inc 1) (quote inc))))))
    (testing "a quoted LIST is not walked for further nested calls — its\n              own elements are quoted data, not calls"
      (is (= {:unquoted #{} :quoted #{"clojure.core/inc" "clojure.core/+"}}
             (mxo/collect-callee-qns ns-obj n2id '(quote (+ (inc 1) 2))))))
    (testing "nil ns-obj yields empty sets, not a throw"
      (is (= {:unquoted #{} :quoted #{}}
             (mxo/collect-callee-qns nil n2id '(quote inc)))))))

;; =============================================================================
;; form->edges
;; =============================================================================

(def ^:private test-ns
  (find-ns 'hive-carto.cartography.macroexpand-overlay-test))

(def ^:private test-ns-name
  (str (ns-name test-ns)))

(deftest form->edges-empty-when-caller-not-indexed
  (testing "caller qn not in name->id → no edges"
    (let [n2id  {"clojure.core/inc" :id-inc}
          out   (mxo/form->edges test-ns n2id
                                 '(defn unindexed [x] (inc x)))]
      (is (= [] out)))))

(deftest form->edges-emits-when-caller-and-callee-resolve
  (let [caller-qn (str test-ns-name "/sample")
        n2id      {caller-qn         :id-sample
                   "clojure.core/+"  :id-plus
                   "clojure.core/inc" :id-inc}
        out       (mxo/form->edges test-ns n2id
                                   '(defn sample [x]
                                      (-> x inc (+ 2))))]
    (testing "every emitted edge carries the canonical provenance tags"
      (is (every? (fn [e]
                    (and (= :id-sample (:from e))
                         (= :depends-on (:relation e))
                         (= :macroexpanded (:source-type e))
                         (== 0.85 (:confidence e))))
                  out)))
    (testing "edges target the resolvable callees in scope"
      (is (= #{:id-plus :id-inc}
             (into #{} (map :to) out))))))

(deftest form->edges-quoted-only-symbol-yields-quoted-symbol-edge
  (let [caller-qn (str test-ns-name "/sample")
        n2id      {caller-qn          :id-sample
                   "clojure.core/inc" :id-inc}
        out       (mxo/form->edges test-ns n2id
                                   '(defn sample [x]
                                      (requiring-resolve (quote inc))))]
    (testing "a symbol occurring only under quote is a late-bound reference,
              not a call — it is tagged :quoted-symbol at confidence 0.6, and
              no :macroexpanded edge is emitted for it"
      (is (= [{:from :id-sample :to :id-inc :relation :depends-on
               :source-type :quoted-symbol :confidence 0.6}]
             out)))))

(deftest form->edges-unquoted-symbol-still-yields-macroexpanded-edge
  (let [caller-qn (str test-ns-name "/sample")
        n2id      {caller-qn          :id-sample
                   "clojure.core/inc" :id-inc}
        out       (mxo/form->edges test-ns n2id
                                   '(defn sample [x] (inc x)))]
    (testing "a plain unquoted call is unaffected by the quote-awareness fix"
      (is (= [{:from :id-sample :to :id-inc :relation :depends-on
               :source-type :macroexpanded :confidence 0.85}]
             out)))))

(deftest form->edges-both-quoted-and-unquoted-yields-macroexpanded
  (let [caller-qn (str test-ns-name "/sample")
        n2id      {caller-qn          :id-sample
                   "clojure.core/inc" :id-inc}
        out       (mxo/form->edges test-ns n2id
                                   '(defn sample [x]
                                      (inc x)
                                      (quote inc)))]
    (testing "a symbol seen both quoted and unquoted yields the stronger
              :macroexpanded tier — the real call wins, no :quoted-symbol
              edge duplicates it"
      (is (= [{:from :id-sample :to :id-inc :relation :depends-on
               :source-type :macroexpanded :confidence 0.85}]
             out)))))

(deftest form->edges-skips-self-loops
  (testing "callee resolving to caller-id is dropped"
    (let [self-qn (str test-ns-name "/recur-fn")
          n2id    {self-qn :id-self
                   "clojure.core/+" :id-plus}
          ;; Recursive call through clojure.core/+ + self. The macroexpand
          ;; pass would otherwise emit a self loop.
          form    `(defn ~'recur-fn [x#]
                     (if (zero? x#)
                       0
                       (~(symbol self-qn) (dec x#))))
          out     (mxo/form->edges test-ns n2id form)]
      (is (every? #(not= (:from %) (:to %)) out)))))

;; =============================================================================
;; collect-macroexpand-edges
;; =============================================================================

(deftest collect-macroexpand-edges-nil-inputs
  (is (nil? (mxo/collect-macroexpand-edges nil {})))
  (is (nil? (mxo/collect-macroexpand-edges {} {})))
  (is (nil? (mxo/collect-macroexpand-edges {} nil))))

(deftest collect-macroexpand-edges-bad-entry-throws
  (testing "non-string file path or ns triggers ex-info"
    (is (thrown? clojure.lang.ExceptionInfo
                 (mxo/collect-macroexpand-edges {nil "ns"} {"x" 1})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (mxo/collect-macroexpand-edges {"file" ""} {"x" 1})))))

(deftest collect-macroexpand-edges-skips-unloaded-ns
  (testing "ns that is not loaded in this JVM yields empty edges (no throw)"
    (let [bogus  {"/nonexistent/xyz.clj" "this.ns.does.not.exist.xyz"}
          n2id   {"clojure.core/inc" :id-inc}
          edges  (mxo/collect-macroexpand-edges bogus n2id)]
      (is (= [] edges)))))

;; =============================================================================
;; source-addresses — defmethod addressing from raw source text
;; =============================================================================

(def ^:private dispatch-source
  "Two defmethods — one dispatching on an auto-resolved keyword, one on a plain
   keyword — under a multifn that is itself indexed."
  (str "(defmulti render (fn [x] (clojure.core/str x)))\n"
       "(defmethod render ::digest/create [x] (clojure.core/inc x))\n"
       "(defmethod render :card [x] (clojure.core/dec x))\n"
       "(defn plain [x] (clojure.core/inc x))\n"))

(deftest source-addresses-keys-a-defmethod-by-its-raw-dispatch-text
  (let [addrs (mxo/source-addresses "my.ns" dispatch-source)]
    (is (= {1 "my.ns/render"
            2 "my.ns/render::digest/create"
            3 "my.ns/render::card"
            4 "my.ns/plain"}
           addrs))
    (testing "the auto-resolved keyword keeps its SOURCE text — tools.reader
              would have expanded it to the aliased namespace"
      (is (= "my.ns/render::digest/create" (get addrs 2))))
    (testing "no source, no addresses"
      (is (= {} (mxo/source-addresses "my.ns" "")))
      (is (= {} (mxo/source-addresses "my.ns" nil))))))

(deftest source-addresses-cannot-drift-from-the-index
  (testing "every address is the one scan.digest would synthesise"
    (let [outline (shape-forms/file-outline dispatch-source)
          addrs   (mxo/source-addresses "my.ns" dispatch-source)]
      (is (= (into {} (map (juxt :line #(digest/form->qn "my.ns" %)))
                   (:forms outline))
             addrs)))))

(deftest form->edges-falls-back-when-the-form-carries-no-address
  (let [n2id {(str test-ns-name "/sample") :id-sample
              "clojure.core/inc"           :id-inc}
        form '(defn sample [x] (inc x))]
    (testing "an empty or non-matching address map leaves qualify-caller in charge"
      (is (seq (mxo/form->edges test-ns n2id form {})))
      (is (seq (mxo/form->edges test-ns n2id form {99 "other.ns/thing"})))
      (is (= (mxo/form->edges test-ns n2id form)
             (mxo/form->edges test-ns n2id form nil))))))

;; =============================================================================
;; collect-file-edges — reading under the file's own ns
;; =============================================================================

(deftest collect-file-edges-reads-past-an-auto-resolved-keyword
  (let [f     (doto (java.io.File/createTempFile "mxo-dispatch-" ".clj")
                .deleteOnExit)
        _     (spit f dispatch-source)
        addrs (mxo/source-addresses test-ns-name dispatch-source)
        n2id  (into {"clojure.core/inc" :id-inc
                     "clojure.core/dec" :id-dec
                     "clojure.core/str" :id-str}
                    (map (fn [[_ qn]] [qn qn]))
                    addrs)
        edges (mxo/collect-file-edges (.getAbsolutePath f) test-ns-name n2id)
        by-from (group-by :from edges)
        to-set  #(into #{} (map :to) (get by-from %))]
    (testing "::digest/create does not halt the reader — later forms still emit"
      (is (= #{:id-inc} (to-set (str test-ns-name "/plain")))))
    (testing "each defmethod owns its edges, addressed by its dispatch value"
      (is (= #{:id-inc} (to-set (str test-ns-name "/render::digest/create"))))
      (is (= #{:id-dec} (to-set (str test-ns-name "/render::card")))))
    (testing "and none of them collapse onto the indexed multifn"
      (is (= #{:id-str} (to-set (str test-ns-name "/render")))))))
