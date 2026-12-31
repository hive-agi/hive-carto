;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.propagation-trifecta-test
  "Schema-derived facets for the propagation sub-namespaces, driven by the
   contracts each registers. Pure fns get trifectas. Boundary fns are
   exercised through their injected ports (plain stub fns, no with-redefs)
   and pinned by goldens. Also holds the hive-carto-02 coverage gate over
   apply/propagation, the facade and apply/interceptors.clj (batch-01
   leftovers)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-test.golden :as golden]
            [hive-carto.artisan.carto.apply.propagation :as prop]
            [hive-carto.artisan.carto.apply.propagation.build-constraint :as bc]
            [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.artisan.carto.apply.propagation.dispatch :as dispatch]
            [hive-carto.artisan.carto.apply.propagation.edges :as edges]
            [hive-carto.artisan.carto.apply.propagation.foreign :as foreign]
            [hive-carto.artisan.carto.apply.propagation.impact :as impact]
            [hive-carto.artisan.carto.apply.propagation.index-file :as index-file]
            [hive-carto.artisan.carto.apply.propagation.lsp-cache :as lsp-cache]
            [hive-carto.artisan.carto.apply.propagation.reconcile :as reconcile]
            [hive-carto.artisan.carto.apply.propagation.reindex :as reindex]
            [hive-carto.artisan.carto.apply.propagation.snippets :as snippets]
            [hive-carto.artisan.carto.apply.propagation.source-roots :as source-roots]
            [hive-carto.artisan.carto.apply.propagation.store :as store]
            [hive-carto.cartography.lang.ports]
            [hive-carto.test-support.contract-io :as cio]))

;; --- common (pure) ----------------------------------------------------------

;; THEOREM: a qualified name splits into exactly [ns name]; anything else nil.
(hst/deftrifecta-from-schema parse-qualified-name-is-a-two-split
  common/parse-qualified-name
  {:in  [:maybe [:enum "a.b/f" "a/b/c" "bare" "" "x/y"]]
   :out (cio/out #'common/parse-qualified-name)
   :rel (fn [q out]
          (case q
            "a.b/f" (= ["a.b" "f"] out)
            "x/y"   (= ["x" "y"] out)
            (nil? out)))
   :golden-path "test/golden/artisan/carto/apply/propagation/parse-qualified-name.edn"
   :num-tests 100})

;; THEOREM: the namespace is derived after the first /src/ or /test/ root,
;; with the dialect extension stripped and _ turned to -.
(hst/deftrifecta-from-schema derive-ns-from-file-path-roots
  common/derive-ns-from-file-path
  {:in  [:enum "/p/src/a_b/c.clj" "/p/test/x/y_test.cljc" "/p/src/m.cljs" "/p/lib/z.clj" "/p/src/a/b.edn"]
   :out (cio/out #'common/derive-ns-from-file-path)
   :rel (fn [path out]
          (= out (get {"/p/src/a_b/c.clj"      "a-b.c"
                       ;; BUG (recorded on the card, not fixed): a /test/ root is cut
                       ;; one char short (+ idx 5 for a 6-char marker), so the
                       ;; derived ns starts with a dot. Pinned at current behaviour.
                       "/p/test/x/y_test.cljc" ".x.y-test"
                       "/p/src/m.cljs"         "m"
                       "/p/src/a/b.edn"        "a.b.edn"}
                      path)))
   :golden-path "test/golden/artisan/carto/apply/propagation/derive-ns.edn"
   :num-tests 100})

(def ^:private Edge
  [:map [:caller-ns [:enum "a" "b"]] [:caller-fn [:enum "f" "g"]]
   [:callee-ns [:enum "a" "c"]] [:callee-fn [:enum "h" "f"]]
   [:file [:enum "file:///p/src/a.clj" "/p/src/b.clj"]] [:row [:int {:min 1 :max 9}]]])

;; THEOREM: callers are exactly the edges whose callee matches, projected
;; with the file:// prefix stripped.
(hst/deftrifecta-from-schema callers-from-call-graph-filter
  common/find-callers-from-call-graph
  {:in  [:cat [:vector {:max 5} Edge] [:enum "a" "c"] [:enum "h" "f"]]
   :out (cio/out #'common/find-callers-from-call-graph)
   :rel (fn [[cg tns tfn] out]
          (let [hits (filter #(and (= tns (:callee-ns %)) (= tfn (:callee-fn %))) cg)]
            (and (= (map :caller-fn hits) (map :fn out))
                 (every? #(not (str/starts-with? (:file %) "file://")) out))))
   :num-tests 200})

;; THEOREM: callees are exactly the edges whose caller matches.
(hst/deftrifecta-from-schema callees-from-call-graph-filter
  common/find-callees-from-call-graph
  {:in  [:cat [:vector {:max 5} Edge] [:enum "a" "b"] [:enum "f" "g"]]
   :out (cio/out #'common/find-callees-from-call-graph)
   :rel (fn [[cg cns cfn] out]
          (= (map :callee-fn (filter #(and (= cns (:caller-ns %)) (= cfn (:caller-fn %))) cg))
             (map :fn out)))
   :num-tests 200})

;; THEOREM: the warning header counts the callers and pluralizes; one line
;; per caller follows.
(hst/deftrifecta-from-schema format-impact-warning-counts
  common/format-impact-warning
  {:in  [:cat [:enum "a.b/f"] [:vector {:max 3} [:map [:ns [:enum "c"]] [:fn [:enum "g"]]
                                                [:file [:enum "/p/src/c.clj"]] [:line [:int {:min 1 :max 9}]]]]]
   :out (cio/out #'common/format-impact-warning)
   :rel (fn [[fname callers] out]
          (let [lines (str/split-lines out)]
            (and (str/includes? (first lines) (str (count callers) " caller"
                                                   (when (not= 1 (count callers)) "s")))
                 (= (count callers) (dec (count lines)))
                 (every? #(str/starts-with? % "  - src/c.clj:") (rest lines)))))
   :num-tests 100})

;; THEOREM: tags carry ns/form/vis/qn/name always, file/line only when given.
(hst/deftrifecta-from-schema form->tags-shape
  common/form->tags
  {:in  [:cat [:enum "a.b"] [:map [:name [:enum "f" "g"]] [:type [:enum :defn :def]]
                           [:private? :boolean] [:line {:optional true} [:int {:min 1 :max 9}]]]
         [:maybe [:enum "src/a/b.clj"]]]
   :out (cio/out #'common/form->tags 1)
   :rel (fn [[ns form file] out]
          (and (= "carto" (first out))
               (some #{(str "qn:" ns "/" (:name form))} out)
               (some #{(str "vis:" (if (:private? form) "private" "public"))} out)
               (= (boolean file) (boolean (some #(str/starts-with? % "file:") out)))
               (= (boolean (:line form)) (boolean (some #(str/starts-with? % "line:") out)))))
   :golden-path "test/golden/artisan/carto/apply/propagation/form-tags.edn"
   :num-tests 200})

;; THEOREM: callees skip the self-recursion edge and dedupe.
(hst/deftrifecta-from-schema callees-from-usages-skip-self
  common/callees-from-usages
  {:in  [:cat [:vector {:max 5} [:map [:from [:enum "a"]] [:from-var [:enum "f" "g"]]
                                 [:to [:enum "a" "b"]] [:name [:enum "f" "h"]]]]
         [:enum "a"] [:enum "f"]]
   :out (cio/out #'common/callees-from-usages)
   :rel (fn [[us fns fname] out]
          (= out (vec (distinct (for [u us :when (= fname (:from-var u))
                                      :when (not (and (= fns (:to u)) (= fname (:name u))))]
                                  {:ns (:to u) :fn (:name u)})))))
   :num-tests 200})

(deftest common-small-helpers
  (is (= "/p/a.clj" (common/file-uri->path "file:///p/a.clj")))
  (is (= "" (common/file-uri->path nil)))
  (is (= "(defn f [x])" (common/form->signature {:type :defn :name "f" :arities ['[x]]})))
  (is (str/starts-with? (common/form->entry-content {:name "f" :docstring "doc"}) "(def f)"))
  (is (= ["a"] (common/inject-scope-tags '("a") "p")))
  (is (= "  - src/a.clj:3 f" (common/format-caller-line {:file "/p/src/a.clj" :line 3 :fn "f"})))
  (is (= "x" (common/extract-tag "qn:" ["carto" "qn:x"])))
  (is (nil? (common/resolve-fn 'no.such.ns/var))))

;; --- build-constraint / source-roots (pure) -------------------------------------

;; THEOREM: only a Go file whose HEADER carries a constraint gets an answer.
(hst/deftrifecta-from-schema constrained-answer-only-for-headed-go
  bc/constrained-answer
  ;; Inputs reach the constrained branch, so every drop-key mutant is seen;
  ;; the nil arms are pinned in `constrained-answer-nil-arms`.
  {:in  [:cat [:enum "/p/a.go" "/p/b_test.go"]
         [:enum "//go:build integration\n\npackage p\n" "// +build e2e\npackage p\n"
          "// Copyright\n//go:build linux && amd64\npackage p\n"]]
   :out (cio/out #'bc/constrained-answer)
   :rel (fn [[file src] out]
          (let [header (some->> (str src) str/split-lines (map str/trim)
                                (take-while #(not (str/starts-with? % "package")))
                                (filter #(or (str/starts-with? % "//go:build")
                                             (str/starts-with? % "// +build")))
                                first)]
            (if (and (bc/go-file? file) header)
              (and (= header (:constraint out))
                   (true? (:ok? out))
                   (false? (:verified? out))
                   (= :build-constrained (:reason out))
                   (str/includes? (:note out) header))
              (nil? out))))
   :num-tests 200})

;; THEOREM: the zero-row reason is decided by segment-wise containment.
(hst/deftrifecta-from-schema zero-row-reason-by-segment
  source-roots/zero-row-reason
  {:in  (cio/in #'source-roots/zero-row-reason)
   :out (cio/out #'source-roots/zero-row-reason)
   :rel (fn [[file roots] out]
          (let [under? (fn [f r] (or (= f r) (str/starts-with? f (str r "/"))))]
            (= out (cond (empty? roots)                     :roots-unknown
                         (some #(under? file %) roots)      :no-rows-in-root
                         :else                              :outside-source-roots))))
   :golden-path "test/golden/artisan/carto/apply/propagation/zero-row-reason-cases.edn"
   :num-tests 300})

(deftest constrained-answer-nil-arms
  (is (nil? (bc/constrained-answer "/p/c.clj" "//go:build x\npackage p\n")) "not a Go file")
  (is (nil? (bc/constrained-answer "/p/a.go" "package p\n//go:build late\n")) "after package")
  (is (nil? (bc/constrained-answer "/p/a.go" "package p\n")) "no constraint")
  (is (nil? (bc/constrained-answer "/p/a.go" nil)))
  (is (= "//go:build x" (bc/constraint "//go:build x\npackage p")))
  (is (false? (bc/go-file? "a.clj"))))

(deftest outside-answer-only-outside
  (is (nil? (source-roots/outside-answer "/p/src/a.clj" ["/p/src"])))
  (is (nil? (source-roots/outside-answer "/p/src/a.clj" [])))
  (is (= :outside-source-roots (:reason (source-roots/outside-answer "/q/x.clj" ["/p/src"]))))
  (is (true? (source-roots/under-root? "/p/src/a.clj" "/p/src")))
  (is (false? (source-roots/under-root? "/p/srcx" "/p/src"))))

;; --- index-file (pure core) ---------------------------------------------------

;; THEOREM: a superseded prior is any id other than the canonical one, else
;; the canonical one, else nil.
(hst/deftrifecta-from-schema prior-for-prefers-non-canonical
  index-file/prior-for
  {:in  [:cat [:maybe [:vector {:max 3} [:enum "c" "p1" "p2"]]] [:enum "c"]]
   :out (cio/out #'index-file/prior-for)
   :rel (fn [[ids canon] out]
          (= out (or (first (remove #{canon} ids)) (first ids))))
   :num-tests 200})

;; THEOREM: no edge for a failed write or a self-upsert; one otherwise.
(hst/deftrifecta-from-schema supersede-edges-skip-self-and-failed
  index-file/supersede-edges
  {:in  [:cat [:vector {:max 4} [:map [:old-id [:maybe [:enum "o1" "n1"]]]]]
         [:vector {:max 4} [:maybe [:enum "n1" "n2"]]] [:enum "p"]]
   :out (cio/out #'index-file/supersede-edges)
   :rel (fn [[plan ids _] out]
          (= (count out)
             (count (filter (fn [[{:keys [old-id]} id]] (and id old-id (not= id old-id)))
                            (map vector plan ids)))))
   :golden-path "test/golden/artisan/carto/apply/propagation/supersede-edges.edn"
   :num-tests 200})

;; THEOREM: a pass is ok iff no form failed and it is not a barren whole-file pass.
(hst/deftrifecta-from-schema status-ok-iff-nothing-failed
  index-file/status
  {:in  [:map [:file-path [:enum "f.clj"]] [:project-id [:enum "p"]]
         [:forms [:vector {:max 2} [:map [:name [:enum "a"]]]]]
         [:indexed [:vector {:max 3} [:map [:qn [:enum "n/a" "n/b"]] [:entry-id [:maybe [:enum "id"]]]]]]
         [:stale-forms [:maybe [:vector {:max 1} [:enum "a"]]]]]
   :out (cio/out #'index-file/status)
   :rel (fn [{:keys [indexed stale-forms]} out]
          (let [failed (count (remove :entry-id indexed))
                barren? (and (empty? stale-forms) (empty? indexed))]
            (and (= (:ok? out) (and (zero? failed) (not barren?)))
                 (= (:forms-indexed out) (- (count indexed) failed)))))
   :num-tests 200})

(deftest index-clojure-file-through-stub-ports
  (let [written (atom nil)
        edges   (atom nil)
        ports   {:outline        (fn [_] {:ns-name "a.b" :forms [{:name "f" :type :defn :line 1}
                                                                 {:name "g" :type :defn :line 3}
                                                                 {:type :comment}]})
                 :prior-rows     (fn [_ _] [{:id "old-f" :tags ["qn:a.b/f"]}])
                 :index-entries! (fn [es] (reset! written es) (mapv :id es))
                 :add-edges!     (fn [es] (reset! edges es))}
        out     (index-file/index-clojure-file!
                 {:file-path "/p/src/a/b.clj" :project-id "p"} ports)]
    (is (= {:ok? true :mode :single-file :file "/p/src/a/b.clj" :scope "p"
            :forms-indexed 2 :forms-attempted 2}
           out))
    (is (= 2 (count @written)))
    (is (= ["old-f"] (mapv :to @edges)) "the prior non-canonical row of f is superseded")
    (is (= ["f" "g"] (mapv :name (index-file/target-forms (:forms ((:outline ports) nil)) nil))))
    (is (= ["g"] (mapv :name (index-file/target-forms (:forms ((:outline ports) nil)) ["g"]))))))

;; --- lsp-cache / impact / edges / snippets / reconcile through ports ------------

(deftest read-cached-analysis-projects-both-dump-shapes
  (let [collab (fn [dump] {:project-dir    (constantly "/p")
                           :project-id-for (constantly "sid")
                           :read-analysis  (fn [_ opts] (is (true? (:ignore-staleness opts))) dump)
                           :extract-vd     (constantly [:vd])
                           :extract-cg     (constantly [:cg])})]
    (is (= {:var-defs [1] :call-graph [2]}
           (lsp-cache/read-cached-analysis (collab {:pre-extracted true :var-defs [1] :call-graph [2]}) "p")))
    (is (= {:var-defs [:vd] :call-graph [:cg]}
           (lsp-cache/read-cached-analysis (collab {:analysis {}}) "p")))
    (is (nil? (lsp-cache/read-cached-analysis (collab nil) "p")))
    (is (nil? (lsp-cache/read-cached-analysis {} "p")))))

(deftest impact-through-ports
  (let [sent (atom [])]
    (impact/warn! {:file "/x/src/a/b.clj" :changed-fns ["f" "g"] :scope "acme"}
                  {:resolve-entry-id (fn [q _] (when (= q "a.b/f") "id-f"))
                   :callers-via-kg   (fn [id _] (when (= id "id-f") [{:id "c1" :name "c/h" :ns "c"}]))
                   :callers-via-lsp  (fn [_ fname _] (when (= fname "g") [{:ns "d" :fn "k" :file "/x/src/d.clj" :line 4}]))
                   :inject!          #(swap! sent conj %)})
    (is (= 2 (count @sent)))
    (is (str/includes? (first @sent) "a.b/f changed — 1 caller may need update"))
    (is (str/includes? (second @sent) "src/d.clj:4 k")))
  (is (= [] (impact/find-callers-via-lsp (constantly nil) "a" "f" "p")))
  (is (= [{:ns "a" :fn "g" :file "/p/a.clj" :line 2}]
         (impact/find-callers-via-lsp
          (constantly {:call-graph [{:caller-ns "a" :caller-fn "g" :callee-ns "b" :callee-fn "f"
                                     :file "file:///p/a.clj" :row 2}]})
          "b" "f" "p"))))

(deftest edges-project-impls-through-the-lsp-port
  (is (nil? (edges/project-impls (constantly nil) "p")))
  (is (nil? (edges/project-impls (fn [_] (throw (ex-info "down" {}))) "p")))
  (is (nil? (edges/refresh-implements-edges! (constantly nil) "e" "a" "f" "p" []))))

(deftest snippets-and-reconcile-without-a-store
  (golden/assert-golden
   "test/golden/artisan/carto/apply/propagation/reconcile-empty.edn"
   (reconcile/reconcile-line-tags! {:file-path "/tmp/none.clj" :ns-name "a" :forms [] :project-id "acme"}))
  (let [out (snippets/supersede! {:file "/tmp/carto-02-none.clj" :changed-forms ["a/b"] :project-id "acme"}
                                 {:query-entries (constantly []) :reconcile (constantly nil)})]
    (is (= {:file "/tmp/carto-02-none.clj" :forms 1} out))))

;; --- foreign / reindex / dispatch / store through ports -------------------------

(deftest reindex-routes-clojure-files-to-the-clojure-ports
  (let [out (reindex/index-file-unlocked!
             {:file "/tmp/carto-02-x.clj" :scope "acme"}
             {:foreign-index! (fn [_] (throw (ex-info "not foreign" {})))
              :clojure-ports  (fn [] {:outline (constantly nil) :prior-rows (constantly [])
                                      :index-entries! (constantly []) :add-edges! (constantly nil)})})]
    (is (false? (:ok? out)))
    (is (= :single-file (:mode out)))
    (is (str/includes? (:error out) "could not parse an outline"))))

(deftest foreign-index-reports-an-unrun-scan
  (let [out (foreign/index-file! {:tier     (reify hive-carto.cartography.lang.ports/ILangDialect
                                              (language [_] :go))
                                  :file-path "/tmp/a.go" :scope "acme"
                                  :scan-fn  (constantly {:indexed? false :strategy :none})
                                  :count-fn (constantly 0)
                                  :roots-fn (constantly [])})]
    (is (= [false false 0 :foreign-module] ((juxt :ok? :verified? :forms-indexed :mode) out)))
    (is (str/includes? (:error out) "did not run"))))

(deftest dispatch-routes-through-the-bus-or-the-handler
  ;; With hive.events loaded the event goes to the bus (an unregistered id
  ;; answers nil); without it the handler is called directly.
  (is (contains? #{nil [:handled {:x 1}]}
                 (dispatch/dispatch! :carto/cov-02-unregistered (fn [e] [:handled e]) {:x 1}))))

(deftest store-is-inert-without-a-slot
  (is (= 0 (store/remove-carto-edges-for-node! "n" :depends-on :outgoing)))
  (is (= 0 (store/remove-all-edges-for-node! "n")))
  (is (nil? (store/add-carto-edges! [])))
  (is (= {:id "n" :edges-removed 0 :deleted? false} (store/purge-entry! "n"))))

(deftest facade-reads-degrade-to-empty
  (is (= [] (prop/query-carto-entries ["carto"] "p")))
  (is (nil? (prop/get-entry-by-id "x")))
  (is (= [] (prop/find-callers-via-kg "x" "p")))
  (is (= :v (prop/owe-on-failure! "label" "/tmp/f.clj" "p" (constantly :v)))))

;; The hive-carto-02 gate for propagation and the batch-01 leftovers.
(deftest-contract-coverage every-propagation-fn-is-contracted
  {:paths  ["src/hive_carto/artisan/carto/apply/propagation"
            "src/hive_carto/artisan/carto/apply/propagation.clj"
            "src/hive_carto/artisan/carto/apply/interceptors.clj"]
   :exempt {}})
