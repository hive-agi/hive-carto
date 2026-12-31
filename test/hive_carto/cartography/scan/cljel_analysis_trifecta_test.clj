;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.cljel-analysis-trifecta-test
  "Trifecta contract for the PURE cljel edge projections
   (cljel-analysis/ast->call-graph + ast->proto-graph) — the Promote stage that
   turns clojure-elisp analyzer ASTs into the LSP-shaped call-graph + proto-graph
   the shared scan collectors consume (CARTO-CLJEL Part 2, semantic edges).

   Stratified: the ns under test has NO clojure-elisp dependency, so this test
   drives it with hand-built AST maps mirroring the analyzer's real node shapes
   (invoke/var/local, defrecord/extend-type) — no reader, no analyzer, no IO.

   Facets (over `project`, which runs both projections):
     - Golden   : per scenario, the {:calls :impls} projection (intra-ns call,
                  cross-ns call, lexical-local skip, non-caller top-level,
                  protocol impls with bare + aliased protocol symbols).
     - Property : soundness — calls are a distinct vec of fully-keyed caller->
                  callee maps; impls are fully-keyed (output-only invariant).
     - Mutation : empty / impl-dropping / call-duplicating impls each disagree."
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scan.cljel-analysis :as ca]
            [clojure.test :refer [deftest testing is]]))

;; =============================================================================
;; AST builders (mirror clojure-elisp.analyzer node shapes)
;; =============================================================================

(defn- envm [ns aliases] {:ns ns :aliases (or aliases {}) :locals #{} :refers {} :defs {}})
(defn- vnode [ns nm] {:op :var :ns ns :name nm})
(defn- invoke [f & args] {:op :invoke :fn f :args (vec args)})
(defn- dfn [ns nm body] {:op :defn :name nm :env (envm ns nil) :body body})

;; Scenario fixtures ----------------------------------------------------------
(def ^:private fx-intra
  "Same-namespace call: main -> helper."
  [(dfn 'p.core 'helper [])
   (dfn 'p.core 'main [(invoke (vnode 'p.core 'helper))])])

(def ^:private fx-cross
  "Cross-namespace call (analyzer already resolved the alias to the full ns)."
  [{:op :defn :name 'main :env (envm 'p.core '{o other.lib})
    :body [(invoke (vnode 'other.lib 'transform))]}])

(def ^:private fx-local
  "Lexical local in fn position — NOT a var, must yield no edge."
  [{:op :defn :name 'f :env (envm 'p.core nil)
    :body [{:op :local :name 'x}]}])

(def ^:private fx-non-caller
  "Top-level :invoke (side effect) — no caller identity, no edge."
  [{:op :invoke :env (envm 'p.core nil) :fn (vnode 'p.core 'side-effect!) :args []}])

(def ^:private fx-proto
  "defrecord (bare protocol sym) + extend-type (aliased protocol sym)."
  [{:op :defrecord :name 'English :env (envm 'p.core nil) :fields []
    :protocols [{:protocol 'Greeter}]}
   {:op :extend-type :type 'String :env (envm 'p.core '{q q.lib})
    :protocols [{:protocol 'q/Proto}]}])

;; =============================================================================
;; Fn under test + soundness
;; =============================================================================

(defn project
  "Run BOTH pure projections over `asts`, returning the combined edge view."
  [asts]
  {:calls (vec (ca/ast->call-graph asts))
   :impls (:impls (ca/ast->proto-graph asts))})

(defn- sound?
  "Output-only invariant: calls are a distinct vector of fully-keyed caller->
   callee maps; impls are fully-keyed."
  [{:keys [calls impls]}]
  (and (vector? calls)
       (= (count calls) (count (distinct calls)))
       (every? #(every? % [:caller-ns :caller-fn :callee-ns :callee-fn]) calls)
       (every? #(every? % [:impl-ns :impl-name :protocol-ns :protocol-name]) impls)))

(def ^:private gen-asts
  "Random caller defns, each invoking 0-3 intra-ns callees."
  (gen/fmap
   (fn [specs]
     (vec (for [[cname callees] specs]
            (dfn 'g.ns cname (mapv #(invoke (vnode 'g.ns %)) callees)))))
   (gen/vector
    (gen/tuple (gen/elements '[a b c])
               (gen/vector (gen/elements '[a b c d]) 0 3))
    0 4)))

(deftrifecta cljel-analysis-projections
  hive-carto.cartography.scan.cljel-analysis-trifecta-test/project
  {:golden-path "test/golden/cartography/scan/cljel-analysis.edn"
   :cases
   {:intra      fx-intra
    :cross      fx-cross
    :local      fx-local
    :non-caller fx-non-caller
    :proto      fx-proto
    :empty      []}
   :gen           gen-asts
   :pred          sound?
   :property-type :pred
   :num-tests     100
   :mutations
   [["empty-always" (fn [_asts] {:calls [] :impls []})]
    ["drop-impls"   (fn [asts] (assoc (project asts) :impls []))]
    ["dup-calls"    (fn [asts] (update (project asts) :calls #(vec (concat % (take 1 %)))))]]})

(deftest mangled-def-aliases-contract
  (testing "both elisp separators alias to the same def; demangle inverts to short names"
    (let [qualify (fn [short {:keys [ns]} private?]
                    (str ns "-" (when private? "-") (name short)))
          {:keys [defs-aliases demangle]}
          (ca/mangled-def-aliases qualify 'my-ns {'foo {:private? true}
                                                  'bar {:private? false}})]
      (is (= {:private? true}  (get defs-aliases 'my-ns--foo)))
      (is (= {:private? true}  (get defs-aliases 'my-ns-foo)))
      (is (= {:private? false} (get defs-aliases 'my-ns--bar)))
      (is (= 'foo (get demangle 'my-ns--foo)))
      (is (= 'foo (get demangle 'my-ns-foo)))
      (is (= 'bar (get demangle 'my-ns-bar)))
      (is (= 4 (count defs-aliases)))))
  (testing "empty defs yield empty maps"
    (is (= {:defs-aliases {} :demangle {}}
           (ca/mangled-def-aliases (fn [s _ _] (str s)) 'my-ns {})))))

(deftest mangled->qn-map-extern-contract
  (testing "batch map carries {mangled -> {:ns :name}} for both separators across nses"
    (let [qualify (fn [short {:keys [ns]} private?]
                    (str ns "-" (when private? "-") (name short)))
          extern  (ca/mangled->qn-map qualify '{ns-a {foo {}} ns-b {bar {}}})]
      (is (= '{:ns ns-a :name foo} (get extern 'ns-a--foo)))
      (is (= '{:ns ns-a :name foo} (get extern 'ns-a-foo)))
      (is (= '{:ns ns-b :name bar} (get extern 'ns-b-bar)))
      (is (= 4 (count extern)))))
  (testing "empty ns->defs yields empty map"
    (is (= {} (ca/mangled->qn-map (fn [s _ _] (str s)) {})))))

(deftest call-graph-extern-resolution
  (testing "unresolved :var (no :ns) resolves through extern to a cross-ns edge"
    (let [asts   [{:op :defn :name 'send! :env (envm 'p.ws nil)
                   :body [(invoke {:op :var :name 'p-mem--hash})]}]
          extern '{p-mem--hash {:ns p.mem :name hash}}]
      (is (= [] (vec (ca/ast->call-graph asts)))
          "1-arity drops unresolved vars (unchanged contract)")
      (is (= '[{:caller-ns p.ws :caller-fn send! :callee-ns p.mem :callee-fn hash}]
             (vec (ca/ast->call-graph asts extern))))))
  (testing "analyzer-resolved :var wins over extern (extern only fills gaps)"
    (let [asts   [(dfn 'p.core 'main [(invoke (vnode 'other.lib 'transform))])]
          extern '{transform {:ns wrong.ns :name transform}}]
      (is (= '[{:caller-ns p.core :caller-fn main
                :callee-ns other.lib :callee-fn transform}]
             (vec (ca/ast->call-graph asts extern)))))))