;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-scaffold
  "Pure synthesis of a hive-test skeleton for a source namespace.

   Given the source namespace, its public fns (name + arities) and a mode, it
   renders the full text of the matching test namespace. Nothing here reads a
   file or the index: `public-fns` takes source text, `render` takes data.

   Modes and the hive-test macros they emit:
     :trifecta   — one `deftrifecta` per fn (hive-test.trifecta)
     :facets     — one `deftest-facets` per fn, golden facet first, because the
                   mutation facet is golden-derived and reads that snapshot
     :a-la-carte — `deftest-golden` (hive-test.golden), `defprop-total`
                   (hive-test.properties) and `deftest-mutations`
                   (hive-test.mutation), one of each per fn

   Every fn is called with its smallest declared arity: :cases values and the
   generator are argument vectors (`:apply? true`), so one skeleton shape
   serves every arity. The skeleton compiles as rendered; its :cases are
   empty, so the mutation facet fails until real cases are written."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [rewrite-clj.zip :as z]))

(def modes
  "Scaffold modes, in the order `describe` lists them."
  [:trifecta :facets :a-la-carte])

(defn parse-mode
  "Mode keyword for a caller value (keyword, string with or without a colon,
   or nil). nil and blank read as :trifecta. Unknown values answer nil."
  [v]
  (let [k (cond
            (nil? v)     :trifecta
            (keyword? v) v
            (string? v)  (let [s (str/trim v)]
                           (if (str/blank? s)
                             :trifecta
                             (keyword (str/replace s #"^:" ""))))
            :else        nil)]
    (when (some #{k} modes) k)))

;; =============================================================================
;; Public fn census (source text -> data)
;; =============================================================================

(defn- private-name?
  "True when the name node of a def form carries ^:private metadata."
  [name-loc]
  (boolean (rescue nil (:private (meta (z/sexpr name-loc))))))

(defn- arities
  "Sorted distinct fixed arities of a defn body (the zipper right of its name).
   A variadic arglist counts its fixed params. [] when none are readable."
  [after-name]
  (let [nodes   (->> after-name (iterate z/right) (take-while some?))
        argv    (fn [loc] (when (= :vector (z/tag loc)) (rescue nil (z/sexpr loc))))
        fixed   (fn [v] (count (take-while #(not= '& %) v)))
        single  (some argv nodes)
        multi   (keep (fn [loc]
                        (when (= :list (z/tag loc))
                          (some-> loc z/down argv)))
                      nodes)]
    (vec (sort (distinct (map fixed (if single [single] multi)))))))

(defn public-fns
  "Public fns defined by `source`: [{:name str :arities [int ...]} ...] in
   source order. Only `defn` forms count; `defn-` and ^:private names do not.
   nil, blank or unparseable source answers []."
  [source]
  (if-not (and (string? source) (not (str/blank? source)))
    []
    (let [z0 (rescue nil (z/of-string source))]
      (into []
            (keep (fn [loc]
                    (when (= :list (z/tag loc))
                      (let [head     (z/down loc)
                            name-loc (some-> head z/right)
                            nm       (when name-loc (rescue nil (z/sexpr name-loc)))]
                        (when (and (= 'defn (rescue nil (z/sexpr head)))
                                   (symbol? nm)
                                   (not (private-name? name-loc)))
                          {:name (name nm) :arities (arities (z/right name-loc))})))))
            (when z0 (->> z0 (iterate z/right) (take-while some?)))))))

;; =============================================================================
;; Rendering (data -> test namespace text)
;; =============================================================================

(defn golden-path
  "Project-relative golden snapshot path for fn `fn-name` of `source-ns`."
  [source-ns fn-name]
  (str "test/golden/" (str/replace (str source-ns) "." "/") "/" (munge fn-name) ".edn"))

(defn- min-arity [{:keys [arities]}] (or (first arities) 1))

(defn- gen-expr
  "Generator of argument vectors for an arity-n call."
  [n]
  (str "(gen/tuple" (apply str (repeat n " gen/any")) ")"))

(defn- nil-mutant [] "(fn [& _] nil)")

(defn- trifecta-form
  [source-ns {:keys [name] :as f}]
  (str "(deftrifecta " name "-trifecta\n"
       "  " source-ns "/" name "\n"
       "  {:golden-path " (pr-str (golden-path source-ns name)) "\n"
       "   :cases       {}\n"
       "   :apply?      true\n"
       "   :gen         " (gen-expr (min-arity f)) "\n"
       "   :num-tests   50\n"
       "   :mutations   [[\"always-nil\" " (nil-mutant) "]]})"))

(defn- facets-form
  [source-ns {:keys [name] :as f}]
  (let [gp (pr-str (golden-path source-ns name))]
    (str "(deftest-facets " name "-facets\n"
         "  " source-ns "/" name "\n"
         "  {:type :golden :path " gp " :cases {} :apply? true}\n"
         "  {:type :property :gen " (gen-expr (min-arity f)) " :apply? true :num-tests 50}\n"
         "  {:type :mutation :mutations [[\"always-nil\" " (nil-mutant) "]]\n"
         "   :golden-path " gp " :cases {} :apply? true})")))

(defn- a-la-carte-forms
  [source-ns {:keys [name] :as f}]
  (let [qsym (str source-ns "/" name)]
    (str "(deftest-golden " name "-golden\n"
         "  " (pr-str (golden-path source-ns name)) "\n"
         "  (into (sorted-map) (map (fn [[k args]] [k (apply " qsym " args)])) {}))\n\n"
         "(defprop-total " name "-total\n"
         "  (fn [args] (apply " qsym " args))\n"
         "  " (gen-expr (min-arity f)) "\n"
         "  {:num-tests 50})\n\n"
         "(deftest-mutations " name "-mutations\n"
         "  " qsym "\n"
         "  [[\"always-nil\" " (nil-mutant) "]]\n"
         "  (fn [] (is true \"TODO: assert on real cases\")))")))

(def ^:private mode-requires
  {:trifecta   ["[clojure.test.check.generators :as gen]"
                "[hive-test.trifecta :refer [deftrifecta]]"]
   :facets     ["[clojure.test.check.generators :as gen]"
                "[hive-test.trifecta :refer [deftest-facets]]"]
   :a-la-carte ["[clojure.test :refer [is]]"
                "[clojure.test.check.generators :as gen]"
                "[hive-test.golden :refer [deftest-golden]]"
                "[hive-test.mutation :refer [deftest-mutations]]"
                "[hive-test.properties :refer [defprop-total]]"]})

(def ^:private mode-form
  {:trifecta #'trifecta-form :facets #'facets-form :a-la-carte #'a-la-carte-forms})

(defn render
  "Full text of the test namespace `test-ns` exercising `fns` of `source-ns`
   in `mode`. `fns` is a seq of {:name str :arities [int ...]}."
  [{:keys [source-ns test-ns fns mode]}]
  (let [reqs (conj (get mode-requires mode) (str "[" source-ns "]"))
        body (map #((get mode-form mode) source-ns %) fns)]
    (str "(ns " test-ns "\n"
         "  (:require " (str/join "\n            " reqs) "))\n\n"
         (str/join "\n\n" body)
         "\n")))
