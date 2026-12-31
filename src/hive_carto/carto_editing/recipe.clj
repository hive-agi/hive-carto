;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.recipe
  "Refactoring recipe system — named, composable, parameterized transforms.

   A recipe is a function: params → CartoPatch.
   `defrecipe` is sugar that registers the recipe in a registry for
   discovery, composition, and serialization.

   Recipes compose via `compose-recipes` (sequential application)
   and `merge-recipes` (parallel patch concat).

   The find-and-rewrite pattern:
     1. structural-search finds matches
     2. rewrite-fn transforms each match into replacement text
     3. ensure-require adds needed imports
     4. All assembled into a CartoPatch

   Leverages homoiconicity: recipes are Clojure data describing
   Clojure transformations on Clojure code."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-carto.carto-editing.rewrite :as rewrite]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.artisan.carto.kernel.patch :as patch]))

;; =============================================================================
;; Recipe Registry
;; =============================================================================

;; Public so defrecipe macro can register from other namespaces.
(defonce registry (atom {}))

(defn registered-recipes
  "List all registered recipe names."
  []
  (vec (keys @registry)))

(defn get-recipe
  "Get a registered recipe by name. Returns {:name :doc :fn :tags} or nil."
  [name]
  (get @registry name))

;; =============================================================================
;; defrecipe macro
;; =============================================================================

(defmacro defrecipe
  "Define a named refactoring recipe.

   A recipe is a function that takes a params map and returns a CartoPatch.
   The macro registers it in the recipe registry for discovery.

   Usage:
     (defrecipe replace-silent-catches
       \"Replace (try X (catch Exception _ nil)) with (r/rescue nil X)\"
       {:tags [:cleanup :try-catch :hive-dsl]
        :obligations #{:cancellation/add-remove-require}}
       [{:keys [paths scope]}]
       ... body returning CartoPatch ...)

   :obligations declares the patch-algebra law-ids this recipe's rewrite is an
   instance of. A certified run (carto-editing.certified-recipe) inherits those
   laws' proof tier as the patch's witness. Declaring a law the rewrite does NOT
   instantiate is a lie the certificate cannot detect — declare nothing rather
   than guess.

   The recipe fn should be PURE — read code, build patch data, no disk writes."
  [recipe-name doc meta-map params & body]
  (let [fn-name (symbol (str "recipe-" (name recipe-name)))]
    `(do
       (defn ~fn-name ~doc ~params ~@body)
       (swap! registry assoc ~(keyword recipe-name)
              {:name        ~(keyword recipe-name)
               :doc         ~doc
               :fn          ~fn-name
               :tags        ~(:tags meta-map)
               :obligations ~(:obligations meta-map)})
       ~(keyword recipe-name))))

(def StructuralMatch
  "Malli contract passed to code-defined rewrite callbacks."
  [:map {:closed false}
   [:file :string]
   [:line pos-int?]
   [:col pos-int?]
   [:match-str :string]
   [:bindings [:map-of :keyword :string]]
   [:enclosing-form :string]])

(def NonBlankString
  "A wire string whose blank value would erase addressing intent."
  [:and :string [:fn {:error/message "must not be blank"}
                 (complement str/blank?)]])

(def rewrite-callback?
  "True for executable callback values, excluding maps/sets/keywords as IFn data.

   One definition of \"callable collaborator, not invokable data\" — see
   `runtime.ports/invokable?`. A second copy here drifted from it once already.

   Holds the VAR, not the value: an alias that captures the fn freezes it at
   load time, which is the same defect this predicate exists to accommodate."
  #'ports/invokable?)

(def RequireAdd
  "Optional namespace dependency added once per affected file."
  [:map {:closed true}
   [:ns NonBlankString]
   [:as {:optional true} [:maybe NonBlankString]]])

(def FindAndRewriteRequest
  "Public contract for the classical structural refactoring primitive."
  [:map {:closed true}
   [:pattern :any]
   [:paths {:optional true} [:vector NonBlankString]]
   [:rewrite-fn [:fn rewrite-callback?]]
   [:require-add {:optional true} RequireAdd]])

(defn- validate-find-and-rewrite!
  [request]
  (when-not (m/validate FindAndRewriteRequest request)
    (throw (ex-info "Invalid find-and-rewrite request"
                    {:type    ::invalid-request
                     :request request
                     :explain (m/explain FindAndRewriteRequest request)})))
  request)

;; =============================================================================
;; Find-and-Rewrite Engine
;; =============================================================================

(defn find-and-rewrite
  "Plan a structural refactoring as CartoPatch data.

   :pattern is quoted Clojure data with ?captures; :paths defaults to the
   current directory; :rewrite-fn receives a StructuralMatch and returns
   replacement source or nil; :require-add is ensured once in every file with
   at least one accepted match.

   Nested sites are rewritten in-memory inside their enclosing named form. The
   planner emits one replace-form per enclosing form, so wrappers are preserved
   and multiple matches compose without coordinate drift."
  [{:keys [pattern paths rewrite-fn require-add] :as request}]
  (validate-find-and-rewrite! request)
  (let [spec (cond-> {:where      {:pattern pattern
                                   :paths   (or paths ["."])}
                      :rewrite-fn rewrite-fn}
               require-add (assoc :ensure-require [require-add]))]
    (:patch (rewrite/plan-edit-script spec {}))))

(m/=> find-and-rewrite [:=> [:cat FindAndRewriteRequest] patch/CartoPatchSchema])

(defn run-recipe
  "Run a registered recipe by name with params.
   Returns CartoPatch or {:error str}."
  [recipe-name params]
  (if-let [{:keys [fn]} (get-recipe recipe-name)]
    (fn params)
    {:error (str "Unknown recipe: " recipe-name
                 ". Available: " (str/join ", " (map name (registered-recipes))))}))

;; =============================================================================
;; Recipe Composition
;; =============================================================================

(defn compose-recipes
  "Compose recipes sequentially — output of each feeds context to next.
   Returns a recipe fn."
  [& recipe-fns]
  (fn [params]
    (reduce
     (fn [acc-patch recipe-fn]
       (let [next-patch (recipe-fn params)]
         (if (:error next-patch)
           (reduced next-patch)
           (patch/concat-patch acc-patch next-patch))))
     patch/empty-patch
     recipe-fns)))

(defn merge-recipes
  "Merge recipes in parallel — all operate on original code, patches concat.
   Returns a recipe fn."
  [& recipe-fns]
  (fn [params]
    (let [patches (map #(% params) recipe-fns)
          errors  (filter :error patches)]
      (if (seq errors)
        (first errors)
        (apply patch/concat-patch patches)))))
