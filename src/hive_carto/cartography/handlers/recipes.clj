;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.recipes
  "Handlers for recipe + recipe-list commands.
   Recipes are composable refactoring pipelines: scan → classify → suggest."
  (:require [clojure.string :as str]
            [clojure.java.io :as io]
            [hive-dsl.result :as r]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-int]]
            [hive-shape.recipe.pipeline :as pipeline]
            [hive-shape.recipe.review :as review]
            [hive-shape.recipe.apply :as rapply]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-carto.cartography.recipes.builtin]
            [hive-shape.fs.source-exts :as ext]
            [hive-carto.cartography.verify.producer :as prod]
            [hive-carto.cartography.verify.proofs :as proofs]
            [hive-carto.carto-editing.certified-recipe :as cert-recipe]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-carto.artisan.carto.apply.propagation.common :as prop-common]
            [hive-carto.cartography.search-paths :as sp]
            [hive-carto.cartography.handlers.scope-hint :as scope-hint]
            [hive-carto.carto-editing.read-back-applicator :as rb-applicator]
            [hive-carto.cartography.recipes.anchors :as anchors]))

(declare default-ann-nses)

;; =============================================================================
;; Recipe Registry — sourced from `recipes.core` (M1.3).
;; The required `recipes.builtin` ns above registers the two legacy recipes
;; (try-catch-to-hive-dsl, try-finally-to-with-open) at load time.
;; =============================================================================

;; =============================================================================
;; File Collection
;; =============================================================================

(defn- clj-file?
  "True if filename ends with any tracked source extension
   (.clj/.cljc/.cljs/.cljel/.edn)."
  [^java.io.File f]
  (ext/tracked-source-ext? (.getName f)))

(defn- collect-clj-files
  "Collect tracked source files (.clj/.cljc/.cljs/.cljel/.edn) from paths
   (files or directories). Recursive."
  [paths]
  (->> paths
       (mapcat (fn [p]
                 (let [f (io/file p)]
                   (cond
                     (not (.exists f))    []
                     (.isFile f)          [(.getAbsolutePath f)]
                     (.isDirectory f)     (->> (file-seq f)
                                               (filter clj-file?)
                                               (map #(.getAbsolutePath %)))
                     :else                []))))
       distinct
       vec))

(defn- post-apply-certificate
  "Run the verify ladder over every ns the applied hits touched and certify the
   POST-apply state. The ladder supplies :typed/:generative evidence check-ns
   can only gather after the mutation landed; absent checkers SKIP and cap the
   tier rather than pass. The :typed rung runs under default-ann-nses so
   library contracts are registered before each target is checked. nil when no
   hit resolves to a namespace."
  [recipe-name obligations hits]
  (let [nses (into #{}
                   (keep (comp prop-common/derive-ns-from-file-path :file))
                   hits)]
    (when (seq nses)
      (let [ladder-opts {:verifier-config {:typed {:ann-nses default-ann-nses}}}
            ladders (mapv #(rungs/run-ladder {:ns (symbol %)} ladder-opts) nses)]
        (prod/certify-evidence
         {:statuses    (prod/ladders->statuses ladders)
          :anchors     (set nses)
          :obligations (set obligations)
          :proofs      (proofs/index)
          :evidence    {:recipe recipe-name
                        :post-apply? true
                        :ladder-targets (vec (sort nses))}})))))

;; =============================================================================
;; Handlers
;; =============================================================================

(defn recipe-applicator
  "The applicator a recipe apply writes through: the dry-run applicator on a
   preview, the carto applicator otherwise, ALWAYS behind the read-back gate
   (`read-back-applicator/->ReadBackApplicator`), so no recipe patch can turn
   a file that reads into one that does not, preview or not."
  [preview?]
  (rb-applicator/->ReadBackApplicator
   (if preview?
     (rapply/->DryRunApplicator)
     (rapply/->CartoApplicator))))

(defn recipe-refusals
  "The read-back refusals of a recipe pipeline outcome `out` (the payload of
   `pipeline/recipe-apply!`), as reply data: one {:reason :message :file :line
   :col} per patch the `ReadBackApplicator` refused. Pure."
  [out]
  (->> (get-in out [:details :results :failed])
       (filter rb-applicator/refusal?)
       (mapv (fn [{:keys [error] :as refusal}]
               (-> (select-keys refusal [:message :file :line :col])
                   (assoc :reason error))))))

(defn handle-recipe-list
  "List available recipes."
  [_params]
  (text-result
   {:command "recipe-list"
    :recipes (vec (for [r (registry/list-recipes)]
                    (select-keys r [:name :description :patterns])))}))

(defn handle-recipe
  "Run a recipe: scan files, classify matches, return suggestions.

   Params:
     :recipe          — recipe name (required)
     :file            — single file path (shortcut)
     :paths           — vec of file/dir paths
     :scope           — project-id or absolute path; resolves to that project's
                        SOURCE roots
     :directory       — absolute path alternative to :scope
     :min-confidence  — skip matches below this threshold (default: 0.0)
     :apply?          — when true, run full pipeline (group → review → apply)
     :review-threshold — confidence threshold for auto-approve (default 0.85)
     :preview?        — when true with :apply?, return patches without mutation
     :required-tier   — certificate tier the refactor must discharge before it
                        may be APPLIED (:none :structural :malli :typed
                        :generative :proof; default :none). When the achieved
                        tier falls short, the apply is REFUSED, loudly — never
                        silently downgraded.

   Search paths resolve through cartography.search-paths/resolve-search-paths,
   priority :file > :paths > :scope. There is NO cwd default: a scope-less,
   path-less recipe is REFUSED loudly rather than recursively walking the
   server working directory.

   Every response carries :certificate — the witness for this refactor. A
   non-preview apply additionally runs the verify ladder over the touched
   namespaces and returns :certificate-post; a post-apply refutation is
   flagged loudly with :post-verify :refuted.

   The certificate's :anchors are the qns of the top-level forms holding the
   hits, read through the `anchors/FormIndex` port given as :form-index
   (default: `anchors/source-form-index`, which parses each file from disk)."
  [{:keys [recipe min-confidence apply? apply_ review-threshold
           preview? preview_ required-tier required_tier form-index] :as params}]
  (let [apply?   (or apply? apply_)
        preview? (or preview? preview_)
        req-tier (or (some-> (or required-tier required_tier) keyword) :none)
        entry    (when-not (str/blank? recipe) (registry/get-recipe recipe))
        resolved (when entry (sp/resolve-search-paths params))
        form-index (or form-index (anchors/source-form-index))]
    (cond
      (str/blank? recipe)
      (error-result (str "Provide 'recipe' — one of: "
                         (str/join ", " (registry/known-keys))))

      (nil? entry)
      (error-result (str "Unknown recipe: " recipe
                         ". Available: " (str/join ", " (registry/known-keys))))

      (:error resolved)
      (error-result (:error resolved))

      :else
      (let [{:keys [name description require-by-kind obligations]} entry
            file-paths (collect-clj-files (:paths resolved))
            min-conf   (or (some-> min-confidence coerce-int) 0.0)
            min-conf   (if (number? min-confidence) min-confidence min-conf)
            results    (->> file-paths
                            (mapcat (fn [fp]
                                      (let [r (registry/run-recipe recipe {:file fp})]
                                        (if (:error r) [] r))))
                            (filter (fn [hit]
                                      (let [conf (or (get-in hit [:suggestion :confidence])
                                                     (get-in hit [:classification :confidence])
                                                     0.0)]
                                        (>= conf min-conf))))
                            vec)
            ;; The scan-recipe path has run no ladder rung, so its only witness
            ;; is the law the recipe declares. These matches are line/col
            ;; anchored and carry no qn, so the anchors are resolved through
            ;; the form-index port: each hit names the top-level form holding it.
            certificate (prod/certify-evidence
                         {:statuses    {}
                          :anchors     (anchors/hits->anchors form-index results)
                          :obligations (set obligations)
                          :proofs      (proofs/index)
                          :evidence    {:recipe name :matches (count results)}})
            gated       (cert-recipe/gate {:patch patch/empty-patch
                                           :certificate certificate}
                                          req-tier)]
        (cond
          (and apply? (seq results) (:error gated))
          (error-result
           (str "REFUSED: " (:reason gated)
                ". Certificate: tier=" (:tier certificate)
                " verdict=" (:verdict certificate)
                " required=" req-tier
                ". Re-run with a lower required_tier to apply anyway, or"
                " discharge the missing rungs first."))

          (and apply? (seq results))
          (let [threshold  (if (number? review-threshold) review-threshold 0.85)
                reviewer   (review/->RuleReviewer threshold)
                applicator (recipe-applicator preview?)
                out        (pipeline/recipe-apply! results reviewer applicator
                                                   {:require-by-kind require-by-kind})]
            (if (r/ok? out)
              (let [cert-post (when-not preview?
                                (post-apply-certificate name obligations results))]
                (text-result
                 (cond-> (merge {:command "recipe" :recipe name :description description
                                 :files-scanned (count file-paths) :pipeline :completed
                                 :certificate certificate}
                                (:ok out))
                   (seq (recipe-refusals (:ok out)))
                   (assoc :refused (recipe-refusals (:ok out)))

                   cert-post
                   (assoc :certificate-post cert-post)

                   (= :refuted (:verdict cert-post))
                   (assoc :post-verify :refuted
                          :warning (str "post-apply verify ladder REFUTED the applied"
                                        " refactor — inspect "
                                        (pr-str (get-in cert-post [:evidence :statuses]))
                                        " and revert or fix before committing")))))
              (error-result (str "Pipeline failed: " (:error out)))))

          :else
          (text-result
            (merge {:command         "recipe"
                    :recipe          name
                    :description     description
                    :files-scanned   (count file-paths)
                    :matches         (count results)
                    :min-confidence  min-conf
                    :certificate     certificate
                    :results         results}
                   ;; enrich-params-scope may have filled :scope from the server
                   ;; cwd BEFORE resolve-search-paths saw it, so the scope-less
                   ;; refusal above can be bypassed silently. Attribute it.
                   (scope-hint/scope-report
                    {:hit-count    (count results)
                     :scope        (or (:directory params) (:scope params))
                     :scope-source (:scope-source params)}))))))))

(def default-ann-nses
  "Annotations-as-data namespaces the :typed rung checks before each
   post-apply target, registering their t/ann contracts (the :ann-nses
   seam). Each must merely be loadable in a checker-equipped JVM; the
   verifier rescues any that are not."
  '[hive-dsl.typed.adt
    hive-carto.cartography.typed-anns])
