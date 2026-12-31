;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.extract-ns
  "Recipe: extract-namespace — builds a CartoPatch that lifts source-qns
   from their current files into a new target namespace.

   Pure — reads via bridges/queries, produces patch DATA only."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.artisan.carto.plan.alias :as plan-alias]
            [hive-carto.artisan.carto.plan.ns-refs :as ns-refs]
            [hive-carto.artisan.carto.plan.patch-build :as patch-build]
            [hive-carto.artisan.carto.plan.resolve-qns :as resolve-qns]
            [hive-dsl.result :refer [rescue]]
            [hive-spi.log.ports :as log]
            [hive-carto.carto-editing.attached-schema :as as]
            [hive-carto.artisan.carto.kernel.target :as target]
            [hive-carto.carto-editing.satellite-sites :as sites]
            [hive-carto.structural :as structural]
            [hive-carto.artisan.carto.read.callees :as callees]))

(defn- schema-carry-patches
  "Carry each moved form's attached (m/=> subj …)/(s/fdef subj …) schemas.
   Pure — reads pre-slurped `source-texts` ({file -> src}). Returns
   {:inserts [insert-form…] :strips [delete-form…] :repoints [replace-form…]
    :sat-reqs [add-require…] :reqs #{{:ns :as?/:refer?}}}.

   Two treatments, decided by ONE rule so a cross-file contract is never
   silently split (SCHEMA-1C/W3):
     - a satellite in the moved form's OWN file MOVES with it (:inserts into
       `target-file`, :strips from the source);
     - a satellite written in a SIBLING file is REPOINTED where it lives
       (:repoints), because relocating another namespace's content is the more
       surprising half. `satellite-sites/repoint-text` is that rule's single
       definition, shared with move-forms.

   :inserts append each carried schema to `target-file` (:after nil), matching
   the file-bottom clustering of real schema forms. :strips remove them from
   source POSITIONALLY, sorted descending by line so multiple strips on one
   file don't drift; callers MUST place :strips before any other source-file
   op. :repoints replace a sibling's satellite in place, also descending, and
   touch no file the extraction otherwise writes. :sat-reqs add a PLAIN require
   of `target-ns` to each repointed sibling — one per file, not per satellite —
   so the fully-qualified symbol a repoint writes resolves there; move-forms
   discharges the same obligation as its own step 4d. :reqs are the malli/spec
   libspecs the target needs."
  ([resolved-forms target-file source-texts]
   (schema-carry-patches resolved-forms target-file source-texts nil nil))
  ([resolved-forms target-file source-texts target-ns scope]
   (let [carries (vec (for [{:keys [qn file]} resolved-forms
                            :let [short (second (file-ops/parse-qn qn))
                                  src   (get source-texts file)]
                            :when (and src short)
                            sch   (as/attached-schemas src short)]
                        {:file file :sch sch}))
         ;; Foreign satellites only when the caller supplied a target-ns to
         ;; repoint AT; the 3-arity keeps the original same-file behaviour.
         foreign (vec (for [{:keys [qn file]} (if target-ns resolved-forms [])
                            sat (sites/foreign-sites {:qn qn :scope scope :file file})]
                        sat))]
     {:inserts  (mapv (fn [{:keys [sch]}]
                        (patch/carto-patch :patch/insert-form
                                           {:file target-file :body (:text sch) :after nil}))
                      carries)
      :strips   (->> carries
                     (sort-by (juxt :file (comp - :line :sch)))
                     (mapv (fn [{:keys [file sch]}]
                             (patch/carto-patch :patch/delete-form
                                                {:target (target/file-position-target
                                                          {:file file :line (:line sch)})}))))
      :repoints (->> foreign
                     (sort-by (juxt :file (comp - :line)))
                     (mapv (fn [{:keys [file line col subject text]}]
                             (patch/carto-patch :patch/replace-form
                                                {:new-body (sites/repoint-text text target-ns subject)
                                                 :target (target/file-position-target
                                                          {:file file :line line :col col})}))))
      :sat-reqs (mapv (fn [f]
                        (patch/carto-patch :patch/add-require
                                           {:file f :ns target-ns :as nil}))
                      (distinct (map :file foreign)))
      :reqs     (into #{} (map (fn [{:keys [sch]}] (as/schema-require sch))) carries)})))

(defn- alias-callers
  "KG callers of each moved qn, {qn [caller-qn …]}, following :def-alias
   edges too so a caller that reaches the form through an existing re-export
   still counts. A qn the index does not know is ABSENT from the map, which
   `plan-alias/alias-needed?` reads as unknown → keep the alias. A failed
   lookup yields {} — every alias kept, never one wrongly dropped."
  [resolved-forms scope]
  (let [qns (mapv :qn resolved-forms)]
    (or (rescue {}
          (:qn->callers
           (callees/batch-call-edges-by-qn
            {:qns qns :scope scope :caller-relations [:depends-on :def-alias]})))
        {})))

(defn extract-namespace
  "Build a CartoPatch that extracts source-qns from their current files
   into target-ns.

   Pure — reads code via bridges but produces patch DATA, no disk writes.

   Params:
     :source-qns        — vec of qualified-name strings, e.g. [my.ns/fn-a my.ns/fn-b]
     :target-ns         — target namespace string, e.g. my.ns.bridges
     :target-file       — optional explicit file path; derived from target-ns if nil
     :source-file       — optional explicit source file path for direct resolution
                          (bypasses KG when forms can't be resolved via bridges)
     :visibility        — :public (default) or :private
     :alias-mode        — :def-private (default, leave aliases in source) or :none
     :scope             — project scope for KG queries (default hive-mcp)
     :allow-method-forms — when true, defmethods may be moved without their
                          defmulti. The target file's :require gets the
                          source ns(es) added so dispatch stays registered.
     :skip-cluster-dep-guard? — when true, bypass the plan-alias/missing-cluster-deps
                          precondition.
                          Default false. Use only after manually verifying
                          that the false-positive rate (e.g. let-locals
                          shadowing same-ns def names) is the only thing
                          flagged.
     :sibling-aliases   — when extracting one cluster of a multi-cluster split,
                          map of {sibling-qn -> {:ns target-ns :as alias}} for
                          siblings that are ALSO being lifted (to a different
                          target-ns). Bare refs to these siblings inside this
                          cluster's form-text are rewritten to alias/short
                          + a (:require [target-ns :as alias]) libspec is
                          injected. Own-cluster qns must be filtered out by
                          the caller (split-namespace does this). When the
                          map is non-empty, the cluster-dep guard is also
                          relaxed for siblings present in the map (still
                          flags genuinely missing deps).

     :qn->callers       — optional {qn [caller-qn …]} overriding the KG callers
                          lookup that decides which forwarding aliases survive
                          (tests; a qn absent from the map keeps its alias).

   Under :alias-mode :def-private a moved form keeps a forwarding alias ONLY
   when a form remaining in its source file references it, or a caller
   outside the moved set still references the old qn
   (plan-alias/alias-needed?). An alias nobody uses is not emitted.

   Each moved form's attached (m/=> subj …)/(s/fdef subj …) schemas are
   carried into the target (appended) with their malli/spec require and
   stripped from source, inside the same transaction.

   Returns CartoPatch (data) or an {:error …} map on precondition failure."
  [{:keys [source-qns target-ns target-file source-file visibility alias-mode scope
           project-dir allow-method-forms skip-cluster-dep-guard? sibling-aliases
           qn->callers]
    :or {visibility :public alias-mode :def-private scope "hive-mcp"
         skip-cluster-dep-guard? false sibling-aliases {}}}]
  (cond
    (empty? source-qns)
    {:error "source-qns must be a non-empty vector of qualified names"}

    (str/blank? target-ns)
    {:error "target-ns is required"}

    :else
    (let [;; 1. Resolve each qn
          resolution (resolve-qns/resolve-all-qns source-qns scope
                                      :source-file source-file
                                      :allow-method-forms allow-method-forms
                                      :project-dir project-dir)]
      (if (:error resolution)
        resolution
        (let [resolved-forms (:resolved resolution)

              ;; 2. Derive target file
              project-dir (or project-dir (structural/guess-project-dir scope))
              target-file' (or target-file
                               (ns-refs/ns->file-path target-ns project-dir))

              ;; 3. Collect source files
              source-files (into #{} (map :file) resolved-forms)

              sibling-short-names (into #{}
                                        (keep (fn [[qn _]]
                                                (second (file-ops/parse-qn qn))))
                                        sibling-aliases)
              dep-issues (when-not skip-cluster-dep-guard?
                           (->> source-files
                                (mapcat #(plan-alias/missing-cluster-deps resolved-forms % source-qns))
                                (remove #(contains? sibling-short-names (:missing %)))
                                vec))]

          (if (seq dep-issues)
            {:error  :missing-cluster-deps
             :detail {:missing dep-issues
                      :hint    (str "Cluster references same-ns symbols not in source-qns. "
                                    "Add them to source-qns, or pass :skip-cluster-dep-guard? true "
                                    "if these are false positives (e.g. let-bound locals "
                                    "shadowing same-ns def names).")}}
            (let [qualify-results
                  (when (seq sibling-aliases)
                    (mapv (fn [rf]
                            (let [{:keys [form-text used-short-names]}
                                  (plan-alias/qualify-sibling-refs-in-form-text
                                    (:form-text rf) sibling-aliases)]
                              {:rf (assoc rf :form-text form-text)
                               :used used-short-names}))
                          resolved-forms))
                  resolved-forms (if qualify-results
                                   (mapv :rf qualify-results)
                                   resolved-forms)
                  used-sibling-short-names (if qualify-results
                                             (reduce into #{} (map :used qualify-results))
                                             #{})

                  own-ns-parts (into #{} (map #(first (file-ops/parse-qn %)) source-qns))
                  effective-source-file (or source-file
                                            (some :file resolved-forms))
                  source-ns-decl (ns-refs/parse-source-ns-decl effective-source-file)
                  base-reqs (->> resolved-forms
                                 (reduce (fn [acc {:keys [form-text]}]
                                           (into acc
                                                 (ns-refs/extract-ns-requires
                                                  form-text source-ns-decl)))
                                         #{})
                                 (remove (fn [{:keys [ns]}]
                                           (or (= ns target-ns)
                                               (contains? own-ns-parts ns))))
                                 (into #{}))
                  method-source-nses (into #{}
                                           (comp (filter :method-form?)
                                                 (map :qn)
                                                 (map #(first (file-ops/parse-qn %))))
                                           resolved-forms)
                  method-reqs (mapv (fn [ns] {:ns ns :as (ns-refs/derive-alias ns)})
                                    method-source-nses)
                  sibling-reqs (into #{}
                                     (keep (fn [[qn {:keys [ns as]}]]
                                             (let [short (second (file-ops/parse-qn qn))]
                                               (when (and (contains? used-sibling-short-names short)
                                                          (not= ns target-ns)
                                                          as)
                                                 {:ns ns :as as}))))
                                     sibling-aliases)
                  schema-source-texts (into {}
                                            (map (fn [f] [f (rescue nil (slurp f))]))
                                            source-files)
                  schema-carry (schema-carry-patches resolved-forms target-file' schema-source-texts
                                                        target-ns scope)
                  required-reqs (into (into (into base-reqs method-reqs) sibling-reqs)
                                      (:reqs schema-carry))

                  create-patch   (patch-build/build-create-file-patch target-file' target-ns required-reqs)
                  target-declare-patch (patch-build/build-target-declare-patch resolved-forms target-file')
                  insert-patches (patch-build/build-insert-patches resolved-forms target-file' visibility)
                  delete-patches (patch-build/build-delete-patches resolved-forms)
                  require-patches (patch-build/build-add-require-patches source-files target-ns)
                  ;; ONE predicate (plan-alias/alias-needed?) decides which
                  ;; moved forms keep a forwarding alias; the handler's
                  ;; orphaned-re-export waiver is read back off these same
                  ;; alias-def ops, so the two cannot disagree.
                  keep-alias?    (when (= alias-mode :def-private)
                                   (plan-alias/aliased-qns
                                    resolved-forms schema-source-texts
                                    (or qn->callers
                                        (alias-callers resolved-forms scope))))
                  aliased-forms  (filterv #(contains? keep-alias? (:qn %)) resolved-forms)
                  alias-patches  (when (= alias-mode :def-private)
                                   (patch-build/build-alias-def-patches aliased-forms target-ns))
                  source-declare-patches (when (and (= alias-mode :def-private)
                                                    (seq aliased-forms))
                                           (patch-build/build-source-declare-patches aliased-forms))]

              (log/debug "extract-namespace: composing patch for" (count source-qns)
                         "forms ->" target-ns "(" target-file' ")")

              (apply patch/concat-patch
                     (concat [create-patch target-declare-patch]
                             insert-patches
                             (:inserts schema-carry)
                             (:strips schema-carry)
                             ;; A sibling's contract is repointed where it
                             ;; lives, never relocated into the target, and
                             ;; gains the require that repoint now depends on.
                             (:repoints schema-carry)
                             (:sat-reqs schema-carry)
                             delete-patches
                             require-patches
                             (or source-declare-patches [])
                             (or alias-patches []))))))))))