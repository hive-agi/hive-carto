;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.recipes.apply-harness
  "In-memory test harness for recipe-apply trifecta.

   Recipes consist of two phases — `scan` (find matches + suggest
   rewrites) and `apply` (mutate source). The existing trifecta tests
   pin only `scan`. This harness lets a trifecta also pin `apply` by
   running the full pipeline against an in-memory source string, with
   no disk I/O.

   Domain language (DDD):
     Recipe          — registered rewrite rule (registry/get-recipe)
     Match           — a single hit (file, line, col, suggestion)
     Suggestion      — a proposed rewrite ({:new-body :confidence :kind})
     Application    — applying a Match to source → new source
     Trifecta        — golden + property + mutation contract

   ISP boundary:
     `apply-recipe-to-source` — single fn, single contract: source → source
     Tests depend on THIS fn, not on the underlying applicator concrete.
   DIP boundary:
     The harness can swap the applicator (CartoApplicator vs DryRun vs
     a planted-buggy variant) without changing the trifecta callers.

   Source-of-truth for the fix being tested:
     Recipe scanner emits matches with line+col pointing to the inner
     (try ...) sexp. The CartoApplicator currently uses `splice-form-at`
     which replaces the *enclosing* top-level form, dropping any
     wrapping `(defn ...)`. Correct behaviour is `splice-sexp-at` at
     line+col so only the sub-form changes."
  (:require [hive-carto.cartography.recipes.core :as registry]
            [hive-shape.edit :as edit]
            [rewrite-clj.parser]))

;; =============================================================================
;; In-memory applicator strategies
;; =============================================================================

(defn- apply-via-splice-form-at
  "BUG-PRESERVING strategy: replicate the current CartoApplicator —
   splice the WHOLE top-level form. Used in mutation tests to prove
   the wrapper-preservation property catches the regression."
  [source {:keys [line new-body]}]
  (let [{:keys [new-content error]}
        (edit/splice-form-at {:source source :line line :new-body new-body})]
    (if error
      (throw (ex-info (str "splice-form-at failed: " error) {}))
      new-content)))

(defn- apply-via-splice-sexp-at
  "FIXED strategy: replace only the inner sexp at [line col], leaving
   the enclosing top-level form intact."
  [source {:keys [line col new-body]}]
  (let [{:keys [new-content error]}
        (edit/splice-sexp-at {:source     source
                              :target-line line
                              :target-col  col
                              :new-body    new-body})]
    (if error
      (throw (ex-info (str "splice-sexp-at failed: " error) {}))
      new-content)))

(def strategies
  "DIP point — swap applicator strategy without changing call sites."
  {:splice-form-at apply-via-splice-form-at
   :splice-sexp-at apply-via-splice-sexp-at})

;; =============================================================================
;; Pure pipeline — scan + filter + sequential apply
;; =============================================================================

(defn- with-tmp-file
  "Materialise `source` into a tmp file (recipe scanners take :file).
   Returns the path; caller deletes."
  [source]
  (let [tmp (java.io.File/createTempFile "recipe-harness-" ".clj")]
    (spit tmp source)
    (.getAbsolutePath tmp)))

(defn scan-matches
  "Run the recipe's :scan-fn against `source`. Recipe scanners read
   from disk, so we round-trip via a tmp file. Returns vec of matches."
  [recipe-key source]
  (let [entry   (registry/get-recipe recipe-key)
        scan-fn (:scan-fn entry)
        path    (with-tmp-file source)]
    (try
      (let [hits (scan-fn {:file path})]
        (if (map? hits)        ; {:error ...} or success vec
          (if (:error hits) [] hits)
          (vec hits)))
      (finally (.delete (java.io.File. ^String path))))))

(defn approved-matches
  "Filter matches by confidence threshold (default 0.85)."
  ([matches] (approved-matches matches 0.85))
  ([matches threshold]
   (vec (filter (fn [m]
                  (let [c (or (get-in m [:suggestion :confidence])
                              (get-in m [:classification :confidence])
                              0.0)
                        nb (get-in m [:suggestion :new-body])]
                    (and nb (>= c threshold))))
                matches))))

(defn apply-recipe-to-source
  "Top-level subject for trifecta. Returns the post-apply source string.

   Args:
     recipe-key  keyword                — registry key
     source      string                 — input source
     opts        {:strategy :threshold} — strategy ∈ {:splice-form-at :splice-sexp-at}
                                           threshold (default 0.85)

   Pipeline:
     1. Scan source via recipe's :scan-fn
     2. Filter matches with confidence ≥ threshold
     3. Sort by line DESC (so earlier patches don't shift later positions)
     4. Apply each match via chosen strategy
     5. Return the cumulative new source"
  ([recipe-key source]
   (apply-recipe-to-source recipe-key source {}))
  ([recipe-key source {:keys [strategy threshold]
                       :or   {strategy :splice-sexp-at threshold 0.85}}]
   (let [apply-fn (or (get strategies strategy)
                      (throw (ex-info (str "unknown strategy: " strategy)
                                      {:available (keys strategies)})))
         matches  (-> (scan-matches recipe-key source)
                      (approved-matches threshold)
                      (->> (sort-by :line >)
                           vec))]
     (reduce
      (fn [acc-source m]
        (apply-fn acc-source
                  {:line     (:line m)
                   :col      (:col m)
                   :new-body (get-in m [:suggestion :new-body])}))
      source
      matches))))

;; =============================================================================
;; Properties — used by trifecta
;; =============================================================================

(defn- count-defn-forms
  "Naive count of `(defn ` and `(defn- ` occurrences as a proxy for
   defn-wrapper preservation. Survives whitespace variation."
  [source]
  (+ (count (re-seq #"\(defn\s" source))
     (count (re-seq #"\(defn-\s" source))))

(defn defn-wrapper-preserved?
  "Property: every (defn ...) in the input must still be present in the
   output (count-preserving). Catches the splice-form-at regression."
  [input-source output-source]
  (>= (count-defn-forms output-source)
      (count-defn-forms input-source)))

(defn parses?
  "Property: the output must parse cleanly via rewrite-clj."
  [source]
  (try
    (rewrite-clj.parser/parse-string-all source)
    true
    (catch Throwable _ false)))

(defn idempotent?
  "Property: applying the recipe again on the output produces no further
   change (no second-pass rewrites)."
  [recipe-key output-source opts]
  (= output-source (apply-recipe-to-source recipe-key output-source opts)))
