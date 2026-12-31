;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.dyn-dispatch
  "Dynamic-dispatch (multimethod) static-analysis detector — flags
   `defmulti` forms that dispatch over an open value space without a
   `:default` method, which causes runtime `IllegalArgumentException`s
   for any unrecognized dispatch value.

   The original ticket envisioned a
   *runtime overlay* — instrumenting multimethods at load time to
   sample real dispatch values and surface unhandled paths empirically.
   This implementation is the **static simplification**: enumerate
   every defmulti in scope, pair it with its sibling defmethod sites,
   and flag those lacking `:default`. Runtime instrumentation can land
   later as a layered overlay on top of these candidates.

   Algorithm
   ---------
   1. Enumerate every `defmulti` form in `:scope` via `cq/carto-search`.
   2. Enumerate every `defmethod` row, and bucket each under its MULTI's qn.
      Carto addresses a defmethod as `ns/name::dispatch-val`, so its qn is not
      the parent defmulti's — `defmethod-qn->parts` splits the two.
   3. For each defmethod, extract the dispatch value as its RAW SOURCE
      TEXT — strings such as :premium, :default, [:a :b], ::cmd/create —
      from the source read at the row's file/line, NOT by qn: resolving
      `ns/name::dispatch` by qn falls back to the defmulti. The dispatch
      TEXT the qn carries is kept alongside, so `:default` is still
      detectable when the source cannot be read.
   4. Emit one row per defmulti without a `:default` method.

   Confidence scoring
   ------------------
     0.7  — N >= 3 methods (active multimethod, real risk surface)
     0.5  — N <= 2 methods (might still be in early development)

   Output shape (per `core/register!` contract — 5 mandatory keys + 2 extras):
     {:qn :file :line :reason :confidence
      :method-count :methods}

   `:methods` is a vector of `{:dispatch-val :dispatch-text :line :file}` per
   sibling defmethod, useful for navigation and follow-up runtime overlay.
   `:dispatch-val` is the raw source text of the dispatch literal (a
   string), or nil when the defmethod source was unavailable/unparseable;
   `:dispatch-text` is the index's rendering of it, without a leading colon.

   Tolerates missing carto-store data: an empty scope yields `[]`."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.structural :as structural]
            [rewrite-clj.zip :as z]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.parse.meta :as shape-meta]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:private search-limit
  "Hard cap on per-form-type carto-search fetch."
  5000)

(def ^:private dispatch-separator
  "What carto's defmethod addressing puts between a multimethod's qualified
   name and the dispatch value one method is defined for."
  "::")

(defn defmethod-qn->parts
  "Split a carto defmethod qn into `[multi-qn dispatch-text]`.

   Carto addresses a defmethod as `ns/name::dispatch`, rendering the dispatch
   value WITHOUT its leading colon — `:default` arrives as \"default\" and
   `::poly/stub` as \"poly/stub\". Splits on the FIRST separator, so a dispatch
   value carrying its own `::` survives intact.

   A qn with no separator yields `[qn nil]`, so a row from an index predating
   this addressing still buckets under its multi instead of being dropped."
  [qn]
  (let [s (str qn)]
    (if-let [i (str/index-of s dispatch-separator)]
      [(subs s 0 i) (not-empty (subs s (+ i (count dispatch-separator))))]
      [s nil])))

;; =============================================================================
;; rewrite-clj helpers (pure)
;; =============================================================================

(defn- defmethod-dispatch-val
  "Given the source string of a `(defmethod multi-name dispatch-val [args] ...)`
   form, return the dispatch value as its RAW SOURCE TEXT (a string), or nil
   when `content` is blank/absent, unparseable, or carries no dispatch node.

   Precondition: `content` is a `defmethod` form — callers feed carto rows
   already classified as such.

   Contract: the returned text is verbatim source — an alias-qualified dispatch
   keyword such as ::cmd/create comes back as the string ::cmd/create, never as
   the sexpr rendering :??_cmd_??/create."
  [content]
  (when (and (string? content) (seq content))
    (rescue nil
      (some-> (z/of-string content)
              z/down
              (shape-meta/extract-dispatch-val :defmethod)))))

(defn default-method?
  "True when a defmethod row's dispatch value denotes `:default` — either the
   raw source text of `:default` (the shape `defmethod-dispatch-val` yields)
   or the `:default` keyword itself."
  [dispatch-val]
  (or (= :default dispatch-val)
      (= ":default" dispatch-val)))

(defn default-dispatch?
  "True when `method` is its multimethod's `:default` method.

   Decided from the SOURCE spelling when the method's source was readable, and
   otherwise from the dispatch text carto's `ns/name::dispatch` addressing
   carries — which renders `:default` as \"default\", with no leading colon. A
   method map carrying no :dispatch-text is judged exactly as before."
  [{:keys [dispatch-val dispatch-text]}]
  (or (default-method? dispatch-val)
      (= "default" dispatch-text)))

(defn has-default?
  "Pure predicate: true when at least one method in `methods` is the
   `:default` method.

   `methods` is a seq of maps `{:dispatch-val ... :line :file}`, optionally
   carrying the `:dispatch-text` carto's qn addressing supplies."
  [methods]
  (boolean (some default-dispatch? methods)))

(defn defmethod-arglist
  "Arg-vector of a `(defmethod multi-name dispatch-val [args] ...)` source
   string, as a vector of raw argument source strings; nil when `content` is
   blank/unparseable or carries no arg vector after the dispatch node.

   The vector is read POSITIONALLY (fourth child), never by tag-skipping: a
   vector dispatch value such as `[:a :b]` would otherwise be mistaken for the
   arg vector."
  [content]
  (when (and (string? content) (seq content))
    (rescue nil
      (let [loc (some-> (z/of-string content) z/down z/right z/right z/right)]
        (when (= :vector (some-> loc z/tag))
          (->> (z/down loc)
               (iterate z/right)
               (take-while some?)
               (mapv z/string)))))))

(defn arglist->arity
  "Arg-vector source tokens -> {:arity n :variadic? bool}. A `&` marker ends
   the fixed args: everything before it is counted, the method is variadic."
  [tokens]
  (let [ts  (vec tokens)
        amp (.indexOf ^java.util.List ts "&")]
    (if (neg? amp)
      {:arity (count ts) :variadic? false}
      {:arity amp :variadic? true})))

;; =============================================================================
;; Confidence scoring (pure)
;; =============================================================================

(defn score-multi
  "Confidence band per task spec:
     0.7 when N >= 3 (active multimethod, real risk)
     0.5 when N <= 2 (likely still in development)"
  [method-count]
  (if (>= method-count 3) 0.7 0.5))

;; =============================================================================
;; Pure candidate computation
;; =============================================================================

(defn- multi-reason
  [multi-qn n]
  (let [short-name (let [i (str/last-index-of multi-qn "/")]
                     (if i (subs multi-qn (inc i)) multi-qn))]
    (format "defmulti '%s' has %d method(s) but no :default — dispatching an unrecognized value will throw."
            short-name n)))

(defn multis->candidates
  "Pure helper: given a map `{multi-qn -> {:file :line :methods}}` where
   `:methods` is a vector of `{:dispatch-val :line :file [:arglist]}` entries,
   return a vector of canonical detector rows for every multi that
   *lacks* a `:default` method.

   When at least one sibling method carried an `:arglist`, the row also carries
   the multi's `:arity` + `:variadic?` — the shape a generated `:default`
   method must match. Rows whose siblings yielded no arg vector simply omit
   them.

   Coupling-free: callers can drive this from real carto data or from
   synthetic input in tests."
  [multis]
  (->> multis
       (keep
        (fn [[multi-qn {:keys [file line methods]}]]
          (let [methods' (or methods [])
                n        (count methods')]
            (when-not (has-default? methods')
              (let [shape (some-> (some :arglist methods') arglist->arity)]
                (cond-> {:qn           multi-qn
                         :file         file
                         :line         line
                         :reason       (multi-reason multi-qn n)
                         :confidence   (score-multi n)
                         :method-count n
                         :methods      (vec methods')}
                  shape (merge shape)))))))
       vec))

(defn qn->short-name
  "Unqualified tail of a `ns/name` qualified name."
  [qn]
  (let [i (str/last-index-of qn "/")]
    (if i (subs qn (inc i)) qn)))

(defn row->smell
  "Project a detector row to the `:multi-totality` :hive.formula/smell the
   rule-chain consumes. nil when the row carries no observed `:arity` — a
   `:default` method cannot be generated without the multi's call shape."
  [{:keys [qn file line arity variadic? method-count methods]}]
  (when (and (some? arity) (string? qn) (string? file))
    (cond-> {:kind          :multi-totality
             :qn            qn
             :file          file
             :multi-name    (qn->short-name qn)
             :arity         arity
             :variadic?     (boolean variadic?)
             :method-count  (or method-count 0)
             :dispatch-vals (vec (filter string? (map :dispatch-val methods)))}
      line (assoc :line line))))

;; =============================================================================
;; Carto bridges (each guards against missing carto data)
;; =============================================================================

(defn- search-form-type
  "carto-search rows for a single form-type, with error suppression."
  [form-type scope]
  (rescue []
    (cq/carto-search {:form-type form-type
                          :scope     scope
                          :limit     search-limit})))

(defn- list-defmultis
  "All `defmulti` rows in `scope`."
  [scope]
  (search-form-type "defmulti" scope))

(defn- list-defmethods
  "All `defmethod` rows in `scope`."
  [scope]
  (search-form-type "defmethod" scope))

(defn- defmethod-source
  "Verbatim source of the defmethod `row` addresses, read at its :file/:line,
   or nil.

   NOT by qn. `carto-source` resolves `ns/name::dispatch` by falling back to
   the bare `ns/name`, which is the DEFMULTI — so an arity parsed from it
   describes the wrong form, silently and for every method."
  [{:keys [file line]}]
  (rescue nil
    (when (and file line)
      (:form-str (structural/extract-form {:file file :line line})))))

(defn- defmethod-row->method
  "Augment a defmethod carto row with its `:dispatch-text`, `:dispatch-val`
   and `:arglist`.

   `:dispatch-text` comes from the qn — the index's own addressing, needing no
   IO and available even when the source cannot be read. `:dispatch-val` and
   `:arglist` are parsed from the method's source, which only the file/line
   read reaches."
  [{:keys [qn file line] :as row}]
  (let [[_ dispatch-text] (defmethod-qn->parts qn)
        content           (defmethod-source row)]
    {:dispatch-text dispatch-text
     :dispatch-val  (defmethod-dispatch-val content)
     :arglist       (defmethod-arglist content)
     :line          line
     :file          file}))

(defn- index-methods
  "Group defmethod rows by MULTI qn. Returns `{multi-qn [methods...]}`.

   Carto addresses a defmethod as `ns/name::dispatch-val`, so its qn is NOT
   the parent defmulti's. Bucketing by the raw :qn — which this did, on a
   comment asserting the two were the same — put every method in a bucket no
   defmulti ever looks up, and every multimethod in scope reported
   `:method-count 0`: a multi WITH a `:default` was indistinguishable from one
   without, which is the only distinction this detector exists to draw."
  [defmethod-rows]
  (reduce (fn [acc row]
            (update acc (first (defmethod-qn->parts (:qn row)))
                    (fnil conj [])
                    (defmethod-row->method row)))
          {}
          defmethod-rows))

(defn- build-multis-map
  "Combine defmulti rows + bucketed defmethod rows into the
   `multis->candidates` input shape."
  [defmulti-rows methods-by-qn]
  (into {}
        (map (fn [{:keys [qn file line]}]
               [qn {:file    file
                    :line    line
                    :methods (get methods-by-qn qn [])}]))
        defmulti-rows))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored: :scope (str, required). :limit/:min-confidence
   are applied post-hoc by the dispatcher."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (let [multis        (list-defmultis scope')
            methods       (list-defmethods scope')
            methods-by-qn (index-methods methods)
            multis-map    (build-multis-map multis methods-by-qn)]
        (multis->candidates multis-map)))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :dyn-dispatch
 {:name        "dyn-dispatch"
  :description (str "Flag `defmulti` forms whose sibling `defmethod` "
                    "sites do not include a `:default` method. "
                    "Dispatching an unrecognized value through such a "
                    "multimethod throws at runtime. Static simplification "
                    "of the originally-envisioned runtime overlay.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defmulti" "defmethod"}
                :relations           #{:depends-on}
                :params-keys         #{:scope}}})
