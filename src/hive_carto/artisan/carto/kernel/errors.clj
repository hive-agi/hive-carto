;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.kernel.errors
  "Closed :carto/* error taxonomy for the carto-editing interceptor pipeline.

   Wraps the three cold-query paths (snippet query, hash-store query,
   enrich-budget fallback) in hive-dsl Result values so callers can
   distinguish between:

     :carto/budget-exhausted  — cold snippet/hash query beyond budget
     :carto/enrich-truncated  — :after phase beyond enrich-budget-ms
     :carto/query-failed      — vectordb exception
     :carto/no-carto          — file has no indexed snippets (information)
     :carto/write-conflict    — :expected-hash mismatch vs disk at :before time

   Results attach to pipeline values without breaking happy-path shapes:
   - Snippet seqs / hash maps keep their shape; a Result is attached as
     Clojure metadata on the returned coll under ::result.
   - carto-editing-status (MCP tool) surfaces the most recent observation
     per interceptor via the `last-results` atom, populated on the way out
     of each interceptor.

   Uses hive-dsl defadt for a closed sum type — the set of error tags is
   statically enforced at construction time.

   Relocated from `hive-carto.carto-editing.errors` (ARTISAN-T6-V2, errors
   slice); that namespace remains as a re-export shim over these vars."
  (:require [hive-dsl.adt :refer [defadt]]
            [hive-dsl.result :as result]
            [malli.core :as m]))

;; =============================================================================
;; Closed taxonomy (defadt)
;; =============================================================================

(defadt CartoError
  "Closed sum type for carto-editing pipeline failures and information.
   Variants are tag-only — associated context lives on the Result map."
  :carto/budget-exhausted
  :carto/enrich-truncated
  :carto/query-failed
  :carto/no-carto
  :carto/write-conflict)

(def ^:private tag-set
  "Closed set of valid :carto/* tags. Mirrors CartoError for fast membership."
  #{:carto/budget-exhausted
    :carto/enrich-truncated
    :carto/query-failed
    :carto/no-carto
    :carto/write-conflict})

(defn carto-tag?
  "True if tag is a member of the closed :carto/* taxonomy."
  [tag]
  (contains? tag-set tag))

;; =============================================================================
;; Constructors — wrap in hive-dsl Result
;; =============================================================================

(defn carto-err
  "Construct a Result err for a closed :carto/* tag.

   (carto-err :carto/budget-exhausted)
   (carto-err :carto/query-failed {:message \"...\"})

   Throws for unknown tags so the taxonomy stays closed."
  ([tag]
   (carto-err tag nil))
  ([tag data]
   (when-not (carto-tag? tag)
     (throw (ex-info (str "Unknown :carto/* error tag: " tag)
                     {:tag tag :valid tag-set})))
   (result/err tag (merge {:carto/tag tag} (or data {})))))

(defn carto-ok
  "Construct a Result ok. Pass-through for shaped pipeline values."
  [value]
  (result/ok value))

(defn store-result
  "The Result of a store read at `stage`: ok `value`, or :carto/query-failed
   when the store did not answer (`unanswered?`, e.g. a read past its
   deadline). An unanswered read returns empty rows, and an ok Result on
   those would report a cut-short read as an authoritative 'nothing found'."
  [unanswered? stage value]
  (if unanswered?
    (carto-err :carto/query-failed
               {:stage   stage
                :reason  :store-unanswered
                :message "the :carto store did not answer; the rows are incomplete"})
    (carto-ok value)))

(defn ok?
  "True if value is a hive-dsl Result ok."
  [r]
  (result/ok? r))

(defn err?
  "True if value is a hive-dsl Result err."
  [r]
  (result/err? r))

;; =============================================================================
;; Metadata attachment — keep happy-path shapes load-bearing
;; =============================================================================

(defn attach-result
  "Attach a Result as metadata under ::result on coll, preserving the coll's
   shape. If coll does not implement IObj (e.g. nil, primitives), returns
   coll unchanged. Consumers that care can read (::result (meta coll))."
  [coll result]
  (if (instance? clojure.lang.IObj coll)
    (with-meta coll (assoc (meta coll) ::result result))
    coll))

(defn result-of
  "Extract the attached Result metadata from coll, or nil if none."
  [coll]
  (when (instance? clojure.lang.IObj coll)
    (::result (meta coll))))

;; =============================================================================
;; Side-atom for MCP status surfacing
;; =============================================================================

(defonce last-results
  (atom {}))

(def ^:dynamic *run-results*
  "When bound to an atom holding a vector, `record-result!` also appends each
   [stage entry] pair to it. Bound by `capture-run-results`; nil otherwise."
  nil)

(defn record-result!
  "Record the most recent Result for an interceptor stage (e.g.
   :snippet-query, :hash-store, :enrich). Each entry is tagged with a
   wall-clock timestamp for status reporting. Inside `capture-run-results`
   the entry is also appended to that run's own log."
  [stage result]
  (let [entry {:result result
               :at     (System/currentTimeMillis)}]
    (when-let [log *run-results*]
      (swap! log conj [stage entry]))
    (swap! last-results assoc stage entry)))

(defn capture-run-results
  "Call `f` with a fresh per-run result log bound, and return
   {:value (f) :results [[stage {:result :at}] ...]} holding every Result
   recorded by this call, on this thread or on threads that convey its
   bindings (future, pmap, bound-fn). Exceptions from `f` propagate."
  [f]
  (let [log (atom [])
        v   (binding [*run-results* log] (f))]
    {:value v :results @log}))

(defn snapshot
  "Return an immutable snapshot of the last-results atom for status reporting."
  []
  @last-results)

(defn reset-last-results!
  "Clear the last-results atom. Test helper."
  []
  (reset! last-results {}))

(def ^:private CartoTag
  "One tag of the closed :carto/* taxonomy."
  (into [:enum] (sort tag-set)))

(def ^:private CartoOk
  "A hive-dsl ok Result."
  [:map [:ok :any]])

(def ^:private CartoErr
  "A Result err built by `carto-err`. :error and :carto/tag hold the tag
   unless the caller's data map carries its own :error or :carto/tag key,
   which wins (see the BUG note on the carto-err contract)."
  [:map [:error :any] [:carto/tag :any]])

(def ^:private CartoResult
  "Either Result arm."
  [:or CartoOk CartoErr])

(def ^:private ResultEntry
  "One recorded stage observation."
  [:map [:result :any] [:at :int]])

(m/=> carto-tag? [:=> [:cat :any] :boolean])

;; BUG (recorded, not fixed): `data` is merged OVER {:carto/tag tag} and then
;; handed to result/err, so a data map carrying :error or :carto/tag replaces
;; the tag: (carto-err :carto/no-carto {:error 1}) => {:error 1 ...}, which
;; escapes the closed taxonomy. The output schema states the current shape.
(m/=> carto-err [:function
                 [:=> [:cat CartoTag] CartoErr]
                 [:=> [:cat CartoTag [:maybe :map]] CartoErr]])

(m/=> carto-ok [:=> [:cat :any] CartoOk])

(m/=> store-result [:=> [:cat :any :any :any] CartoResult])

(m/=> ok? [:=> [:cat :any] :boolean])

(m/=> err? [:=> [:cat :any] :boolean])

(m/=> attach-result [:=> [:cat :any [:maybe CartoResult]] :any])

(m/=> result-of [:=> [:cat :any] [:maybe CartoResult]])

(m/=> record-result! [:=> [:cat :any :any] [:map-of :any ResultEntry]])

(m/=> capture-run-results
      [:=> [:cat [:fn {:gen/return (constantly :done)} ifn?]]
       [:map [:value :any] [:results [:vector [:tuple :any ResultEntry]]]]])

(m/=> snapshot [:=> [:cat] [:map-of :any ResultEntry]])

(m/=> reset-last-results! [:=> [:cat] [:map-of {:max 0} :any :any]])
