;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.protocol-impl-gap
  "Protocol implementation-gap detector — flags concrete types that
   miss methods declared by the protocols they extend.

   Algorithm
   ---------
   1. Enumerate every `defprotocol` form in `:scope` via
      `cq/carto-search`. For each, fetch the form body via
      `cq/carto-source` (index snippet as fallback) and parse declared method names with
      rewrite-clj (top-level child lists shaped `(name [args] doc?)`).
   2. Enumerate every concrete impl form-type in `:scope`:
        deftype / defrecord / extend-type / extend-protocol.
   3. For each impl, query `cq/carto-implements` to collect the set
      of protocol-qns it links to.
   4. For each (protocol × impl) pair, parse the impl body the same
      way to collect implemented method names. Missing methods are
      `protocol-methods − impl-methods`.
   5. Emit one row per pair where missing > 0.

   Confidence scoring
   ------------------
     0.95 — missing ≥ half of declared methods (clear gap)
     0.80 — missing ≥ 1 method (any gap)
     0.00 — no missing methods (row dropped upstream)

   Output shape (per `core/register!` contract — 5 mandatory keys + 3 extras):
     {:qn :file :line :reason :confidence
      :protocol-qn :impl-qn :missing-methods}

   Tolerates missing carto-store data: an empty scope yields `[]`."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [rewrite-clj.zip :as z]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:private impl-form-types
  "Form-types whose bodies host protocol method implementations."
  ["deftype" "defrecord" "extend-type" "extend-protocol"])

(def ^:private declaration-form-types
  "Form-types whose bodies DECLARE method signatures rather than implement
   them — every sibling arg vector is a distinct arity."
  #{"defprotocol" "definterface"})

(def ^:private search-limit
  "Hard cap on per-form-type carto-search fetch."
  5000)

;; =============================================================================
;; rewrite-clj helpers
;; =============================================================================

(defn- safe-sexpr
  "z/sexpr that returns nil instead of throwing on reader-conditionals
   or other un-readable nodes."
  [zloc]
  (rescue nil
    (z/sexpr zloc)))

(defn- method-sig-of-list
  "If `list-zloc` is a `:list` shaped `(sym [args] ...)`, return
   `[method-name-string [arglist-source-string ...]]`. Otherwise nil.

   This single predicate uniformly captures method shapes across
   defprotocol, deftype, defrecord, extend-type, and extend-protocol
   bodies — the common element is `(method-name [args] body?)`.

   `declaration?` says whether the ENCLOSING form declares signatures
   (defprotocol/definterface) rather than implementing them. A declaration
   carries every arity as a sibling vector (`(-m [this] [this x] \"doc\")`)
   and all are returned; an implementation has exactly one arglist followed
   by a body, so only the leading vector is — a body that happens to be a
   vector is not an arity."
  ([list-zloc] (method-sig-of-list list-zloc false))
  ([list-zloc declaration?]
   (when (and list-zloc (= :list (z/tag list-zloc)))
     (when-let [head (z/down list-zloc)]
       (let [head-sym (when (= :token (z/tag head)) (safe-sexpr head))
             siblings (take-while some? (iterate z/right (z/right head)))
             vecs     (take-while #(= :vector (z/tag %)) siblings)]
         (when (and (symbol? head-sym) (seq vecs))
           [(name head-sym)
            (mapv z/string (if declaration? vecs [(first vecs)]))]))))))

(defn- extract-method-sigs
  "Walk the top-level children of the form encoded in `content` and return
   {method-name-string [arglist-source-string ...]} — one entry per method,
   one deduplicated arglist per declared arity, in source order.

   Only first-level children are considered, so method bodies (nested
   forms) cannot leak symbols into the result."
  [content]
  (if-not (and (string? content) (seq content))
    {}
    (rescue {}
      (let [zloc (z/of-string content)]
        (if-not zloc
          {}
          (let [head  (z/down zloc)
                decl? (contains? declaration-form-types
                                 (some-> head safe-sexpr str))]
            (update-vals
             (loop [child head
                    acc   {}]
               (if (nil? child)
                 acc
                 (recur (z/right child)
                        (if-let [[m args] (method-sig-of-list child decl?)]
                          (update acc m (fnil into []) args)
                          acc))))
             (comp vec distinct))))))))

(defn- extract-method-names
  "Set of method-name strings appearing as `(sym [args] ...)` first-level
   child lists of the form encoded in `content`."
  [content]
  (set (keys (extract-method-sigs content))))

;; =============================================================================
;; Carto bridges (each guards against missing carto data)
;; =============================================================================

(defn pick-source
  "Pure: choose the text to parse for a form from its two readings.

   `verbatim` is the on-disk source from `carto-source`; `snippet` is the
   index's :content. Verbatim wins whenever present. The snippet is only a
   fallback for a form that cannot be read from disk, and only when it is not
   elided: an elided snippet has no body, so parsing it reports every method
   missing (or none declared) instead of failing.

   Returns a string, or nil when neither reading is usable."
  [verbatim snippet]
  (cond
    (and (string? verbatim) (seq verbatim)) verbatim
    (and (string? snippet) (seq snippet)
         (not (cq/body-elided? snippet)))   snippet
    :else                                   nil))

(defn- index-snippet
  "The index's :content for `qn` in `scope`, or nil."
  [qn scope]
  (rescue nil
    (:content (first (cq/carto-definition {:qn qn :scope scope})))))

(defn- definition-content
  "Return the source content of `qn` in `scope`, or nil.

   Reads VERBATIM source through `carto-source`, the single definition of
   \"source of a qn\"; a defprotocol resolves there like any other form
. See `pick-source` for the fallback."
  [qn scope]
  (pick-source (rescue nil (cq/carto-source {:qn qn :scope scope}))
               (index-snippet qn scope)))

(defn- protocol-signatures
  "Method-name -> declared arglist source strings for protocol `qn` in
   `scope`. Empty map when the body is unreachable or unparseable."
  [qn scope]
  (extract-method-sigs (definition-content qn scope)))

(defn- impl-methods
  "Set of method-name strings provided by impl form `qn` in `scope`.

   Reads VERBATIM source. A defrecord/deftype carries its method bodies in the
   form's body, which the index snippet drops, so an index-backed read saw no
   methods at all and reported EVERY protocol method missing on every
   implementor — `3/3 missing` for a record implementing two of three. Falls
   back to the snippet when the form cannot be read from disk.

   `protocol-signatures` deliberately stays on the index: defprotocol bodies
   are not elided, and carto-source cannot resolve a defprotocol
.

   Update: that premise no longer holds. carto-source resolves a defprotocol,
   so `protocol-signatures` and this fn share `definition-content`, one source
   lever for both halves of the comparison."
  [qn scope]
  (extract-method-names (definition-content qn scope)))

(defn- protocols-implemented-by
  "Set of protocol-qn strings that `impl-qn` declares it implements."
  [impl-qn scope]
  (rescue #{}
    (->> (cq/carto-implements {:qn impl-qn :scope scope})
             (keep :protocol-qn)
             (into #{}))))

(defn- search-form-type
  "carto-search rows for a single form-type, with error suppression."
  [form-type scope]
  (rescue []
    (cq/carto-search {:form-type form-type
                          :scope     scope
                          :limit     search-limit})))

(defn- list-protocols
  "All `defprotocol` rows in `scope`."
  [scope]
  (search-form-type "defprotocol" scope))

(defn- list-impls
  "All concrete-impl rows (deftype/defrecord/extend-type/extend-protocol)
   in `scope`, deduplicated by :qn."
  [scope]
  (->> impl-form-types
       (mapcat (fn [t] (search-form-type t scope)))
       (group-by :qn)
       (map (comp first val))
       vec))

;; =============================================================================
;; Confidence scoring
;; =============================================================================

(defn- score
  "Confidence per task spec: 0.95 if missing ≥ half of methods,
   0.80 if missing ≥ 1, otherwise 0.0 (row will be dropped upstream)."
  [missing-count total]
  (cond
    (zero? missing-count)          0.0
    (zero? total)                  0.0
    (>= (* 2 missing-count) total) 0.95
    :else                          0.80))

;; =============================================================================
;; Row builder
;; =============================================================================

(defn- gap-reason
  [missing-count total impl-qn proto-qn missing-methods]
  (format "%d/%d %s missing on %s for protocol %s: %s"
          missing-count total
          (if (= 1 missing-count) "method" "methods")
          impl-qn
          proto-qn
          (str/join ", " (sort missing-methods))))

(defn- gap-row
  "Build a candidate row for an (impl × protocol) pair.

   Inputs:
     :proto-row       — carto-search hit for the protocol
     :impl-row        — carto-search hit for the impl
     :missing-methods — set of method-name strings missing from the impl
     :proto-methods   — set of method-name strings declared by protocol
     :proto-sigs      — {method-name [arglist-source ...]} declared by protocol

   Returns a row map when `:missing-methods` is non-empty, else nil. Beyond
   the canonical five the row carries the facts a generator binds from: the
   impl's and protocol's form-types and coordinates, the protocol's method
   count, and the missing methods' declared arglists."
  [{:keys [proto-row impl-row missing-methods proto-methods proto-sigs]}]
  (let [n     (count missing-methods)
        total (count proto-methods)]
    (when (pos? n)
      (cond-> {:qn                 (:qn impl-row)
               :file               (:file impl-row)
               :line               (:line impl-row)
               :reason             (gap-reason n total
                                               (:qn impl-row) (:qn proto-row)
                                               missing-methods)
               :confidence         (score n total)
               :protocol-qn        (:qn proto-row)
               :impl-qn            (:qn impl-row)
               :missing-methods    (vec (sort missing-methods))
               :method-count       total
               :missing-signatures (into (sorted-map)
                                         (keep (fn [m]
                                                 (when-let [a (seq (get proto-sigs m))]
                                                   [m (vec a)])))
                                         missing-methods)}
        (:type impl-row)  (assoc :impl-form-type (str (:type impl-row)))
        (:type proto-row) (assoc :protocol-form-type (str (:type proto-row)))
        (:file proto-row) (assoc :protocol-file (:file proto-row))
        (:line proto-row) (assoc :protocol-line (:line proto-row))))))

;; =============================================================================
;; Candidate computation
;; =============================================================================

(defn- candidates
  "Pure-ish core: given protocol + impl rows already enumerated, fetch
   bodies and per-impl `:implements` edges, then yield gap rows.

   Side-effects live in `definition-content` / `protocols-implemented-by`."
  [protocol-rows impl-rows scope]
  (let [proto-by-qn (into {} (map (juxt :qn identity)) protocol-rows)
        proto-sigs  (into {}
                          (map (fn [r] [(:qn r) (protocol-signatures (:qn r) scope)]))
                          protocol-rows)]
    (->> impl-rows
         (mapcat
          (fn [impl-row]
            (let [impl-qn       (:qn impl-row)
                  impl-meth     (impl-methods impl-qn scope)
                  linked-protos (protocols-implemented-by impl-qn scope)]
              (keep
               (fn [proto-qn]
                 (when-let [proto-row (get proto-by-qn proto-qn)]
                   (let [sigs    (get proto-sigs proto-qn {})
                         pm      (set (keys sigs))
                         missing (set/difference pm impl-meth)]
                     (gap-row {:proto-row       proto-row
                               :impl-row        impl-row
                               :missing-methods missing
                               :proto-methods   pm
                               :proto-sigs      sigs}))))
               linked-protos))))
         vec)))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn row->smell
  "Project a detector row to the `:protocol-impl-gap` :hive.formula/smell the
   rule-chain consumes. nil when the row carries no `:missing-signatures` — a
   method name alone cannot be generated into a stub, so a gap whose protocol
   body was unreachable is reported to a human but is not a candidate here.

   The row is coordinate-only: the impl form's `:source` is acquired later by
   `formulas.hydrate`."
  [{:keys [qn file line protocol-qn impl-form-type missing-signatures
           method-count]}]
  (when (and (string? qn) (string? file) (string? protocol-qn)
             (contains? (set impl-form-types) (str impl-form-type))
             (map? missing-signatures) (seq missing-signatures)
             (integer? method-count))
    (cond-> {:kind               :protocol-impl-gap
             :qn                 qn
             :file               file
             :protocol-qn        protocol-qn
             :impl-form-type     (str impl-form-type)
             :missing-signatures (into {} missing-signatures)
             :method-count       method-count}
      line (assoc :line line))))

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored: :scope (str, required), :limit, :min-confidence.
   The dispatcher applies :limit / :min-confidence post-hoc, so this
   run-fn only uses :scope to enumerate."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (let [protos (list-protocols scope')
            impls  (list-impls scope')]
        (candidates protos impls scope')))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :protocol-impl-gap
 {:name        "protocol-impl-gap"
  :description (str "Flag concrete types (deftype/defrecord/extend-type/"
                    "extend-protocol) that miss methods declared by the "
                    "protocols they implement (via :implements edges).")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defprotocol" "defrecord" "deftype"}
                :relations           #{:implements}
                :params-keys         #{:scope}}})
