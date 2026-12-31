;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.refs
  "Domain core for exact-symbol reference finding.

   Stratified into three layers, each speaking ONE vocabulary:

     1. Target + Occurrence  — the domain values. A `Target` is {:ns :name}
        (a plain map is a fine Clojure value object). An occurrence is a
        classified hit (:kind :reference | :definition) with a location.
     2. ReferenceSource      — the PORT (anti-corruption boundary). Occurrences
        come from *some* analyzer; the core never sees analyzer shapes. The
        clj-kondo vocabulary (:var-usages, :to, :from-var, :ns) is confined to
        the `KondoSource` adapter. A KG-backed adapter (unifying `carto callers`
        with `carto refs`) slots in here without touching the core.
     3. reference-report     — the domain service that assembles the aggregate
        (references / definitions / ambiguity) from any source.

   Why literal matching is trivial here: clj-kondo has already resolved every
   reference (alias/:refer/fully-qualified) to a canonical target ns + name, so
   an exact match is a value comparison. Unrelated same-named symbols (different
   ns) and docstring/comment mentions (never symbols) are excluded for free."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; ============================================================================
;; Layer 1 — Target (value object)
;; ============================================================================

(defn parse-target
  "Split a target symbol string into a Target {:ns str|nil :name str}. Accepts
   'some.ns/foo' (qualified) or bare 'foo' (:ns nil — matches any ns by name)."
  [target]
  (let [s (str target)
        i (.lastIndexOf s "/")]
    (if (and (pos? i) (< (inc i) (count s)))
      {:ns (subs s 0 i) :name (subs s (inc i))}
      {:ns nil :name s})))

(defn qualified?
  "A qualified target names its namespace; a bare target matches by name alone."
  [target]
  (some? (:ns target)))

(defn ->reference
  "Build a :reference occurrence value object from already-domain-typed fields.
   :qn :file :name :ref-to are required; :line :col :top-level? :alias :arity
   :confidence are attached only when present. The single factory both the live
   (KondoSource) and stored (KGSource) adapters emit through, so a hit has ONE
   shape regardless of which analyzer produced it."
  [{:keys [qn file line col name ref-to top-level? alias arity confidence]}]
  (cond-> {:qn qn :file file :name name :ref-to ref-to :kind :reference}
    (some? line)       (assoc :line line)
    (some? col)        (assoc :col col)
    top-level?         (assoc :top-level? true)
    alias              (assoc :alias alias)
    arity              (assoc :arity arity)
    (some? confidence) (assoc :confidence confidence)))

(defn ->definition
  "Build a :definition occurrence value object (a def site of the target).
   :qn :file are required; :line :col :private? :confidence attached only when
   present. Peer factory to `->reference` — same single-shape guarantee."
  [{:keys [qn file line col private? confidence]}]
  (cond-> {:qn qn :file file :kind :definition}
    (some? line)       (assoc :line line)
    (some? col)        (assoc :col col)
    (some? private?)   (assoc :private? private?)
    (some? confidence) (assoc :confidence confidence)))

;; ============================================================================
;; Layer 1 — Occurrence projection + matching (raw analyzer record -> domain hit)
;;
;; These bridge a specific analyzer's record into a domain hit; they are the
;; only place that reads clj-kondo field names, and they are used solely by the
;; KondoSource adapter below.
;; ============================================================================

(defn- non-blank-str
  "str a (possibly-symbol, possibly-nil) value, returning nil for nil/blank."
  [v]
  (let [s (some-> v str)]
    (when-not (str/blank? s) s)))

(defn entity-matches?
  "Does the (namespace, name) pair of a raw analyzer entity satisfy `target`?
   The single matching rule shared by references and definitions: names equal,
   and either the target is bare (:ns nil) or the namespaces equal."
  [{:keys [ns name]} entity-ns entity-name]
  (and (= name (str entity-name))
       (or (nil? ns) (= ns (str entity-ns)))))

(defn usage-qn
  "Enclosing-def qn of a var-usage: 'from-ns/from-var', or nil when the usage is
   top-level (no enclosing def — e.g. a :refer in the ns form)."
  [u]
  (when-let [from-var (non-blank-str (:from-var u))]
    (str (:from u) "/" from-var)))

(defn usage->hit
  "Project a matching var-usage into a :reference occurrence. :qn is the
   enclosing def that contains the reference (nil :from-var -> :top-level? true,
   :qn = the referencing ns)."
  [u]
  (let [q (usage-qn u)]
    (->reference {:qn         (or q (str (:from u)))
                  :file       (:filename u)
                  :line       (:row u)
                  :col        (:col u)
                  :name       (str (:name u))
                  :ref-to     (str (:to u))
                  :top-level? (nil? q)
                  :alias      (non-blank-str (:alias u))
                  :arity      (:arity u)})))

(defn def->hit
  "Project a var-definition into a :definition occurrence."
  [d]
  (->definition {:qn       (str (:ns d) "/" (:name d))
                 :file     (:filename d)
                 :line     (:row d)
                 :col      (:col d)
                 :private? (boolean (:private d))}))

;; ============================================================================
;; Layer 2 — ReferenceSource (port) + KondoSource (adapter / anti-corruption)
;; ============================================================================

(defprotocol ReferenceSource
  "Port: a source of symbol occurrences, independent of any specific analyzer.
   The anti-corruption boundary — `reference-report` depends on this, never on
   a concrete analyzer's data shape (Dependency Inversion). `KondoSource` is the
   live-analysis adapter; a KG-backed adapter over `carto callers` is the
   intended second implementation, converging carto's stored + live reference
   surfaces on one domain core."
  (references  [source target]
    "Reference occurrences (call / :refer sites) resolving to `target`.")
  (definitions [source target]
    "Definition occurrences of `target` (its own def sites)."))

(defrecord KondoSource [var-usages var-definitions]
  ReferenceSource
  (references [_ target]
    (into [] (comp (filter #(entity-matches? target (:to %) (:name %)))
                   (map usage->hit))
          var-usages))
  (definitions [_ target]
    (into [] (comp (filter #(entity-matches? target (:ns %) (:name %)))
                   (map def->hit))
          var-definitions)))

(defn kondo-source
  "Adapter: wrap a clj-kondo analysis map {:var-usages :var-definitions} as a
   ReferenceSource. The last point in the pipeline that knows it is clj-kondo."
  [{:keys [var-usages var-definitions]}]
  (->KondoSource (or var-usages []) (or var-definitions [])))

(defrecord CompositeSource [sources]
  ReferenceSource
  (references  [_ target] (into [] (mapcat #(references % target)) sources))
  (definitions [_ target] (into [] (mapcat #(definitions % target)) sources)))

(defn composite-source
  "A ReferenceSource that unions several sources (e.g. multiple scopes, or live
   + stored). `reference-report` over it dedups + sorts the union — the Composite
   over the port, so N analyzers read as one."
  [sources]
  (->CompositeSource (vec sources)))

;; ============================================================================
;; Layer 2 — Occurrence identity + ordering (analyzer-agnostic collection policy)
;; ============================================================================

(def ^:private location
  "Source-order key for any occurrence hit."
  (juxt :file :line :col))

(defmulti ^:private identity-key
  "Stable identity of an occurrence, for dedup. Collapses the duplicate hits
   clj-kondo emits per dialect for a single .cljc site. Open on :kind."
  :kind)
(defmethod identity-key :reference  [h] ((juxt :file :line :col :name :ref-to) h))
(defmethod identity-key :definition [h] ((juxt :file :line :col :qn) h))

(defn- distinct-by
  "Stable distinct: keep the first element for each (kf x)."
  [kf coll]
  (->> coll
       (reduce (fn [[seen acc] x]
                 (let [k (kf x)]
                   (if (contains? seen k) [seen acc] [(conj seen k) (conj acc x)])))
               [#{} []])
       second))

(defn- normalize
  "The single shape shared by every occurrence collection: dedup by domain
   identity, then order by source location."
  [occurrences]
  (->> occurrences
       (distinct-by identity-key)
       (sort-by location)
       vec))

;; ============================================================================
;; Layer 3 — reference-report (domain service) + find-references (entry point)
;; ============================================================================

(defn- ambiguity
  "The distinct namespaces a bare (unqualified) target resolved to — a hint that
   the query should be qualified. nil unless it genuinely spans >1 namespace."
  [target references]
  (when-not (qualified? target)
    (let [namespaces (vec (distinct (map :ref-to references)))]
      (when (> (count namespaces) 1) namespaces))))

(defn reference-report
  "Domain service: the reference / definition / ambiguity report for `target`
   drawn from any ReferenceSource.

     {:target      {:ns :name}
      :references   [hit ...]   ; resolved reference occurrences, deduped + sorted
      :definitions  [hit ...]   ; the target's own def site(s)
      :ambiguous-namespaces [ns ...]}  ; only when a bare target spans >1 ns"
  [source target]
  (let [refs (normalize (references source target))
        defs (normalize (definitions source target))
        amb  (ambiguity target refs)]
    (cond-> {:target      target
             :references  refs
             :definitions defs}
      amb (assoc :ambiguous-namespaces amb))))

(defn find-references
  "Find exact references to a symbol in a clj-kondo analysis. Adapts the
   analysis into a ReferenceSource, parses the target, and reports. See
   `reference-report` for the return shape."
  [analysis target]
  (reference-report (kondo-source analysis) (parse-target target)))

;; ============================================================================
;; Contracts (verify-ladder Rung 2). Protocol values stay opaque ([:fn]);
;; occurrence shapes are the domain value objects the factories guarantee.
;; ============================================================================

(def Target
  [:map [:ns [:maybe :string]] [:name :string]])

(def ReferenceHit
  [:map {:closed true}
   [:qn :string]
   [:file [:maybe :string]]
   [:name :string]
   [:ref-to :string]
   [:kind [:= :reference]]
   [:line {:optional true} :int]
   [:col {:optional true} :int]
   [:top-level? {:optional true} [:= true]]
   [:alias {:optional true} :string]
   [:arity {:optional true} :int]
   [:confidence {:optional true} number?]])

(def DefinitionHit
  [:map {:closed true}
   [:qn :string]
   [:file [:maybe :string]]
   [:kind [:= :definition]]
   [:line {:optional true} :int]
   [:col {:optional true} :int]
   [:private? {:optional true} :boolean]
   [:confidence {:optional true} number?]])

(def ReferenceReport
  [:map {:closed true}
   [:target Target]
   [:references [:vector ReferenceHit]]
   [:definitions [:vector DefinitionHit]]
   [:ambiguous-namespaces {:optional true} [:vector :string]]])

(def SourceInstance
  [:fn {:error/message "must satisfy ReferenceSource"
        :gen/schema :nil
        :gen/fmap (fn [_] (kondo-source {}))}
   #(satisfies? ReferenceSource %)])

(m/=> parse-target [:=> [:cat [:or :string :symbol :keyword]] Target])

(m/=> qualified? [:=> [:cat Target] :boolean])

(m/=> ->reference
  [:=> [:cat [:map
              [:qn :string]
              [:file [:maybe :string]]
              [:name :string]
              [:ref-to :string]
              [:line {:optional true} [:maybe :int]]
              [:col {:optional true} [:maybe :int]]
              [:top-level? {:optional true} [:maybe :boolean]]
              [:alias {:optional true} [:maybe :string]]
              [:arity {:optional true} [:maybe :int]]
              [:confidence {:optional true} [:maybe number?]]]]
   ReferenceHit])

(m/=> ->definition
  [:=> [:cat [:map
              [:qn :string]
              [:file [:maybe :string]]
              [:line {:optional true} [:maybe :int]]
              [:col {:optional true} [:maybe :int]]
              [:private? {:optional true} [:maybe :boolean]]
              [:confidence {:optional true} [:maybe number?]]]]
   DefinitionHit])

(m/=> entity-matches? [:=> [:cat Target :any :any] :boolean])

(m/=> usage-qn [:=> [:cat :map] [:maybe :string]])

(m/=> usage->hit
  [:=> [:cat [:map
              [:from :any]
              [:to :any]
              [:name :any]
              [:filename {:optional true} [:maybe :string]]
              [:row {:optional true} [:maybe :int]]
              [:col {:optional true} [:maybe :int]]
              [:from-var {:optional true} :any]
              [:alias {:optional true} :any]
              [:arity {:optional true} [:maybe :int]]]]
   ReferenceHit])

(m/=> def->hit
  [:=> [:cat [:map
              [:ns :any]
              [:name :any]
              [:filename {:optional true} [:maybe :string]]
              [:row {:optional true} [:maybe :int]]
              [:col {:optional true} [:maybe :int]]
              [:private {:optional true} :any]]]
   DefinitionHit])

(m/=> kondo-source [:=> [:cat :map] SourceInstance])

(m/=> composite-source [:=> [:cat [:sequential :any]] SourceInstance])

(m/=> reference-report [:=> [:cat SourceInstance Target] ReferenceReport])

(m/=> find-references [:=> [:cat :map [:or :string :symbol :keyword]] ReferenceReport])