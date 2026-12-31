;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.keyword-refs
  "Domain core for finding KEYWORD LITERALS, the peer of `cartography.refs`
   (which finds symbols).

   A keyword target is `:ns/name` or `:name`. Occurrences come from clj-kondo's
   `:keywords` analysis, which has already resolved `::kw` to the namespace it
   is written in and `::alias/kw` through that namespace's requires. So a match
   is a value comparison on (resolved ns, name), and text that only LOOKS like a
   keyword (inside a string or a comment) never reaches this layer.

   The kondo row vocabulary (:row :from :from-var :auto-resolved) is read only
   by `keyword-usage->hit`; everything past it speaks the hit shape below.

   Matching rules:
     - `:a/b` matches every keyword that resolves to ns `a`, name `b`.
     - `:b` matches only unqualified `:b`.
     - an auto-resolved keyword kondo could not resolve (unknown alias) never
       matches; when its name agrees with a qualified target it is returned in
       :unresolved so the caller sees a possible use instead of a silent miss."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; ============================================================================
;; Target
;; ============================================================================

(defn keyword-target?
  "True when a refs target string is spelled as a keyword (`:x`, `:a/b`, `::x`)."
  [s]
  (boolean (and (string? s)
                (str/starts-with? s ":")
                (seq (str/replace s #"^:+" "")))))

(defn parse-keyword-target
  "Split a keyword target string into {:ns str|nil :name str :auto-resolved? bool}.
   Splits on the FIRST slash after the colons, as the reader does for keywords.
   `:auto-resolved?` is true for a `::` spelling, which names no namespace until
   it is read inside one."
  [s]
  (let [auto? (str/starts-with? s "::")
        body  (str/replace s #"^:+" "")
        i     (.indexOf body "/")]
    (if (and (pos? i) (< (inc i) (count body)))
      {:ns (subs body 0 i) :name (subs body (inc i)) :auto-resolved? auto?}
      {:ns nil :name body :auto-resolved? auto?})))

;; ============================================================================
;; Occurrence projection (the only reader of clj-kondo row keys)
;; ============================================================================

(def ^:private unknown-ns
  "The :ns clj-kondo assigns to `::alias/kw` when `alias` is not required."
  :clj-kondo/unknown-namespace)

(defn- resolved-ns
  "String ns of a kondo keyword row, nil when unqualified or unresolvable."
  [row]
  (let [n (:ns row)]
    (when (and (some? n) (not= unknown-ns n))
      (str n))))

(defn keyword-usage->hit
  "Project one clj-kondo `:keywords` row into a :keyword-reference hit.

   :qn is the enclosing def `from/from-var`; a keyword outside any def is
   :top-level? with :qn the namespace. :keyword is the resolved spelling
   (`:a/b`), so `::b` in ns `a` reads as `:a/b`."
  [row]
  (let [ns-str   (resolved-ns row)
        from     (str (:from row))
        from-var (some-> (:from-var row) str not-empty)
        auto?    (true? (:auto-resolved row))]
    (cond-> {:kind    :keyword-reference
             :qn      (if from-var (str from "/" from-var) from)
             :file    (:filename row)
             :keyword (str ":" (when ns-str (str ns-str "/")) (:name row))
             :name    (str (:name row))}
      (some? (:row row))          (assoc :line (:row row))
      (some? (:col row))          (assoc :col (:col row))
      (nil? from-var)             (assoc :top-level? true)
      auto?                       (assoc :auto-resolved? true)
      (:alias row)                (assoc :alias (str (:alias row)))
      (= unknown-ns (:ns row))    (assoc :unresolved-alias? true))))

(defn keyword-matches?
  "Does a kondo keyword row resolve to exactly `target`?"
  [{:keys [ns name]} row]
  (and (= name (str (:name row)))
       (= ns (resolved-ns row))
       (not= unknown-ns (:ns row))))

(defn unresolved-candidate?
  "An auto-resolved row whose alias kondo could not resolve, sharing the
   qualified target's name: a possible use that cannot be confirmed."
  [{:keys [ns name]} row]
  (and (some? ns)
       (= unknown-ns (:ns row))
       (= name (str (:name row)))))

;; ============================================================================
;; Report
;; ============================================================================

(defn- normalize
  "Dedup by location (a .cljc site is reported once per dialect), then order."
  [hits]
  (->> hits
       (reduce (fn [[seen acc] h]
                 (let [k ((juxt :file :line :col) h)]
                   (if (contains? seen k) [seen acc] [(conj seen k) (conj acc h)])))
               [#{} []])
       second
       (sort-by (juxt :file :line :col))
       vec))

(defn keyword-report
  "The reference report for a keyword `target` over clj-kondo `:keywords` rows.

     {:target      {:ns :name :auto-resolved?}
      :references  [hit ...]   ; confirmed occurrences, deduped + sorted
      :unresolved  [hit ...]}  ; unknown-alias `::x/name` rows, never counted"
  [rows target]
  {:target     target
   :references (normalize (into [] (comp (filter #(keyword-matches? target %))
                                         (map keyword-usage->hit))
                                rows))
   :unresolved (normalize (into [] (comp (filter #(unresolved-candidate? target %))
                                         (map keyword-usage->hit))
                                rows))})

;; ============================================================================
;; Contracts
;; ============================================================================

(def KeywordTarget
  [:map {:closed true}
   [:ns [:maybe :string]]
   [:name :string]
   [:auto-resolved? :boolean]])

(def KeywordHit
  [:map {:closed true}
   [:kind [:= :keyword-reference]]
   [:qn :string]
   [:file [:maybe :string]]
   [:keyword :string]
   [:name :string]
   [:line {:optional true} :int]
   [:col {:optional true} :int]
   [:top-level? {:optional true} [:= true]]
   [:auto-resolved? {:optional true} [:= true]]
   [:alias {:optional true} :string]
   [:unresolved-alias? {:optional true} [:= true]]
   [:context {:optional true} :string]
   [:form-head {:optional true} :string]
   [:form-line {:optional true} :int]])

(def KeywordReport
  [:map {:closed true}
   [:target KeywordTarget]
   [:references [:vector KeywordHit]]
   [:unresolved [:vector KeywordHit]]])

(m/=> keyword-target? [:=> [:cat :any] :boolean])

(m/=> parse-keyword-target [:=> [:cat :string] KeywordTarget])

(m/=> keyword-usage->hit
  [:=> [:cat [:map
              [:name :any]
              [:from {:optional true} :any]
              [:from-var {:optional true} :any]
              [:ns {:optional true} :any]
              [:filename {:optional true} [:maybe :string]]
              [:row {:optional true} [:maybe :int]]
              [:col {:optional true} [:maybe :int]]
              [:alias {:optional true} :any]
              [:auto-resolved {:optional true} :any]]]
   KeywordHit])

(m/=> keyword-matches? [:=> [:cat KeywordTarget :map] :boolean])

(m/=> unresolved-candidate? [:=> [:cat KeywordTarget :map] :boolean])

(m/=> keyword-report [:=> [:cat [:sequential :map] KeywordTarget] KeywordReport])
