;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.struct-dup
  "Structural-duplicate detector: cluster top-level defns whose AST shape is
   identical modulo symbol names and literal values.

   Algorithm
   ---------
   1. Enumerate the defns `:scope` DEFINES via `scope-defs/project-defs`,
      restricted to `clustered-form-types`. That seam drops forms belonging to
      depended-on namespaces, DECLARATIONS (`ns`, `=>`), and vars no one wrote
      (a defrecord constructor, a defprotocol method) — none of which a DRY
      candidate can be made of.
   2. For each row, fetch source via `read-form-file` and parse the form
      with rewrite-clj into a Clojure value (`read-string`).
   3. Walk the form, replacing
        - symbols  -> :_sym
        - strings  -> :_str
        - numbers  -> :_num
        - regex literals -> :_re
      Other shape-bearing literals (keywords, booleans, nil, collection
      types) are preserved. The resulting structure is the form's shape.
   4. Hash the shape with `clojure.core/hash`. Cluster forms by hash.
   5. Each cluster of size >= 2 is a DRY candidate. Emit one canonical
      result row per cluster, anchored on the first member.

   Confidence band
   ---------------
     0.85 — cluster size >= 4   (strong DRY signal)
     0.7  — cluster size = 3
     0.55 — cluster size = 2    (review needed — may be coincidence)

   Output shape (per `core/register!` contract)
     {:qn :file :line :reason :confidence
      :duplicates [qn ...] :cluster-size n :shape-hash h}

   Carto failures (missing source, parse errors, empty scope) are
   tolerated — they yield `[]` rather than throwing."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.scope-defs :as scope-defs]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Pure helpers — shape extraction + clustering (no carto coupling)
;; =============================================================================

(defn shape-of
  "Return the structural shape of a Clojure form `x`.

   Replaces symbols with `:_sym`, strings with `:_str`, numbers with
   `:_num`, regex literals with `:_re`. Keywords, booleans, nil,
   and collection types (lists, vectors, maps, sets) are preserved verbatim. Recursive — uses
   `clojure.walk/postwalk` so nested structure is normalized too.

   Pure — independent of carto. Drives both the carto adapter and
   the unit-test suite."
  [x]
  (walk/postwalk
   (fn [n]
     (cond
       (symbol? n) :_sym
       (string? n) :_str
       (number? n) :_num
       (instance? java.util.regex.Pattern n) :_re
       :else       n))
   x))

(defn shape-hash
  "Stable hash of `(shape-of form)`. Distinct shapes hash to distinct
   integers with overwhelming probability — collisions are tolerated:
   a hash collision merely groups two structurally-different forms,
   which downstream review will reject."
  [form]
  (hash (shape-of form)))

(defn cluster-by-shape
  "Group `entries` by `(shape-hash (:form e))`. Returns a vector of
   `{:hash h :entries [...]}` clusters of size >= `min-size` (default 2),
   in deterministic hash-ascending order. `min-size` 1 keeps every shape.

   Each input entry must be a map carrying at least `:qn` and `:form`.
   Its other keys are propagated through to the cluster entries."
  ([entries] (cluster-by-shape entries 2))
  ([entries min-size]
   (->> entries
        (keep (fn [e]
                (when (and (map? e) (:form e) (:qn e))
                  (assoc e ::hash (shape-hash (:form e))))))
        (group-by ::hash)
        (filter (fn [[_ es]] (>= (count es) min-size)))
        (sort-by first)
        (mapv (fn [[h es]] {:hash h :entries (mapv #(dissoc % ::hash) es)})))))

(defn- score-cluster
  "Confidence band for a cluster of size `n`. See ns docstring; a
   singleton is no duplicate and scores 0.0."
  [n]
  (cond
    (>= n 4) 0.85
    (= n 3)  0.7
    (= n 2)  0.55
    :else    0.0))

(defn- cluster-reason
  "Build the human-readable :reason string for a cluster."
  [cluster-size other-qns]
  (if (< cluster-size 2)
    "No structural duplicate in scope."
    (let [shown (take 5 other-qns)
          more  (- (count other-qns) (count shown))
          tail  (when (pos? more) (str ", +" more " more"))]
      (str "Structurally similar to "
           (dec cluster-size)
           " other defns: "
           (str/join ", " shown)
           tail))))

(defn clusters->results
  "Convert clusters (output of `cluster-by-shape`) into canonical
   detector result rows. Pure — testable without carto.

   Each result row carries the five canonical keys plus
   `:duplicates`, `:duplicate-rows`, `:cluster-size`, `:shape-hash`.
   `:duplicates` is qns only; `:duplicate-rows` keeps every member's
   coordinates and body line count (`:qn :file :line :lines`), which is
   what an extract-the-common-form rewrite addresses."
  [clusters]
  (mapv
   (fn [{:keys [hash entries]}]
     (let [head      (first entries)
           rest-qns  (mapv :qn (rest entries))
           size      (count entries)]
       {:qn             (:qn head)
        :file           (:file head)
        :line           (:line head)
        :reason         (cluster-reason size rest-qns)
        :confidence     (score-cluster size)
        :duplicates     rest-qns
        :duplicate-rows (mapv #(select-keys % [:qn :file :line :lines]) entries)
        :cluster-size   size
        :shape-hash     hash}))
   clusters))

(def ^:private clustered-form-types
  "The form types this detector clusters. SINGLE SOURCE: it is both the filter
   `enumerate-rows` applies and the `:form-types` this detector DECLARES in its
   registration footprint, so the declaration cannot drift from the behaviour.

   `def`, `defmulti`, `defrecord` and `ns` are deliberately absent, because
   `shape-of` does not discriminate them. Two ns forms share a shape whenever
   two files require the same libs; two defmultis whenever they dispatch the
   same way; and a `def` whose body is one symbol, one string or one number
   shares a shape with EVERY other such def in the scope. Measured on hive-carto:
   admitting `def` yields 48 clusters over 357 of 775 defs, the largest being 96
   plain `(def alias target)` forms. None is a DRY candidate."
  #{"defn" "defn-"})

;; =============================================================================
;; Carto adapter — enumerate rows, fetch source, parse to forms
;; =============================================================================

(defn- enumerate-rows
  "The defns `scope` DEFINES, as carto rows. Empty vec on failure.

   Enumerates through `scope-defs/project-defs`, which drops the entries a
   duplicate-cluster cannot be made of: forms belonging to depended-on
   namespaces, DECLARATIONS (`ns`, `=>`), and vars no one wrote (a defrecord
   constructor, a defprotocol method) — then restricts what remains to
   `clustered-form-types`."
  [scope]
  (rescue []
    (scope-defs/project-defs scope {:form-types clustered-form-types})))

(defn- read-source
  "Verbatim source for a row, or nil on any failure. Delegates to the one
   definition of that (`cq/carto-source`) rather than keeping a private
   reader of its own."
  [{:keys [qn file]}]
  (when (and (string? qn) (string? file) (not (str/blank? file)))
    (cq/carto-source {:qn qn :file file})))

(defn- parse-form
  "Parse `src` (a Clojure form source string) into a value. Returns nil
   on any read error — a malformed form simply doesn't participate in
   clustering."
  [src]
  (when (string? src)
    (rescue nil
      (read-string src))))

(defn source->entry
  "Clustering entry for a carto `row` whose verbatim source is `src`:
   `{:qn :file :line :lines :form}`, where `:lines` is the number of source
   lines the form spans. nil when `src` is absent or does not read. Pure."
  [row src]
  (when-let [form (parse-form src)]
    {:qn    (:qn row)
     :file  (:file row)
     :line  (:line row)
     :lines (inc (count (re-seq #"\n" (str/trim src))))
     :form  form}))

(defn rows->entries
  "Hydrate carto rows into clustering entries by reading each row's source
   (`read-source`, file IO) and shaping it with `source->entry`. A row whose
   source cannot be read or parsed is skipped; never throws."
  [rows]
  (into [] (keep #(source->entry % (read-source %))) rows))

(defn scope-entries
  "Clustering entries (`source->entry` shape) for every defn `scope` DEFINES.
   Empty vec when the scope cannot be enumerated; never throws."
  [scope]
  (rows->entries (enumerate-rows scope)))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored: :scope (str, required); :min-size (int, default 2),
   the smallest cluster reported, where 1 also answers every singleton shape.
   :limit/:min-confidence are applied post-hoc by the dispatcher."
  [{:keys [scope min-size]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))
        min-n  (if (and (integer? min-size) (pos? min-size)) min-size 2)]
    (if-not scope'
      []
      (let [rows     (enumerate-rows scope')
            entries  (rows->entries rows)
            clusters (cluster-by-shape entries min-n)]
        (clusters->results clusters)))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :struct-dup
 {:name        "struct-dup"
  :description (str "Cluster top-level defns whose AST shape (modulo "
                    "symbol names + literal values) is identical. Each "
                    "cluster of size >= 2 is a DRY candidate. Confidence "
                    "scales with cluster size: >=4 => 0.85, =3 => 0.7, "
                    "=2 => 0.55. Carto failures yield [] not throws.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          clustered-form-types
                :relations           #{}
                :params-keys         #{:scope :min-size}}})
