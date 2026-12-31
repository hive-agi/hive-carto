;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.case-ladder
  "Case/cond-on-kind ladder detector — the smell the multi-dispatch
   blueprint formula refactors into an open `defmulti`. Flags a `defn`
   whose body switches on `(dispatch-key subject)` via `case`, where the
   branch constants are keywords (a closed :kind ladder that a new variant
   forces an edit to — the OCP violation).

   Unlike `:dyn-dispatch` (which flags an EXISTING multimethod missing a
   :default), this finds the pre-multimethod smell and carries enough to
   drive `formulas.rules/select` -> `formulas.plan/plan` with no hand-cut
   facts: dispatch-key, subject, the branch keys, arglist, and source.

   Emits detector-canonical rows (`:qn :file :line :reason :confidence`)
   plus the smell fields. `row->smell` projects a row to the closed
   :hive.formula/smell the rule-chain consumes.

   Confidence: 0.8 for >= 3 keyword branches (a real ladder), else 0.6.
   Tolerates missing carto data: an empty scope yields []."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p]
            [rewrite-clj.zip :as z]
            [hive-dsl.result :refer [rescue]]))

(def ^:private search-limit 5000)

;; =============================================================================
;; rewrite-clj parse (pure)
;; =============================================================================

(defn- safe-sexpr [zloc] (rescue nil (z/sexpr zloc)))

(defn- child-locs
  "All immediate child locs of a list loc, left to right."
  [list-loc]
  (->> (z/down list-loc)
       (iterate z/right)
       (take-while some?)))

(defn- arglist
  "First vector child of a `defn` form — its arglist — as a vector of symbols,
   or nil."
  [defn-loc]
  (some->> (child-locs defn-loc)
           (filter #(= :vector (z/tag %)))
           first
           safe-sexpr
           (filterv symbol?)))

(defn- kind-dispatch?
  "When `disp-loc` is a list `(KW SYM)` with KW keyword + SYM symbol, return
   {:dispatch-key KW :subject SYM}, else nil."
  [disp-loc]
  (let [s (safe-sexpr disp-loc)]
    (when (and (seq? s) (= 2 (count s))
               (keyword? (first s)) (symbol? (second s)))
      {:dispatch-key (first s) :subject (second s)})))

(defn- find-case
  "Locate the first `(case (KW SYM) ...)` loc in `defn-loc`'s subtree whose
   dispatch is a kind-dispatch. Returns {:case-loc :dispatch-key :subject} | nil."
  [defn-loc]
  (loop [loc defn-loc]
    (cond
      (or (nil? loc) (z/end? loc)) nil

      (and (= :list (z/tag loc))
           (let [head (z/down loc)]
             (and head (= 'case (safe-sexpr head)))))
      (let [disp (some-> (z/down loc) z/right)
            kd   (kind-dispatch? disp)]
        (if kd
          (assoc kd :case-loc loc)
          (recur (z/next loc))))

      :else (recur (z/next loc)))))

(defn- ladder-at
  "Pure: a zipper positioned on a `defn` form -> nil | smell-core map. The
   shared body of `parse-ladder` (string in) and the parse-once batch path
   (node in)."
  [root]
  (rescue nil
    (let [{:keys [case-loc dispatch-key subject]} (find-case root)]
      (when case-loc
        (let [branch-locs (->> (z/down case-loc) z/right z/right
                               (iterate z/right)
                               (take-while some?))
              n           (count branch-locs)
              has-default (odd? n)
              pairs       (partition 2 branch-locs)
              keys*       (map (comp safe-sexpr first) pairs)
              variant-keys (into [] (filter keyword?) keys*)]
          {:dispatch-key dispatch-key
           :subject      subject
           :variant-keys variant-keys
           :has-default? has-default
           :branch-count (count pairs)
           :args         (or (arglist root) [])})))))

(defn parse-ladder
  "Pure: `defn` source string -> nil (no kind-case) | a smell-core map
   {:dispatch-key :subject :variant-keys :has-default? :branch-count :args}.

   `:variant-keys` are the keyword branch constants; `:branch-count` is the
   number of key/expr pairs; `:has-default?` true when a trailing default
   branch is present (odd child count after the dispatch)."
  [source]
  (rescue nil (ladder-at (z/of-string source))))

(defn- zloc->requires
  "Pure: a zipper over a whole file (or ns form) -> [{:ns str :as str?}] for
   every :require spec. [] when there is no ns :require."
  [root]
  (let [find-list (fn [pred loc]
                    (loop [l loc]
                      (cond
                        (or (nil? l) (z/end? l)) nil
                        (and (= :list (z/tag l)) (pred (z/down l))) l
                        :else (recur (z/next l)))))
        ns-loc  (find-list #(= 'ns (safe-sexpr %)) root)
        req-loc (when ns-loc (find-list #(= :require (safe-sexpr %)) ns-loc))]
    (if-not req-loc
      []
      (->> (z/down req-loc) z/right (iterate z/right) (take-while some?)
           (keep (fn [spec-loc]
                   (let [s (safe-sexpr spec-loc)]
                     (cond
                       (symbol? s) {:ns (str s)}
                       (vector? s) (let [as (second (drop-while #(not= :as %) s))]
                                     (cond-> {:ns (str (first s))}
                                       as (assoc :as (str as))))))))
           vec))))

(defn ns-source->requires
  "Pure: a namespace form's source -> [{:ns str :as str?}] for every :require
   spec (aliased, bare, or :refer). Aliases are what harvested method bodies
   need to resolve. [] on any parse fault."
  [ns-source]
  (rescue [] (zloc->requires (z/of-string ns-source))))

(defn- file-requires
  "Effectful boundary: read `file` and parse its ns :require specs. [] on IO
   or parse fault."
  [file]
  (rescue []
    (ns-source->requires (slurp file))))

;; =============================================================================
;; Row assembly (pure)
;; =============================================================================

(defn- score [variant-keys]
  (if (>= (count variant-keys) 3) 0.8 0.6))

(defn- reason [qn ladder]
  (format "defn '%s' switches on (%s %s) via a %d-branch keyword `case` ladder — a closed :kind dispatch a new variant forces an edit to. Refactor to an open defmulti."
          qn (:dispatch-key ladder) (:subject ladder) (:branch-count ladder)))

(defn source->row
  "Pure: build a detector row from a defn `qn`/`file`/`line`/`source` (+ the
   containing ns's `requires`), or nil when the source has no kind-case ladder.
   `requires` ride into the smell so harvested method bodies keep their aliases."
  [{:keys [qn file line source requires]}]
  (when-let [ladder (parse-ladder source)]
    (merge {:kind        :case-ladder
            :qn          qn
            :file        file
            :line        line
            :reason      (reason qn ladder)
            :confidence  (score (:variant-keys ladder))
            :source      source}
           (when (seq requires) {:requires (vec requires)})
           ladder)))

(def ^:private smell-keys
  [:kind :qn :file :line :dispatch-key :subject :variant-keys
   :has-default? :branch-count :args :source :requires])

(defn row->smell
  "Project a detector row to the closed :hive.formula/smell the rule-chain
   consumes (drops :reason/:confidence, keeps the smell fields)."
  [row]
  (select-keys row smell-keys))

(defn row->adt-smell
  "Project a detector row to the closed `:adt-sum` smell, or nil unless the
   ladder is CLOSED: a trailing default branch makes the dispatch open, which
   is the multi-dispatch formula's smell (`row->smell`), not a sum type's."
  [row]
  (when (false? (:has-default? row))
    (assoc (select-keys row smell-keys) :kind :adt-sum)))

;; =============================================================================
;; Carto bridges (guard missing data)
;; =============================================================================

(defn- search-form-type [form-type scope]
  (rescue []
    (cq/carto-search {:form-type form-type :scope scope :limit search-limit})))

(defn- definition-content
  "Verbatim source of `qn`, read from disk.

   Not the index snippet: a keyword `case` ladder spans multiple lines by
   construction and the index drops multi-line bodies, so an index-backed
   read left this detector structurally unable to fire — its precondition
   and the elision's were the same condition."
  [qn scope]
  (rescue nil
    (cq/carto-source {:qn qn :scope scope})))

(defn- qn-name [qn]
  (let [s (str qn) i (str/last-index-of s "/")]
    (if i (subs s (inc i)) s)))

(defn- parsed-forms
  "Pure: file source -> {:forms [{:line :name :node}] :requires [...]}, from
   ONE rewrite-clj parse. `:node` is the top-level list node; its verbatim
   text and its ladder are derived from it on demand. nil on a parse fault."
  [source]
  (rescue nil
    (let [root-node (p/parse-string-all source)
          forms     (into []
                          (comp (filter #(= :list (n/tag %)))
                                (map (fn [node]
                                       (let [nm (some-> (z/of-node node) z/down z/right safe-sexpr)]
                                         {:line (:row (meta node))
                                          :name (when (symbol? nm) (name nm))
                                          :node node}))))
                          (n/children root-node))]
      {:forms    forms
       :requires (rescue [] (zloc->requires (z/of-node root-node)))})))

(defn- case-token?
  "Conservative prefilter over an already parsed form. A bare `case` head
   must contain this token, but a token in data or a non-head position may
   also pass: only find-case decides whether it is a ladder. Walking nodes
   avoids constructing zipper paths or reading every list head as a sexpr."
  [node]
  (boolean
   (some #(and (= :token (n/tag %)) (= "case" (n/string %)))
         (tree-seq n/inner? n/children node))))

(defn- form-node->row
  "Pure: the parse-once twin of `source->row`. Reject token-free nodes
   before constructing a zipper; render source only for a hit."
  [{:keys [qn file line node requires]}]
  (when (case-token? node)
    (when-let [ladder (rescue nil (ladder-at (z/of-node (n/forms-node [node]))))]
      (let [source (n/string node)]
        (merge {:kind :case-ladder :qn qn :file file :line line
                :reason (reason qn ladder)
                :confidence (score (:variant-keys ladder)) :source source}
               (when (seq requires) {:requires (vec requires)})
               ladder)))))

(defn file-source->rows
  "Pure: slice ONE file's source into detector rows for its indexed entries.
   A missing `case` substring rules out a ladder before parsing (comments,
   strings and longer symbols may pass; they cannot introduce false negatives).
   Otherwise parse once, derive requires and forms from that tree, and match
   each entry by line or, for stale index lines, by its defined name."
  [{:keys [file source entries]}]
  (if-not (and (string? source) (str/includes? source "case"))
    []
    (let [{:keys [forms requires]} (parsed-forms source)
          by-line (into {} (map (juxt :line identity)) forms)
          by-name (group-by :name forms)]
      (into []
            (keep (fn [{:keys [qn line]}]
                    (when-let [form (or (get by-line line)
                                        (first (get by-name (qn-name qn))))]
                      (form-node->row {:qn qn :file file
                                       :line (or line (:line form))
                                       :node (:node form) :requires requires}))))
            entries))))

(defn entries->rows
  "Group index `entries` by :file and read each file ONCE through
   `read-source` (the source port: file -> string | nil), slicing every defn
   from that one read with `file-source->rows`. Pure when `read-source` and
   `fallback` are.

   Entries are de-duplicated by :qn. Entries with no :file go through
   `fallback` (entry -> row | nil), one call each."
  [read-source fallback entries]
  (let [entries' (vals (into {} (map (juxt :qn identity)) entries))
        {with-file true without-file false} (group-by (comp boolean :file) entries')]
    (into (into []
                (mapcat (fn [[file es]]
                          (file-source->rows {:file    file
                                              :source  (read-source file)
                                              :entries es})))
                (sort-by key (group-by :file with-file)))
          (keep fallback)
          without-file)))

(defn- disk-source
  "Effectful source port: the file's text, or nil on IO fault."
  [file]
  (rescue nil (slurp file)))

(defn run-fn
  "Detector entry-point. Enumerate `defn`/`defn-` in :scope, read each file
   once, parse every defn for a kind-case ladder, emit a row per hit with
   the ns's requires attached. See ns docstring.

   Entries the index gave no :file fall back to a per-qn `definition-content`
   read (no requires attached)."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (entries->rows
       disk-source
       (fn [{:keys [qn line]}]
         (when-let [content (definition-content qn scope')]
           (source->row {:qn qn :file nil :line line :source content})))
       (concat (search-form-type "defn" scope')
               (search-form-type "defn-" scope'))))))

(defn rows->adt-rows
  "Pure: the CLOSED ladders among case-ladder `rows`, re-kinded as `:adt-sum`
   detector rows (canonical :qn :file :line :reason :confidence kept, reason
   rewritten for the sum-type refactor). A row with a default branch is open
   dispatch and stays the multi-dispatch formula's alone. Each output row
   projects through `row->adt-smell`."
  [rows]
  (into []
        (keep (fn [row]
                (when (false? (:has-default? row))
                  (assoc row
                         :kind :adt-sum
                         :reason (format "defn '%s' switches on (%s %s) via a %d-branch keyword `case` ladder with no default: a closed sum. Refactor to a hive-dsl defadt + adt-case."
                                         (:qn row) (:dispatch-key row) (:subject row)
                                         (:branch-count row))))))
        rows))

(defn adt-run-fn
  "Detector entry-point for `:adt-sum`: the case-ladder scan of :scope, kept
   to closed ladders (`rows->adt-rows`)."
  [params]
  (rows->adt-rows (run-fn params)))

;; =============================================================================
;; Registration
;; =============================================================================

(core/register!
 :case-ladder
 {:name        "case-ladder"
  :description (str "Flag `defn` forms that switch on `(dispatch-key subject)` "
                    "via a keyword `case` ladder — the closed :kind dispatch "
                    "the multi-dispatch formula refactors into an open "
                    "defmulti. Carries dispatch-key/variants/args/source to "
                    "drive formulas.rules/select with no hand-cut facts.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "defn-"}
                :relations           #{}
                :params-keys         #{:scope}}})

(core/register!
 :adt-sum
 {:name        "adt-sum"
  :description (str "Flag `defn` forms whose keyword `case` ladder over "
                    "`(dispatch-key subject)` has NO default branch: a closed "
                    "sum the adt-sum formula turns into a hive-dsl `defadt` "
                    "+ `adt-case`. Rows project through "
                    "case-ladder/row->adt-smell to the :adt-sum smell.")
  :run-fn      #'adt-run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "defn-"}
                :relations           #{}
                :params-keys         #{:scope}}})