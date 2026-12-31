;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.mutants.core
  "Pure structural mutant generator: source text -> a hive-dsl Result of a
   vector of `Mutant` values, one per single-node rewrite an operator of the
   registry proposes.

   Contract: `mutants` takes the file text (or its `analyze-source` map) and
   {:file :operators :qn :limit :registry :binding-heads}, reads nothing and
   writes nothing, and answers (r/ok mutants) or (r/err
   :mutants/unknown-operator | :mutants/unparseable ...). Every returned
   mutant's :mutant/source reads back as Clojure, differs from the source in
   exactly one node, and its :mutant/form-source differs from the original
   form's text. The ns form and comment forms yield no mutants. `report`
   shapes a mutant vector as `MutantReport`."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.read-back :as read-back]
            [hive-carto.cartography.mutants.operators :as ops]
            [hive-carto.cartography.mutants.syntax :as sx]
            [hive-dsl.result :as r]
            [rewrite-clj.node :as n]
            [rewrite-clj.zip :as z]
            [hive-carto.cartography.form-qn :as form-qn]))

(def Mutant
  "Malli schema of one mutant value; every key is required."
  [:map
   [:mutant/id :string]
   [:mutant/operator :keyword]
   [:mutant/ns :symbol]
   [:mutant/qn :string]
   [:mutant/file [:maybe :string]]
   [:mutant/line pos-int?]
   [:mutant/col pos-int?]
   [:mutant/at-line pos-int?]
   [:mutant/at-col pos-int?]
   [:mutant/original :string]
   [:mutant/replacement :string]
   [:mutant/form-source :string]
   [:mutant/source :string]])

(def MutantReport
  "Malli schema of the `report` answer."
  [:map
   [:count nat-int?]
   [:total nat-int?]
   [:truncated? :boolean]
   [:by-operator [:map-of :keyword nat-int?]]
   [:mutants [:vector Mutant]]])

(defn- ns-name-of
  "Symbol named by the first `(ns ...)` among the top-level locs, or 'user."
  [tops]
  (or (some (fn [t]
              (when (= "ns" (sx/head-name t))
                (some-> (second (sx/elements t)) sx/unwrap-meta sx/token-symbol)))
            tops)
      'user))

(defn parse-source
  "Result of the position-tracking rewrite-clj root zipper of `source`;
   (r/err :mutants/unparseable {:message ...}) when it does not parse."
  [source]
  (r/try-effect* :mutants/unparseable
    (z/of-string* source {:track-position? true})))

(defn analyze-source
  "Result of the parsed form of the Clojure `source`, built once and reused:
   {:source text :root root-zipper :ns ns-symbol ('user without an ns form)
   :qns form-qn/top-level-qns map}. :mutants/unparseable when it does not
   parse."
  [source]
  (r/let-ok [root (parse-source source)]
    (r/ok {:source source
           :root   root
           :ns     (ns-name-of (sx/elements root))
           :qns    (form-qn/top-level-qns source)})))

(defn top-qn
  "Qualified name of top-level form loc `top`: its entry in `qns` (the
   `form-qn/top-level-qns` map of the file), prefixed `<ns-sym>/` when that
   entry is unqualified (a file without an ns form); else
   `<ns-sym>/<head>@<line>` for a form carto cannot address (a
   reader-conditional wrapped form, a bare expression). Always holds a slash."
  [qns ns-sym top]
  (if-let [qn (get qns (z/position top))]
    (if (str/includes? qn "/") qn (str ns-sym "/" qn))
    (let [line (first (z/position top))
          h    (sx/head-name (or (sx/clj-branch top) top))]
      (str ns-sym "/" (or h "form") "@" line))))

(defn- reads?
  "True when the source text reads with the read-back gate's reader."
  [text]
  (r/ok? (read-back/read-source text)))

(defn- mutable-top?
  "True for a top-level form that may carry mutants: not ns, comment, a
   quoted form, or a bare token."
  [top]
  (and (#{:list :reader-macro :meta :vector :map :set} (z/tag top))
       (not (contains? sx/skipped-heads (sx/head-name (or (sx/clj-branch top) top))))))

(defn- build-mutant
  "The Mutant for one {:target :node :at} edit proposed by operator `op-id`
   inside top-level form `top`, or nil when it is equivalent or does not read.
   :mutant/line and :mutant/col are the target's position, :mutant/at-line
   and :mutant/at-col the focus child's (the target's own when :at is
   absent); the id carries the focus position so it stays unique."
  [{:keys [ns-sym qn file]} op-id top {:keys [target node at]}]
  (let [edited          (z/replace target node)
        form-src        (z/string (sx/top-level-loc edited))
        [line col]      (z/position target)
        [at-line at-col] (z/position (or at target))]
    (when (and (not= form-src (z/string top)) (reads? form-src))
      {:mutant/id          (str qn "#" (name op-id) "@" at-line ":" at-col)
       :mutant/operator    op-id
       :mutant/ns          ns-sym
       :mutant/qn          qn
       :mutant/file        file
       :mutant/line        line
       :mutant/col         col
       :mutant/at-line     at-line
       :mutant/at-col      at-col
       :mutant/original    (z/string target)
       :mutant/replacement (n/string node)
       :mutant/form-source form-src
       :mutant/source      (z/root-string edited)})))

(defn- form-mutants
  "Mutants of one top-level form loc under the operator seq `operators`;
   `walk-opts` are `syntax/code-locs` options."
  [ctx walk-opts operators top]
  (for [loc   (sx/code-locs walk-opts top)
        op    operators
        :when ((:applies? op) loc)
        edit  ((:mutate op) loc)
        :let  [mt (build-mutant ctx (:id op) top edit)]
        :when mt]
    mt))

(defn select-operators
  "Result of the operator values of `registry` named by `names` (keywords or
   strings, a leading colon allowed), in registry order; every operator when
   `names` is empty. An unknown name is
   (r/err :mutants/unknown-operator {:message :unknown [...] :known [...]})."
  [registry names]
  (let [wanted  (set (map #(keyword (str/replace (name %) #"^:" "")) names))
        unknown (vec (remove registry wanted))]
    (if (seq unknown)
      (r/err :mutants/unknown-operator
             {:message (str "Unknown mutation operator(s): " (str/join ", " unknown))
              :unknown unknown
              :known   (vec (sort (keys registry)))})
      (r/ok (cond->> (vals registry) (seq wanted) (filter (comp wanted :id)))))))

(defn mutants
  "Result of the vector of Mutant values for `input`: Clojure source text,
   or the `analyze-source` map of it (so a caller that already parsed it does
   not parse again).

   Options: :file (recorded as :mutant/file), :operators (operator names; all
   when empty), :qn (only the top-level form with that qn, see `top-qn`; a
   bare name matches the part after the slash), :limit (max mutants, default
   unbounded), :registry (default `operators/registry`), :binding-heads
   (default `syntax/default-binding-heads`). Errors: :mutants/unknown-operator
   (see `select-operators`) and :mutants/unparseable."
  ([input] (mutants input {}))
  ([input {:keys [file operators qn limit registry binding-heads]
           :or {registry ops/registry binding-heads sx/default-binding-heads}}]
   (r/let-ok [chosen   (select-operators registry operators)
              analysis (if (string? input) (analyze-source input) (r/ok input))]
     (let [{:keys [root qns] ns-sym :ns} analysis
           wanted? (fn [fqn]
                     (or (nil? qn) (= qn fqn) (= qn (subs fqn (inc (str/index-of fqn "/"))))))
           all     (for [top   (sx/elements root)
                         :when (mutable-top? top)
                         :let  [fqn (top-qn qns ns-sym top)]
                         :when (wanted? fqn)
                         mt    (form-mutants {:ns-sym ns-sym :qn fqn :file file}
                                             {:binding-heads binding-heads}
                                             chosen top)]
                     mt)]
       (r/ok (vec (cond->> all limit (take limit))))))))

(defn report
  "{:count :total :truncated? :by-operator :mutants} for a mutant vector cut
   to at most `limit` (all when nil): :total counts every mutant, :count and
   :by-operator only those answered."
  ([ms] (report ms nil))
  ([ms limit]
   (let [kept (vec (cond->> ms limit (take limit)))]
     {:count       (count kept)
      :total       (count ms)
      :truncated?  (< (count kept) (count ms))
      :by-operator (frequencies (map :mutant/operator kept))
      :mutants     kept})))
