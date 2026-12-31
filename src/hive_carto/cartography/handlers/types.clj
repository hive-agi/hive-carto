(ns hive-carto.cartography.handlers.types
  "The `types` command: what is TYPED here, in whatever notation, and how far
   up the verification ladder the evidence goes.

   Boundary over `cartography.types.*`. The pure half normalizes candidates,
   folds the dialect chain and shapes the answer; this one runs the index
   query, reads the files, and wraps the envelope.

   TWO LEGS, because neither alone sees the whole picture:

     index   every indexed form in the scope, across every language. Cheap and
             cross-tier, but blind to any notation the scanner mints no entry
             for.
     source  the files those rows name, read and parsed here. Clojure tier
             only and costs a read per file, but it is the only leg that sees
             `t/ann`, `t/defalias` and a malli schema body.

   A READ. Nothing is indexed, written or evaluated."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.types.candidate :as cand]
            [hive-carto.cartography.types.dialects.all :as dialects]
            [hive-carto.cartography.types.query :as q]
            [hive-carto.cartography.types.registry :as registry]
            [hive-carto.cartography.verify.vocabulary :as vocab]
            [hive-dsl.result :as r]
            [hive-carto.cartography.lang.tier :as tier]
            [hive-carto.cartography.lang.ports :as lports]
            [hive-carto.cartography.verify.proofs :as proofs]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def clojure-langs
  "Langs whose files the SOURCE leg can read. `read-forms` is a Clojure
   reader; pointing it at a .ts file would return nothing and cost the read."
  #{"clj" "cljc" "cljs" "cljd" "cljel" "cljr" "bb" "cljrs" "cljw"})

(def default-max-files
  "Files the source leg will read before it stops and says so. A whole-repo
   `types` call would otherwise read every file in the project."
  400)

(defn read-source
  "Path -> file text, or nil when it cannot be read. Never throws."
  [path]
  (r/rescue nil (slurp (io/file path))))

(defn source-files
  "Index rows -> the distinct Clojure-tier files they name, in first-seen
   order. Pure."
  [rows]
  (into []
        (comp (keep :file)
              (filter #(contains? clojure-langs (cand/lang-of %)))
              (distinct))
        rows))

(defn foreign-files
  "Index rows -> the distinct files a FOREIGN tier claims, in first-seen
   order, each paired with its tier: `[[file tier] ...]`. `tier-fn` is
   `(fn [path] -> tier | nil)`.

   Clojure-tier files are excluded before the tier is asked, so a scope of
   Clojure costs no tier lookup at all."
  [tier-fn rows]
  (into []
        (comp (keep :file)
              (remove #(contains? clojure-langs (cand/lang-of %)))
              (distinct)
              (keep (fn [f] (when-let [t (tier-fn f)] [f t]))))
        rows))

(defn foreign-candidates
  "One foreign file's text -> candidates for every declaration its tier
   parses, each carrying the tier's Contract and provability judgement when
   the tier states them, and the proof artifact reference when `proof-index`
   (law-id -> artifact-ref) discharges the declaration's foreign law.

   A tier that cannot parse, or one without the evidence role, contributes
   nothing rather than a failure: this leg widens what `types` can see, and
   a language that cannot yet state types stands at the structural rung. The
   evidence calls are the one read per declaration this leg pays, so the
   dialect chain downstream stays free of I/O."
  ([tier file text]
   (foreign-candidates tier file text (proofs/index)))
  ([tier file text proof-index]
   (let [parsed (when (satisfies? lports/ILangParse tier)
                  (lports/parse-source tier text))
         decls  (when (and (map? parsed) (not (:error parsed))) (:decls parsed))
         ev?    (satisfies? lports/ILangEvidence tier)
         lang   (some-> (lports/language tier) name)]
     (into []
           (keep (fn [decl]
                   (let [c (when ev? (lports/contract-of tier decl))
                         c (when (and (map? c) (not (:error c))) c)
                         p (when (and ev? c) (lports/provable-of tier decl))
                         p (when (and (map? p) (not (:error p))) p)]
                     (-> (cand/decl->candidate {:file file :lang lang} decl c p)
                         (cand/with-proof proof-index)))))
           decls))))

(defn zero-answer
  "The extra keys an EMPTY answer carries. `rows` is the index leg's row count.

   A zero with no rows AT ALL is a statement about the index, not about the
   code, and must not be reported as \"this scope declares no types\"."
  [rows leg]
  (if (zero? rows)
    {:zero/reason :scope-not-indexed
     :hint (str "no type found, and the scope holds NO indexed form at all — "
                "so the zero is about the INDEX, not the code. Run "
                "`carto auto :scope <scope>`, then ask again.")}
    {:zero/reason :no-recognized-notation
     :hint (str "no type found, though the scope IS indexed. Either nothing "
                "here is written in a registered dialect, or the notation "
                "needs a dialect that is not installed — `carto types "
                ":dialect help` is not a thing; the installed chain is echoed "
                "as :dialects on every answer. "
                (when (= "index" leg)
                  (str "This ran the INDEX leg only: t/ann, t/defalias and "
                       "malli schema bodies are invisible to it. Re-ask with "
                       ":source \"both\".")))}))

(defn handle-types*
  "See `handle-types`. Injected: `search` (fn [opts] -> index rows), `slurp-fn`
   (fn [path] -> text|nil), `order-fn` (fn [] -> ladder order, ascending) and
   `tier-fn` (fn [path] -> foreign tier | nil). The four-argument arity asks
   the real tier chain."
  ([search slurp-fn order-fn params]
   (handle-types* search slurp-fn order-fn tier/tier-for-path params))
  ([search slurp-fn order-fn tier-fn params]
   (let [{:keys [scope qn ns-pattern dialect kind tier limit source max-files]}
         (common/normalize-params params)
         leg     (let [s (some-> source str str/trim str/lower-case)]
                   (if (contains? #{"index" "source" "both"} s) s "both"))
         cap     (or (when (int? max-files) max-files) default-max-files)
         ;; :locations? stays false — file/line are projected from the entry's
         ;; own tags, and the true path costs one file read PER ROW to recover
         ;; what the tags already carry.
         rows    (vec (r/rescue nil (search {:ns-pattern ns-pattern
                                             :scope      scope
                                             :limit      10000
                                             :locations? false})))
         files   (if (= "index" leg) [] (source-files rows))
         foreign (if (= "index" leg) [] (foreign-files tier-fn rows))
         ;; One read budget across both source legs, Clojure files first.
         capped  (vec (take cap files))
         fcapped (vec (take (max 0 (- cap (count capped))) foreign))
         ;; The proof index is read once per answer, never per declaration.
         proof-index (when (seq fcapped) (proofs/index))
         src     (when (seq capped)
                   (q/classify
                    (into []
                          (mapcat (fn [f]
                                    (if-let [text (slurp-fn f)]
                                      (cand/source->candidates {:file f} text)
                                      [])))
                          capped)
                    :source))
         fsrc    (when (seq fcapped)
                   (q/classify
                    (into []
                          (mapcat (fn [[f t]]
                                    (if-let [text (slurp-fn f)]
                                      (foreign-candidates t f text proof-index)
                                      [])))
                          fcapped)
                    :source))
         idx     (when (not= "source" leg)
                   (q/classify (mapv cand/row->candidate rows) :index))
         ;; Source first: it carries references and an accurate namespace that
         ;; an index row cannot supply, and `dedupe-facts` keeps the first.
         facts   (q/dedupe-facts (-> (vec (:facts src))
                                     (into (:facts fsrc))
                                     (into (:facts idx))))
         answer  (q/project facts
                            {:qn qn :ns-pattern ns-pattern :dialect dialect
                             :kind kind :tier tier :limit limit}
                            (order-fn))
         rejected (-> (vec (:rejected src)) (into (:rejected fsrc)) (into (:rejected idx)))]
     (common/text-result
      (cond-> (assoc answer
                     :command  "types"
                     :dialects (registry/registered)
                     :legs     {:leg                  leg
                                :index/rows           (count rows)
                                :source/files         (count capped)
                                :source/foreign-files (count fcapped)})
        (not (str/blank? scope))      (assoc :scope scope)
        (not (str/blank? qn))         (assoc :qn qn)
        (not (str/blank? ns-pattern)) (assoc :ns-pattern ns-pattern)
        (< (+ (count capped) (count fcapped)) (+ (count files) (count foreign)))
        (assoc :source/capped? true
               :source/files-available (+ (count files) (count foreign)))
        (seq rejected) (assoc :dialect/rejected (vec (distinct rejected)))
        (zero? (:count answer)) (merge (zero-answer (count rows) leg)))))))

(defn handle-types
  "What is TYPED in this scope, in any notation, and how far the static
   evidence climbs the verification ladder.

   Type and schema notations are an OPEN registry of dialects, not a fixed
   list. The installed chain is echoed as :dialects on every answer; adding a
   language is registering a dialect, never a core edit.

   Params:
     scope       project-id or absolute path (defaults to the cwd-derived scope)
     ns-pattern  namespace PREFIX
     qn          EXACT — matches a type's own qn OR the subject it constrains
     dialect     :malli | :clojure-spec | :typed-clojure | :ansatz |
                 :hive-schemas | :clojure-host | :polyglot | any registered id
     kind        :contract | :schema | :alias | :annotation | :protocol |
                 :record | :interface | :kernel | ...
     tier        :structural | :malli | :typed | :generative | :proof
     source      \"both\" (default) | \"index\" | \"source\"
     limit       cap on the LISTING; :count stays the full match count
     max-files   cap on files the source leg reads (default 400)

   Returns {:command :scope :count :by-dialect :by-kind :by-tier :ladder
            :dialects :legs :types [...]}.

   `:ladder` is the point of the command. It counts evidence per ladder rung
   and names the strongest rung reached, using the SAME tier vocabulary the
   CARTO-VERIFY certificate ladder uses. Its `:evidence/rung` is always
   :static-index: a contract that is WRITTEN is not a contract that HOLDS.
   Running the ladder is `carto formula`/`recipe`'s certificate, and that is a
   strictly stronger claim than anything here.

   The SOURCE leg is not an optimization to skip. `t/ann`, `t/defalias` and
   `(def S [:map ...])` produce no index entry at all, so an index-only answer
   reports a fully annotated namespace as untyped."
  [params]
  (dialects/install!)
  (handle-types* cq/carto-search read-source vocab/ladder-order params))
