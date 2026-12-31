;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.foreign-rewrite
  "The structural rewrite on a foreign tier.

   `:pattern` and `:to` are snippets in the tier's OWN language with `__x`
   placeholders. The tier reads each as form data with holes (`ILangPattern`);
   every selected declaration is read as form data (`ILangParse`), unified and
   substituted bottom-up by hive-shape's language-neutral `lang.unify`, and
   the ones that changed are rendered back (`ILangRender`) and landed as ONE
   transaction through `handlers.foreign-tx`, with its formatter, module and
   isomorphism gates.

   Selection: `:qn` (one declaration), `:paths` (files or directories the
   tier claims), `:in-file` (a basename glob such as \"*.go\") and `:lang`
   (every file of that language under the scope). The tier is the one the
   selection names; a request that names none answers nil and the Clojure
   rewrite keeps its behaviour."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [hive-carto.carto-editing.foreign-form :as foreign]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common :refer [text-result error-result]]
            [hive-carto.cartography.handlers.foreign-ops :as fo]
            [hive-carto.cartography.handlers.foreign-tx :as ftx]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.schema :as ls]
            [hive-carto.cartography.lang.tier :as tier]
            [hive-shape.lang.unify :as unify]))

;; =============================================================================
;; Selection
;; =============================================================================

(def ^:dynamic *tiers*
  "The foreign tiers a request may name. Holds a fn answering the tier
   values, read at CALL time; a test binds one answering its double."
  (fn [] (tier/all-tiers)))

(defn- tier-for-lang
  [lang]
  (let [k (keyword (name (if (string? lang) (str/replace lang #"^:" "") lang)))]
    (some #(when (= k (ports/language %)) %) (*tiers*))))

(defn- tier-for-paths
  [paths]
  (some (fn [p]
          (when-let [ext (tier/extension p)]
            (some #(when (ports/claims-extension? % ext) %) (*tiers*))))
        paths))

(defn- resolve-tier
  "The tier the request names: by `:lang`, by a foreign `:qn`, or by the
   first of `:paths` some tier claims."
  [{:keys [lang qn function paths]} pid]
  (or (when lang (tier-for-lang lang))
      (when-let [q (or qn function)]
        (when (string? q) (:tier (fo/*locate* q pid))))
      (when (sequential? paths) (tier-for-paths paths))))

(defn- glob->re
  [g]
  (re-pattern (str "^" (-> g (str/replace "." "\\.") (str/replace "*" ".*")) "$")))

(defn- under?
  [root p abs]
  (let [p (if (str/starts-with? p "/") p (str root "/" p))
        p (str/replace p #"/+$" "")]
    (or (= p abs) (str/starts-with? abs (str p "/")))))

(defn- selected?
  [{:keys [paths in-file]} root rel-file]
  (let [abs  (str root "/" rel-file)
        base (subs rel-file (inc (or (str/last-index-of rel-file "/") -1)))]
    (and (or (not (sequential? paths)) (empty? paths) (some #(under? root % abs) paths))
         (or (not (string? in-file)) (str/blank? in-file) (some? (re-matches (glob->re in-file) base))))))

(defn- targets-of
  "{qn ForeignTarget} for every declaration of the tier's module the
   selection keeps, read off the tier's own index."
  [tier root params]
  (let [answer (ports/index-module tier root {})]
    (if (ls/failure? answer)
      answer
      (into {}
            (for [n (:nodes answer) :when (selected? params root (:file n))]
              [(:id n) {:qn (:id n) :file (str root "/" (:file n))
                        :line (:line n) :end-line (:end-line n) :tier tier}])))))

;; =============================================================================
;; The rewrite
;; =============================================================================

(defn- rewrite-target
  "One declaration -> an op when the rule changed it, `{:unparsed qn}` when
   the tier could not read it as form data, nil when nothing matched."
  [tier rule sources {:keys [qn file line end-line]}]
  (let [r (foreign/read-declaration tier (get sources file) line end-line)]
    (cond
      (ls/failure? r)    {:unparsed qn :reason (:reason r)}
      (nil? (:form-data r)) {:unparsed qn :reason (or (:parse-error r) :no-parser)}
      :else
      (let [{:keys [data hits]} (unify/rewrite [rule] (:form-data r))]
        (when (pos? hits)
          (let [text (ports/render-node tier data)]
            (if (ls/failure? text)
              {:unparsed qn :reason (:reason text)}
              {:op :write-form :qn qn :new-body text :hits hits})))))))

(defn rewrite
  "Rewrite every selected declaration of a foreign tier, or nil when the
   request names no foreign tier."
  [{:keys [pattern to scope qn function preview?] :as params}]
  (let [pid (config/resolve-scope-or-pwd scope)]
    (when-let [t (and (string? pattern) (string? to) (resolve-tier params pid))]
      (let [root (ftx/*root-of* pid)]
        (cond
          (not (satisfies? ports/ILangPattern t))
          (error-result (str "rewrite (" (name (ports/language t)) "): the tier cannot read a pattern"))

          (not (string? root))
          (error-result (str "rewrite: no project directory for " pid))

          :else
          (let [p (ports/pattern-of t pattern {})
                s (ports/pattern-of t to {})]
            (cond
              (ls/failure? p) (error-result (str "rewrite (" (name (ports/language t)) "): pattern: " (:error p)) {:reason (:reason p)})
              (ls/failure? s) (error-result (str "rewrite (" (name (ports/language t)) "): to: " (:error s)) {:reason (:reason s)})

              (seq (set/difference (:holes s) (:holes p)))
              (error-result (str "rewrite: the template names holes the pattern does not bind: "
                                 (pr-str (vec (set/difference (:holes s) (:holes p))))))

              :else
              (let [targets (if-let [q (or qn function)]
                              (if-let [tg (fo/*locate* q pid)] {q (assoc tg :scope pid)} {})
                              (targets-of t root params))]
                (if (ls/failure? targets)
                  (error-result (str "rewrite: " (:error targets)) {:reason (:reason targets)})
                  (let [files   (distinct (map :file (vals targets)))
                        sources (reduce (fn [acc f]
                                          (let [src (ports/read-source fo/*workspace* f)]
                                            (if (ls/failure? src) (reduced src) (assoc acc f src))))
                                        {} files)]
                    (if (ls/failure? sources)
                      (error-result (:error sources))
                      (let [rule    [(:node p) (:node s)]
                            results (keep #(rewrite-target t rule sources %)
                                          (sort-by (juxt :file :line) (vals targets)))
                            ops     (filterv :op results)
                            unparsed (filterv :unparsed results)
                            summary {:declarations (count targets)
                                     :files-scanned (count files)
                                     :hits (reduce + 0 (map :hits ops))
                                     :matched (mapv (fn [o] {:qn (:qn o) :hits (:hits o)}) ops)
                                     :unparsed (mapv (fn [u] {:qn (:unparsed u) :reason (:reason u)}) unparsed)
                                     :pattern-role (:role p)}]
                        (if (empty? ops)
                          (text-result (merge {:command "rewrite" :ok? true :mode :foreign-tier
                                               :language (ports/language t) :scope pid
                                               :preview? (boolean preview?)}
                                              summary))
                          (ftx/run-ops! {:pid pid :tier t :root root
                                         :targets (select-keys targets (map :qn ops))
                                         :ops (mapv #(select-keys % [:op :qn :new-body]) ops)
                                         :params params
                                         :command "rewrite"
                                         :extra summary}))))))))))))))
