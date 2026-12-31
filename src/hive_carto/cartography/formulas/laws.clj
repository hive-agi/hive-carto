;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.laws
  "Formula obligation laws: the claims a formula entry may declare in its
   `:obligations` set.

   A law here carries `:law/check` — a predicate of {:entry :delta :patch} run
   against the planned patch — where a patch-algebra law carries a generative
   `:law/statement`. Both families register into the obligation index in
   `artisan.carto.algebra.laws`, so `verify.producer` resolves either kind and
   an id that resolves to neither is reportable as unknown rather than silently
   worth nothing."
  (:require [hive-carto.artisan.carto.algebra.laws :as alg]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-carto.runtime.ports :as ports]
            [malli.core :as m]
            [rewrite-clj.zip :as z]))

(def FormulaLaw
  "Malli schema for one formula obligation law."
  [:map {:closed true}
   [:law/id :qualified-keyword]
   [:law/doc :string]
   [:law/modes [:set :keyword]]
   [:law/tier [:enum :structural :malli :typed :generative :proof]]
   [:law/preserves-behavior? :boolean]
   ;; A law's check is an INJECTED collaborator, so a Var (IFn, not fn?) must
   ;; satisfy it — that is the seam a reload travels through. Not bare ifn?:
   ;; a keyword would pass and then answer nil for every check.
   [:law/check [:fn ports/invokable?]]])

(defn- additive-fresh-ns?
  "Every atomic op creates a fresh namespace file or writes only into one this
   same patch created."
  [{:keys [patch]}]
  (boolean (emit/greenfield-additive? patch)))

(defn- top-level-locs
  "Every top-level form of `source` as a zipper loc; [] when it does not parse."
  [source]
  (or (try (->> (z/of-string source)
                (iterate z/right)
                (take-while some?)
                vec)
           (catch Exception _ nil))
      []))

(defn- defmethod-parts
  "`loc` split into its top-level parts when it is a `(defmethod ...)` list,
   else nil."
  [loc]
  (when (= :list (z/tag loc))
    (let [parts (->> (z/down loc) (iterate z/right) (take-while some?) vec)]
      (when (and (>= (count parts) 4)
                 (some-> (z/sexpr (first parts)) str (= "defmethod")))
        parts))))

(defn- unhandled-dispatch?
  "The emitted fallback answers the render's auto-resolved `::unhandled` — read
   back without its namespace, so a bare name compare is the whole test."
  [dispatch]
  (and (keyword? dispatch) (= "unhandled" (name dispatch))))

(defn- scan-methods
  "Classify every defmethod the delta's ops emit on the generated multi:
   {:methods {dispatch {:arg :body}} :fallback {...} :unreadable n}.

   A defmethod on the multi whose argument list the law cannot read is counted
   in :unreadable rather than dropped \u2014 dropping it made an unsupported shape
   look like an absence, and an absence used to be faithful."
  [{:keys [ops bindings]}]
  (let [multi-name (some-> (:multi-name bindings) name)
        base {:methods {} :fallback nil :unreadable 0}]
    (if (nil? multi-name)
      base
      (reduce
       (fn [acc loc]
         (let [parts (defmethod-parts loc)
               [_ multi dispatch argv & body] parts]
           (cond
             (nil? parts) acc
             (not (and (= :token (z/tag multi))
                       (symbol? (z/sexpr multi))
                       (= multi-name (name (z/sexpr multi))))) acc
             :else
             (let [args (when (= :vector (z/tag argv)) (z/sexpr argv))
                   m    {:dispatch (z/sexpr dispatch)
                         :arg      (first args)
                         :body     (mapv z/sexpr body)}]
               (cond
                 (not (and (= 1 (count args)) (simple-symbol? (:arg m))))
                 (update acc :unreadable (fnil inc 0))

                 (unhandled-dispatch? (:dispatch m))
                 (assoc acc :fallback m)

                 :else
                 (assoc-in acc [:methods (:dispatch m)] m))))))
       base
       (mapcat top-level-locs (keep :source ops))))))

(def ^:private subject-placeholder
  "Stands in for the subject arg on both sides of a body comparison."
  (symbol "hive.formula.law" "subject"))

(def ^:private rebinders
  "Heads whose SECOND element is a binding vector that can shadow the subject."
  '#{let let* loop fn if-let if-some when-let when-some binding with-open})

(defn- introduced-names
  "Names a binding vector introduces in binding position, destructured
   collections included."
  [bv]
  (into #{}
        (comp (map-indexed vector)
              (keep (fn [[i v]] (when (even? i) v)))
              (mapcat (fn [v] (cond (symbol? v) [v]
                                    (coll? v)   (filter symbol? (tree-seq coll? seq v))
                                    :else       []))))
        bv))

(defn- rename-subject
  "Replace each FREE occurrence of `sym` with the placeholder.

   A quoted occurrence names a SYMBOL rather than a binding, so `(quote order)`
   survives untouched: renaming it would claim the emitted method returns the
   same value when it returns a different symbol. A subtree that rebinds `sym`
   is left alone, which is conservative — it can only refuse, never accept."
  [sym form]
  (cond
    (and (symbol? form) (= sym form)) subject-placeholder
    (not (coll? form))                form
    (and (seq? form) (= 'quote (first form))) form
    (and (seq? form) (contains? rebinders (first form))
         (sequential? (second form))
         (contains? (introduced-names (second form)) sym))
    form
    (map? form)    (into (empty form)
                         (map (fn [[k v]] [(rename-subject sym k) (rename-subject sym v)]))
                         form)
    (vector? form) (mapv #(rename-subject sym %) form)
    (set? form)    (into #{} (map #(rename-subject sym %)) form)
    (list? form)   (apply list (map #(rename-subject sym %) form))
    :else          (into (empty form) (map #(rename-subject sym %)) form)))

(defn- same-body?
  "True iff `method`'s body forms equal the single ladder branch `branch-src`,
   structurally, once the method's arg and the ladder's `ladder-arg` are both
   renamed to one placeholder. Whitespace and comments are not behaviour."
  [{:keys [arg body]} branch-src ladder-arg]
  (let [branch (try (z/sexpr (z/of-string branch-src)) (catch Exception _ ::unreadable))]
    (and (not= ::unreadable branch)
         (= (mapv #(rename-subject arg %) body)
            [(rename-subject ladder-arg branch)]))))

(defn- body-faithful?
  "Every declared variant is ANSWERED by an emitted method, the emitted fallback
   answers the ladder's default, and every emitted body is its own ladder
   branch (or the default when the ladder had none for that key).

   Three fail-open cases are closed here, each refused rather than skipped:
     - the ::unhandled fallback is compared like any other method, against the
       ladder default, so a plan whose fallback was an error channel on a
       ladder that answered a default is a behaviour change; a ladder default
       with no emitted fallback at all is a behaviour change too;
     - a defmethod whose argument shape the law cannot read counts as
       unmeasured, so an unsupported shape is never mistaken for an absent one;
     - a declared variant with no emitted method is a domain loss.

   A delta that emitted nothing at all stays satisfied (there is no body to
   compare); nothing emitted is vacuously faithful, because with no recorded
   ladder bodies every emitted method fails."
  [{:keys [ladder-bodies ladder-default harvest-arg]} delta]
  (let [declared (into #{} (map :key) (:variants (:bindings delta)))
        {:keys [methods fallback unreadable]} (scan-methods delta)
        answered (select-keys methods declared)
        ladder-arg (some-> harvest-arg symbol)
        faithful? (fn [method branch]
                    (same-body? method branch ladder-arg))]
    (cond
      (and (empty? answered) (nil? fallback) (zero? unreadable)) true
      (nil? ladder-bodies) false
      (pos? unreadable)    false
      (not (every? #(contains? answered %) declared)) false
      ;; The ladder answered a default; if nothing carries it, the unanticipated
      ;; dispatch values changed behaviour.
      (and ladder-default (nil? fallback)) false
      (and fallback
           (or (nil? ladder-default)
               (not (faithful? fallback ladder-default)))) false
      :else
      (every? (fn [[k method]]
                (if-let [branch (get ladder-bodies k ladder-default)]
                  (faithful? method branch)
                  false))
              answered))))

(defn- preserves-total-domain?
  "Every dispatch value the harvested ladder ANSWERED is still answered after
   the rewrite, and answered the SAME way: no ladder branch was declared away,
   a ladder default is carried into the emitted fallback, and each emitted
   method's body is its own ladder branch (or the default), not another's."
  [{:keys [delta]}]
  (let [{:keys [harvest-variant-keys harvest-default? default-carried?] :as harvest}
        (:harvest delta)
        rewrites (:rewrites (:bindings delta))]
    (cond
      (empty? rewrites)           true
      (nil? harvest-variant-keys) false
      :else
      (let [declared (into #{} (map :key) (:variants (:bindings delta)))]
        (and (every? declared harvest-variant-keys)
             (or (not harvest-default?) (boolean default-carried?))
             (body-faithful? harvest delta))))))

(def laws
  "Every formula obligation law, by declaration order."
  [{:law/id :hive.formula.law/additive-fresh-ns
    :law/doc "Every atomic op of the patch creates a fresh namespace file, or writes only into a file the same patch created. Such a patch cannot redefine an existing var."
    :law/modes #{:greenfield}
    :law/tier :structural
    :law/preserves-behavior? true
    :law/check #'additive-fresh-ns?}

   {:law/id :hive.formula.law/preserves-total-domain
    :law/doc "Every dispatch value the rewritten construct already answered is still answered afterwards, and answered the same way: no harvested ladder branch is dropped by a narrower :variants declaration, a ladder default reaches the emitted fallback, and each emitted defmethod's body equals its own ladder branch (or the default) structurally, modulo the subject-arg rename. Fidelity, not only coverage."
    :law/modes #{:brownfield}
    :law/tier :structural
    :law/preserves-behavior? true
    :law/check #'preserves-total-domain?}])

(def by-id
  "law-id -> formula law."
  (into {} (map (juxt :law/id identity)) laws))

(defn check
  "Run `law`'s check over `ctx` ({:entry :delta :patch}) -> boolean. A check
   that throws counts as unsatisfied."
  [law ctx]
  (try (boolean ((:law/check law) ctx))
       (catch Throwable _ false)))

(defn unsatisfied
  "The declared `obligations` of this family that `ctx` does NOT satisfy.
   Ids belonging to another family are not this family's business and are
   skipped."
  [obligations ctx]
  (into #{}
        (comp (keep by-id)
              (remove #(check % ctx))
              (map :law/id))
        obligations))

(defn admits-mode?
  "True iff the law registered under `id` may be declared under plan `mode`.
   An id with no registered modes — including one no family registers — is
   admitted; resolvability is `verify.producer/unknown-obligations`' business,
   not the mode audit's."
  [id mode]
  (let [modes (:law/modes (alg/registered-obligation id))]
    (or (nil? modes) (contains? modes mode))))

(defn registered?
  "True iff `id` names a law some family has registered."
  [id]
  (some? (alg/registered-obligation id)))

(defn unregistered
  "Ids of `obligations` that no family registers."
  [obligations]
  (into #{} (remove registered?) obligations))

(alg/register-obligations!
 (map (fn [l] {:law/id (:law/id l)
               :law/family :formula
               :law/modes (:law/modes l)
               :law/tier (:law/tier l)
               :law/preserves-behavior? (:law/preserves-behavior? l)})
      laws))

(m/=> check [:=> [:cat :map :map] :boolean])
(m/=> unsatisfied [:=> [:cat [:set :qualified-keyword] :map] [:set :qualified-keyword]])
