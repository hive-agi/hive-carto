;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.alias
  "Alias resolution + form-visibility detection + def-name surveys.

   Pure helpers used by extract-namespace + inline-form recipes:
     - alias collision avoidance against existing source files
     - same-ns def-name surveys (for missing-cluster-deps + extract-ns)
     - form-text visibility classification (public / private / unknown)"
  (:require [clojure.set :as set]
            [rewrite-clj.zip :as z]
            [hive-shape.fs.source-exts :as ext]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.artisan.carto.plan.ns-refs :as ns-refs]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.parse.forms :as pforms]
            [hive-shape.parse.tokens :as ptokens]
            [hive-shape.parse.meta :as pmeta]
            [malli.core :as m]))

(defn existing-aliases-in-file
  "Read `source-file`'s ns declaration and return the set of `:as` alias
   strings already in use. Defensive: returns `#{}` when the file is
   unreadable or the ns parse fails — the caller falls back to the
   default alias under the existing behavior, so a parse miss never
   makes things worse than the pre-fix path.

   Bug 20260504142224-17207640: extract-namespace's auto-derived alias
   used to clobber an existing :as in the parent file. By peeking at
   the live aliases we can suffix-disambiguate before emitting the
   add-require patch."
  [source-file]
  (let [decl (ns-refs/parse-source-ns-decl source-file)]
    (->> (:requires decl [])
         (keep :as)
         (map str)
         (into #{}))))

(defn pick-non-colliding-alias
  "Pick `base` if free, else suffix-disambiguate (`base-2`, `base-3`, ...).
   Caps at 99 attempts, then falls back to `base` so we never loop. Pure."
  [base existing]
  (if-not (contains? existing base)
    base
    (loop [i 2]
      (let [candidate (str base "-" i)]
        (cond
          (> i 99)                           base
          (not (contains? existing candidate)) candidate
          :else                              (recur (inc i)))))))

(defn same-ns-def-names
  "Return the set of short top-level def-style names declared in `source-file`'s
   namespace. Pure read — no carto/KG dependency.

   Used by the missing-cluster-deps guard: scanning live source is more reliable than
   the KG when the scanner drops same-ns private→private edges, leaving
   `cohesion 1.0 coupling 0.0` clusters that are actually coupling-positive.

   Returns `#{}` on read/parse failure so the guard fails open
   (the existing pre-fix behavior — emit the patch and let compile catch it)."
  [source-file]
  (or (when source-file
        (rescue #{}
          (into #{}
                (comp (map :name) (filter string?))
                (:forms (pforms/file-outline (slurp source-file))))))
      #{}))

(defn missing-cluster-deps
  "Return seq of {:missing short-name :referenced-from cluster-qn} entries
   for every unqualified symbol in any cluster form whose name matches a
   same-ns top-level def NOT in the cluster.

   Pure (modulo `same-ns-def-names`'s slurp). When non-empty, the recipe
   refuses to apply the patch and instead returns a structured error so
   the caller can either include the missing deps or extract a smaller
   cluster.

   Pins the regression behind an earlier bug report —
   `update-target-incoming! → find-target-store` was a same-ns private
   call that the KG didn't track, producing a deceptive
   `coupling 0.0` from suggest-extraction."
  [resolved-forms source-file cluster-qns]
  (let [cluster-names (->> cluster-qns
                           (keep #(let [[_ s] (file-ops/parse-qn %)] s))
                           (into #{}))
        ns-defs       (same-ns-def-names source-file)
        candidates    (set/difference ns-defs cluster-names)]
    (if (empty? candidates)
      []
      (vec
       (for [{:keys [qn form-text]} resolved-forms
             :let [refs (reduce (fn [acc features]
                                  (into acc (ns-refs/bare-symbol-refs form-text features)))
                                #{}
                                (ext/reader-passes-for-path source-file))
                   hits (set/intersection refs candidates)]
             miss hits]
         {:missing miss :referenced-from qn})))))

(defn qn->short-name
  "Extract the bare name from a qualified name 'ns/fn' -> 'fn'."
  [qn]
  (second (file-ops/parse-qn qn)))

(defn resolved-form->short-name
  "Extract short name from a resolved-form map (has :qn)."
  [{:keys [qn]}]
  (qn->short-name qn))

(defn- form-subject
  "Second element of a top-level form as a bare name string, or nil. For a
   def it is the defined name; for a schema satellite ((m/=> f …), (s/fdef f
   …)) it is the subject."
  [zloc]
  (let [s (some-> zloc z/down z/right ptokens/safe-sexpr)]
    (when (simple-symbol? s) (name s))))

(defn remaining-bare-refs
  "Bare symbol names referenced by the top-level forms of `source-text` that
   STAY in the file once `moved-names` (short names) are extracted.

   Skipped, because they leave or are rewritten with the extraction: the ns
   form, every `declare`, and every form whose subject is a moved name (the
   moved def itself and its attached (m/=> …)/(s/fdef …) satellites, which
   the recipe carries into the target). Comments and everything else count —
   a (comment (foo 1)) keeps `foo`'s alias, which errs on the side of not
   breaking a file. Pure; #{} on nil or unparsable text."
  [source-text moved-names features-seq]
  (if-not (string? source-text)
    #{}
    (rescue #{}
      (loop [zloc (z/of-string source-text)
             acc  #{}]
        (if (or (nil? zloc) (z/end? zloc))
          acc
          (let [head (some-> zloc z/down ptokens/safe-sexpr)
                skip? (or (not= :list (z/tag zloc))
                          (contains? #{'ns 'declare} head)
                          (contains? moved-names (form-subject zloc)))
                acc'  (if skip?
                        acc
                        (let [text (z/string zloc)]
                          (reduce (fn [a features]
                                    (into a (ns-refs/bare-symbol-refs text features)))
                                  acc
                                  features-seq)))]
            (recur (z/right zloc) acc')))))))

(defn alias-needed?
  "THE predicate deciding whether extract-namespace leaves a forwarding alias
   for a moved form. Shared by the recipe (which emits the :patch/alias-def)
   and, through the patch, by the handler's orphaned-re-export waiver, so the
   two can never disagree.

   An alias is needed when
     (a) a form remaining in the source file references the short name bare
         (`remaining-refs`, from `remaining-bare-refs`), or
     (b) a caller OUTSIDE the moved set still references the old qn
         (`callers` — the KG callers of `qn`).

   `callers` nil means the index does not know `qn` (unindexed scope, failed
   lookup): the answer is then UNKNOWN and the alias is kept, so a cold index
   can never delete an alias a caller needs."
  [{:keys [qn]} moved-qns remaining-refs callers]
  (or (nil? callers)
      (contains? remaining-refs (qn->short-name qn))
      (boolean (some #(not (contains? moved-qns %)) callers))))

(defn aliased-qns
  "The set of moved qns that keep a forwarding alias, by `alias-needed?`.

   `source-texts` is {file -> pre-extraction source}; `qn->callers` is the KG
   callers map ({qn [caller-qn …]}), where a qn ABSENT from the map is unknown
   to the index and therefore keeps its alias. Pure."
  [resolved-forms source-texts qn->callers]
  (let [moved-qns   (into #{} (map :qn) resolved-forms)
        moved-names (into #{} (keep resolved-form->short-name) resolved-forms)
        refs-by-file (into {}
                           (map (fn [file]
                                  [file (remaining-bare-refs
                                         (get source-texts file)
                                         moved-names
                                         (ext/reader-passes-for-path file))]))
                           (distinct (map :file resolved-forms)))]
    (into #{}
          (comp (filter (fn [{:keys [qn file] :as rf}]
                          (alias-needed? rf moved-qns
                                         (get refs-by-file file #{})
                                         (get qn->callers qn))))
                (map :qn))
          resolved-forms)))

(defn- sibling-short-name->alias
  "Reduce sibling-aliases map `{qn -> {:ns :as}}` to `{short-name -> alias}`.
   Short-names are unambiguous within one split — siblings come from a
   single source-ns, so no two share a short name."
  [sibling-aliases]
  (into {}
        (keep (fn [[qn {:keys [as]}]]
                (when as
                  [(second (file-ops/parse-qn qn)) as])))
        sibling-aliases))

(defn qualify-sibling-refs-in-form-text
  "Replace bare references to sibling short-names with `alias/short-name`.

   `sibling-aliases` is `{qn -> {:ns target-ns :as alias-string}}` —
   typically the per-extract subset of split-namespace's full sibling
   map (current cluster's own qns filtered out by the caller).

   AST walk via rewrite-clj: only rewrites symbol nodes whose name
   matches a sibling short-name AND whose namespace is nil (already
   qualified refs are intentional and left alone).

   Limitation (same as rename-in-form-text): locals bound by
   let/fn/loop/for/doseq that happen to shadow a sibling short-name
   WILL be rewritten. In practice cluster qns rarely collide with
   binding names. Documented as SPLIT-NS-V3 follow-up."
  [form-text sibling-aliases]
  (let [name->alias (sibling-short-name->alias sibling-aliases)]
    (if (empty? name->alias)
      {:form-text form-text :used-short-names #{}}
      (loop [zloc (z/of-string form-text)
             used (transient #{})]
        (if (z/end? zloc)
          {:form-text       (z/root-string zloc)
           :used-short-names (persistent! used)}
          (let [tok (rescue :?_current-ns_?/skip
                      (z/sexpr zloc))]
            (if (and (symbol? tok)
                     (nil? (namespace tok))
                     (contains? name->alias (name tok)))
              (recur (z/next
                       (z/replace zloc
                                  (symbol (get name->alias (name tok))
                                          (name tok))))
                     (conj! used (name tok)))
              (recur (z/next zloc) used))))))))

(defn form-text-visibility
  "Return :private when `form-text` declares a private top-level var —
   a `defn-`/`defmacro-` head, or a def-shaped head (hive-shape
   parse.tokens/def-form?) whose NAME node carries `:private` metadata in
   any spelling (`^:private`, `^{:private true}`, stacked, legacy
   `#^:private`). Else :public.

   Decided from the head and name nodes ONLY: leading comments, blank
   lines and indentation in `form-text` are skipped, and the body is never
   sexpr'd, so an auto-resolved keyword, a reader conditional or an
   unknown tagged literal in the body cannot change the verdict.

   Defensive: returns :public on nil, non-string, unparsable source, or a
   non-def form."
  [form-text]
  (if (string? form-text)
    (rescue :public
      (let [head     (some-> form-text z/of-string z/down)
            head-sym (ptokens/safe-sexpr head)]
        (if (and (symbol? head-sym)
                 (or (contains? #{'defn- 'defmacro-} head-sym)
                     (and (ptokens/def-form? head-sym)
                          (pmeta/private-name? (z/right head)))))
          :private
          :public)))
    :public))

(def ResolvedForm
  "A resolved form as resolve-qns answers it."
  [:map
   [:qn {:optional true} [:maybe :string]]
   [:file {:optional true} [:maybe :string]]
   [:form-text {:optional true} [:maybe :string]]])

(def ^:private Names
  [:or [:sequential :string] [:set :string]])

(m/=> existing-aliases-in-file [:=> [:cat :any] [:set :string]])

(m/=> pick-non-colliding-alias [:=> [:cat :string [:set :any]] :string])

(m/=> same-ns-def-names [:=> [:cat :any] [:set :string]])

(m/=> missing-cluster-deps [:=> [:cat [:sequential ResolvedForm] :any [:maybe Names]]
                            [:vector [:map [:missing :string] [:referenced-from :any]]]])

(m/=> qn->short-name [:=> [:cat :any] [:maybe :string]])

(m/=> resolved-form->short-name [:=> [:cat [:maybe ResolvedForm]] [:maybe :string]])

(m/=> remaining-bare-refs [:=> [:cat :any [:set :any] [:sequential ns-refs/Features]]
                           [:set :string]])

(m/=> alias-needed? [:=> [:cat ResolvedForm [:set :any] [:set :any]
                          [:maybe [:or [:sequential :any] [:set :any]]]]
                     :boolean])

(m/=> aliased-qns [:=> [:cat [:sequential ResolvedForm] [:map-of :any [:maybe :string]] [:map-of :any :any]]
                   [:set [:maybe :string]]])

(m/=> qualify-sibling-refs-in-form-text
      [:=> [:cat :string [:map-of :string [:map [:as {:optional true} [:maybe :string]]]]]
       [:map [:form-text :string] [:used-short-names [:set :string]]]])

(m/=> form-text-visibility [:=> [:cat :any] [:enum :public :private]])

