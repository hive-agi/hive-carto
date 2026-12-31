;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.param-object-scan
  "Scanner for the `parameter-object` recipe: find a defn whose LEADING
   parameters are handed on, contiguously and in order, as the leading
   arguments of one call — the caller has to spell `(f a b c d)` everywhere
   although it only ever forwards that tuple.

   Hit shape matches the other code-defined recipes
   (`hive-shape.rewrite.try-catch/scan-file-for-try-catch`):

     [{:file str :line int :col int
       :old-body-str str
       :enclosing-fn str-or-nil
       :classification {:kind kw :confidence double :details map}
       :suggestion     {:new-body str-or-nil :confidence double
                        :kind kw :reason str}}]

   ## Why the rewrite is PREVIEW-ONLY

   Destructuring the group into a map renames nothing and moves no body form
   (`[a b c d]` → `[{:keys [a b c d]}]`, body untouched, the forwarding call
   untouched), so the SCAN is trustworthy. But it is a SIGNATURE change: every
   caller outside this file must now pass one map instead of four arguments,
   and this scanner sees only the one file. The suggested `:new-body` therefore
   carries confidence `preview-confidence` (0.8), below the apply pipeline's
   default auto-approve threshold (0.85) — the preview shows the edit, and
   nothing is mutated until a caller opts in with a lower `:review-threshold`.

   A nil `:new-body` is REVIEW-ONLY outright: the group is present but one of
   the safe-application criteria below fails, so no mechanical edit is offered.

   ## Safe-application criteria (all checked before a body is produced)

     1. single fixed arity — a multi-arity defn keeps several param vectors,
        and only one of them is in play;
     2. no `&` rest parameter — the group must be a closed prefix;
     3. a flat vector of simple symbols — an existing destructuring form in the
        prefix would nest a `:keys` shorthand inside it;
     4. no `_`-named group parameter — `:keys [_]` would silently bind `_`;
     5. the group is the call's ARGUMENT PREFIX — an out-of-position run leaves
        the reader guessing which argument the map replaces.

   `scan-source` is pure (string in, hits out). `scan-file` is the thin IO
   wrapper `recipes.core/run-recipe` dispatches to."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [rewrite-clj.zip :as z]))

;; =============================================================================
;; Constants
;; =============================================================================

(def min-params
  "Smallest fixed parameter count worth a parameter object. Below this the
   arity still reads as `(f a b c)`."
  4)

(def min-group
  "Smallest forwarded group worth a map. Below this the tuple still reads as
   `(g a b)` and a map buys nothing."
  3)

(def preview-confidence
  "Confidence of a mechanically suggested body. Deliberately under the apply
   pipeline's 0.85 auto-approve threshold: the suggestion is a preview."
  0.8)

(def smell-confidence
  "Confidence of the arity-only finder, which suggests no body."
  0.55)

(def review-confidence
  "Confidence of a group that exists but fails a safe-application criterion."
  0.5)

;; =============================================================================
;; Pure — zipper helpers
;; =============================================================================

(defn- head-symbol
  "Head symbol of a list zloc, nil otherwise."
  [zloc]
  (when (and zloc (= :list (z/tag zloc)))
    (let [s (r/rescue nil (some-> zloc z/down z/sexpr))]
      (when (symbol? s) s))))

(defn defn-form?
  "True for a top-level `defn` / `defn-` form."
  [zloc]
  (when-let [h (head-symbol zloc)]
    (str/starts-with? (name h) "defn")))

(defn simple-param?
  "True for a plain, unqualified, non-`&`, non-`_` parameter symbol."
  [x]
  (and (symbol? x)
       (nil? (namespace x))
       (not= "_" (name x))
       (not (str/starts-with? (name x) "&"))))

(defn param-vectors
  "Every param vector of the defn zloc: directly under it for a single arity,
   one per arity-list for a multi-arity defn. Inner vectors of a single param's
   destructuring are not included (`arity` and `params-of` key on these)."
  [defn-zloc]
  (->> (iterate z/right (z/down defn-zloc))
       (take-while some?)
       (mapcat (fn [child]
                 (if (= :vector (z/tag child))
                   [child]
                   (->> (iterate z/right (z/down child))
                        (take-while some?)
                        (filter #(= :vector (z/tag %)))))))
       vec))

(defn- params-of
  "The sexprs of a param vector's elements."
  [vec-zloc]
  (->> (iterate z/right (z/down vec-zloc))
       (take-while some?)
       (mapv #(r/rescue ::unreadable (z/sexpr %)))))

(defn flat-params?
  "True when `params` is a vector of simple symbols — no destructuring form, no
   `_`. Only then does the prefix group fold cleanly and leave the rest
   positional."
  [params]
  (every? simple-param? params))

(defn- rest-param?
  "True when any element of the param vector is `&` or `& rest`."
  [params]
  (boolean (some #(and (symbol? %) (str/starts-with? (name %) "&")) params)))

(defn group-prefix
  "The run of leading `simple-param?` symbols in `params`, stopping at the
   first element that is not one."
  [params]
  (vec (take-while simple-param? params)))

(defn- arity
  "The defn's arity keyword: `:single`, `:multi` or `:none` (no param vector,
   e.g. a bare `(defn f [] ...)` reads as :single with zero params)."
  [vec-zlocs]
  (case (count vec-zlocs)
    0 :none
    1 :single
    :multi))

;; =============================================================================
;; Pure — the forwarding call
;; =============================================================================

(defn- arg-sexprs
  "The argument sexprs of a list zloc, head excluded."
  [zloc]
  (->> (iterate z/right (some-> zloc z/down z/right))
       (take-while some?)
       (mapv #(r/rescue ::unreadable (z/sexpr %)))))

(defn forwarding-call?
  "True when `zloc` is a call whose ARGUMENTS start with `group`, in the same
   order — the pass-through this recipe is about."
  [group zloc]
  (boolean
   (and (seq group)
        (head-symbol zloc)
        (let [args (arg-sexprs zloc)]
          (and (<= (count group) (count args))
               (every? symbol? (take (count group) args))
               (= (mapv str group) (mapv str (take (count group) args))))))))

(defn- calls-in
  "Every list zloc with a symbol head inside the defn, innermost-first."
  [defn-zloc]
  (let [found (atom [])]
    (z/postwalk
     defn-zloc
     (fn [_] true)
     (fn [zloc]
       (when (head-symbol zloc) (swap! found conj zloc))
       zloc))
    @found))

(defn find-forwarding-call
  "The innermost-first zloc of the first call in `defn-zloc`'s body whose
   argument prefix is exactly `group`, or nil."
  [group defn-zloc]
  (first (filter #(forwarding-call? group %) (calls-in defn-zloc))))

(defn- map-values
  "The value sexprs of a map zloc (odd-position children), in order."
  [map-zloc]
  (->> (iterate #(some-> % z/right z/right)
                (some-> map-zloc z/down z/right))
       (take-while some?)
       (mapv #(r/rescue ::unreadable (z/sexpr %)))))

(defn- maps-in
  "Every map literal zloc inside the defn."
  [defn-zloc]
  (let [found (atom [])]
    (z/postwalk defn-zloc (fn [_] true)
                (fn [zloc] (when (= :map (z/tag zloc)) (swap! found conj zloc)) zloc))
    @found))

(defn map-forwarding?
  "True when one map literal in the body carries exactly `group`, in order,
   as its values — the `{:customer customer :sku sku ...}` shape a constructor
   forwards into a keyword call. Detection only; the suggested rewrite still
   folds the PARAM vector, and the map literal stays as written."
  [group defn-zloc]
  (boolean
   (and (seq group)
        (some (fn [m] (= (mapv str group) (mapv str (map-values m))))
              (maps-in defn-zloc)))))

(defn forwarded-prefix-length
  "Longest k ≥ `min-group` such that some call inside the defn takes the first
   k params as its leading arguments, in order. nil when the whole vector has
   no such prefix (nothing is being forwarded)."
  [params defn-zloc]
  (let [n     (count params)
        calls (calls-in defn-zloc)]
    (when (>= n min-group)
      ;; Descending, so the FIRST k that any call forwards is the longest.
      (or (first (filter (fn [k] (some #(forwarding-call? (take k params) %) calls))
                         (range n (dec min-group) -1)))
          (when (map-forwarding? params defn-zloc) n)))))

;; =============================================================================
;; Pure — classification
;; =============================================================================

(defn classify
  "Classify a candidate from its shape.

   ctx: {:params [sexpr] :arity kw :group [sym] :forwarded? bool :flat? bool}

   `:flat?` is true when EVERY parameter is a simple symbol, so `:group` can be
   folded and the parameters after it stay positional.

   Returns {:kind :confidence :details}, or nil when the defn is not a
   parameter-object candidate at all."
  [{:keys [params arity group forwarded? flat?]}]
  (let [n (count params)
        g (count group)]
    (cond
      ;; A group was found that can be folded as-is: the forwardable hit.
      (and forwarded? (= :single arity) (not (rest-param? params)) flat?
           (<= min-group g))
      {:kind       :leading-group-forwarded
       :confidence preview-confidence
       :details    {:group       (mapv str group)
                    :param-count n
                    :why         "the leading params are forwarded as one contiguous, in-order argument group"}}

      ;; Nothing to say about a narrow, unforwarded, already-flat defn.
      (and (not forwarded?) flat? (< n min-params))
      nil

      ;; A group exists but a safe-application criterion fails.
      (and forwarded? (not= :single arity))
      {:kind       :param-map-needs-review
       :confidence review-confidence
       :details    {:why   "a multi-arity defn keeps several param vectors; only one is in play"
                    :group (mapv str group)}}

      (and forwarded? (rest-param? params))
      {:kind       :param-map-needs-review
       :confidence review-confidence
       :details    {:why   "an `&` rest parameter follows the group, so the group is not a closed prefix"
                    :group (mapv str group)}}

      (and forwarded? (not flat?))
      {:kind       :param-map-needs-review
       :confidence review-confidence
       :details    {:why   "an existing destructuring form or `_` parameter sits in the vector; folding the prefix would leave it beside a map"
                    :group (mapv str group)}}

      ;; A destructuring form (or `&`) in the vector, wide enough to matter:
      ;; a map would sit beside it, so folding is a hand decision.
      (and (not flat?) (<= min-params n))
      {:kind       :param-map-needs-review
       :confidence review-confidence
       :details    {:param-count n
                    :why         "an existing destructuring form or `&` parameter is in the vector; a param map would sit beside it"}}

      ;; Wide enough to want names, but no group can even form.
      (<= min-params n)
      {:kind       :positional-arity-smell
       :confidence smell-confidence
       :details    {:param-count n
                    :why         "no forwarded group, but the fixed arity is wide enough to want names"}}

      :else nil)))

;; =============================================================================
;; Pure — suggestion
;; =============================================================================

(defn- top-level-string
  "Source text of the enclosing LIST form (the defn), never the whole file."
  [zloc]
  (loop [z zloc]
    (cond
      (nil? z)                (z/string zloc)
      (= :list (z/tag z))     (z/string z)
      :else                   (recur (z/up z)))))

(defn- vec-elements
  "The element zlocs of a vector zloc."
  [vec-zloc]
  (->> (iterate z/right (z/down vec-zloc)) (take-while some?) vec))

(defn destructure-params
  "Source text of the defn form holding `vec-zloc`, with its leading `group`
   params folded into one `{:keys [...]}` map. Parameters AFTER the group are
   kept verbatim and in order; the body is untouched. nil when `vec-zloc` is
   missing."
  [vec-zloc group]
  (when vec-zloc
    (let [elems (vec-elements vec-zloc)
          tail  (drop (count group) elems)
          text  (str "[{:keys [" (str/join " " (map name group)) "]}"
                     (when (seq tail) (str " " (str/join " " (map z/string tail))))
                     "]")]
      (-> vec-zloc (z/replace (z/node (z/of-string text))) top-level-string))))

(defn suggest
  "Rewrite suggestion for a classified candidate.
   Returns {:new-body str-or-nil :confidence double :kind kw :reason str}.
   A nil :new-body is REVIEW-ONLY — the pipeline will not rewrite it."
  [{:keys [kind confidence details]} vec-zloc]
  (case kind
    :leading-group-forwarded
    {:new-body   (r/rescue nil (destructure-params vec-zloc
                                                  (mapv symbol (:group details))))
     :confidence confidence
     :kind       kind
     :reason     (str "the callers all spell (" (str/join " " (:group details))
                      "…) for the same tuple; bind it once as {:keys ["
                      (str/join " " (:group details)) "]} and pass the map. "
                      "PREVIEW ONLY: every caller outside this file must start "
                      "passing one map instead of " (count (:group details)) " arguments.")}

    :param-map-needs-review
    {:new-body   nil
     :confidence confidence
     :kind       kind
     :reason     (str "review: " (:why details)
                      " — fold " (str/join " " (:group details))
                      " into a param map by hand")}

    :positional-arity-smell
    {:new-body   nil
     :confidence confidence
     :kind       kind
     :reason     (str "review: " (:param-count details)
                      " positional params and no forwarded group — name the fields in a map only if the caller's tuple is real")}

    nil))

;; =============================================================================
;; Pure — scan
;; =============================================================================

(defn- hit-for
  "One hit map for a defn zloc, or nil when it is not a candidate."
  [file defn-zloc]
  (let [vecs   (param-vectors defn-zloc)
        v      (first vecs)
        params (when v (params-of v))
        ;; The group is the exact forwarded prefix, so a vector like
        ;; [street city zip carrier] forwarded as (print street city zip)
        ;; yields three, not four.
        k      (when (seq params) (forwarded-prefix-length params defn-zloc))
        group  (when k (vec (take k params)))]
    (when-let [cls (classify {:params     params
                              :arity      (arity vecs)
                              :group      (or group [])
                              :flat?      (boolean (and params (flat-params? params)))
                              :forwarded? (some? group)})]
      (let [[line col] (z/position defn-zloc)]
        (cond-> {:line           line
                 :col            col
                 :old-body-str   (top-level-string defn-zloc)
                 :enclosing-fn   (r/rescue nil (some-> defn-zloc z/down z/right z/sexpr str))
                 :classification cls
                 :suggestion     (suggest cls v)}
          file (assoc :file file))))))

(defn scan-source
  "Pure: walk the top-level forms of `source-str`, return a vec of hit maps for
   every defn whose leading params are forwarded as one group (plus the
   arity-only smells). `:file` threads a path onto each hit. No IO.

   Returns [] for unparseable source."
  [source-str & {:keys [file]}]
  (or (r/rescue
       []
       (->> (iterate z/right (z/of-string source-str {:track-position? true}))
            (take-while some?)
            (filter defn-form?)
            (keep #(hit-for file %))
            vec))
      []))

;; =============================================================================
;; IO — file -> hits (recipes.core/run-recipe dispatch target)
;; =============================================================================

(defn scan-file
  "Read `file`, run `scan-source` over it.
   Input:  {:file str}
   Output: vec of hit maps, or {:error str} when unreadable."
  [{:keys [file]}]
  (if (str/blank? (str file))
    {:error "param-object scan-file: missing :file param"}
    (if-let [src (r/rescue nil (slurp file))]
      (scan-source src :file file)
      {:error (str "Unreadable file: " file)})))
