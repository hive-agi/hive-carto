;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.inline-form.rewrite
  "Call-site rewrite for the inline-form recipe: replaces every call of the
   inlined fn in a caller's text with a let-bound inline of the matching
   arity. Every refusal is a LOUD `{:error kw :reason str}` map (honesty
   axiom).

   Pure — text in, text out; no KG reads, no disk, no patch construction.
   Split out of `hive-carto.artisan.carto.recipes.inline-form`, which keeps a
   delegating var alias for `inline-call-sites`."
  (:require [clojure.string :as str]
            [rewrite-clj.parser :as parser]
            [rewrite-clj.zip :as z]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.artisan.carto.recipes.inline-form.classify :refer [non-ws-node?]]))

(defn- call-arg-strings
  "Original-text strings of a list zipper's arguments (children after the
   head), whitespace dropped."
  [list-zloc]
  (loop [c (some-> (z/down list-zloc) z/right), acc []]
    (if (nil? c)
      acc
      (recur (z/right c) (cond-> acc (non-ws-node? c) (conj (z/string c)))))))

(defn- inline-replacement-str
  "Build the let-binding inline of one call site against a single arity map
   `{:params [str] :variadic? bool [:rest str] :body-text str}`:

   - non-variadic: `(let [p1 a1 p2 a2 ...] body)`. Zero-params → `(do body)`.
   - variadic:    `(let [p1 a1 ... rest (list aN aN+1 ...)] body)`,
                   or `... rest nil)` when the call has no rest args. This
                   preserves Clojure's natural argument-evaluation order
                   because `let` evaluates bindings left-to-right.

   Each argument is bound exactly once — the behaviour-preservation
   guarantee carries through to the variadic case."
  [{:keys [params variadic? rest body-text]} arg-strs]
  (let [fixed-n    (count params)
        fixed-args (take fixed-n arg-strs)
        rest-args  (drop fixed-n arg-strs)]
    (cond
      (and (empty? params) (not variadic?))
      (str "(do " body-text ")")

      variadic?
      (let [rest-expr     (if (seq rest-args)
                            (str "(list " (str/join " " rest-args) ")")
                            "nil")
            binding-pairs (concat (interleave params fixed-args)
                                  [rest rest-expr])]
        (str "(let [" (str/join " " binding-pairs) "] " body-text ")"))

      :else
      (str "(let [" (str/join " " (interleave params arg-strs)) "] "
           body-text ")"))))

(defn- find-arity-for-call
  "Match an n-arg call against `arities`. Prefers an exact fixed-arity
   match; falls back to a variadic arity whose fixed-count is ≤ n.
   Returns the matching arity map, else `{:error :no-matching-arity
   :reason str}` — a LOUD reverse-report listing the available arities so
   the caller can read why the inline refused (action-algebra honesty
   axiom: never lie about reversibility)."
  [arities n]
  (let [fixed-match (first (filter #(and (not (:variadic? %))
                                         (= n (count (:params %)))) arities))
        var-match   (first (filter #(and (:variadic? %)
                                         (>= n (count (:params %)))) arities))]
    (or fixed-match
        var-match
        {:error  :no-matching-arity
         :reason (str "no arity matches " n "-arg call; defn has arities "
                      (pr-str (mapv (fn [a] (cond-> {:fixed (count (:params a))}
                                              (:variadic? a) (assoc :variadic? true)))
                                    arities)))})))

(defn inline-call-sites
  "Rewrite every call `(short-name args...)` in `caller-text` to its
   let-bound inline. Two signatures:

   - 4-arg (back-compat single fixed arity):
       (inline-call-sites caller-text short-name params body-text)

   - 3-arg (multi-arity / variadic):
       (inline-call-sites caller-text short-name arities)
     where `arities` is the parsed `:arities` vec from
     `parse-inlinable-defn` — each entry `{:params :variadic? [:rest]
     :body-text}`. The dispatcher chooses the matching arity by arg-count
     at each call site.

   Returns `{:new-text str :rewrote n}` or `{:error kw :reason str}`.
   Refusals are LOUD (honesty axiom): a non-call (value) reference cannot
   be inlined without breaking the delete-the-def step; a call whose
   arg-count matches no arity surfaces `:no-matching-arity` (or, in the
   single-arity legacy path, `:arity-mismatch`). Matches the symbol the
   same way `rename-recipe/rename-in-form-text` does (bare / aliased / qualified, by
   short name)."
  ([caller-text short-name params body-text]
   (inline-call-sites caller-text short-name
                      [{:params params :body-text body-text :variadic? false}]))
  ([caller-text short-name arities]
   (let [single-fixed? (and (= 1 (count arities))
                            (not (:variadic? (first arities))))]
     (loop [zloc    (z/of-string caller-text)
            rewrote 0]
       (if (z/end? zloc)
         {:new-text (z/root-string zloc) :rewrote rewrote}
         (let [head  (when (= :list (z/tag zloc)) (z/down zloc))
               call? (and head (= :token (z/tag head))
                          (symbol? (rescue nil (z/sexpr head)))
                          (= short-name (name (z/sexpr head))))]
           (cond
             call?
             (let [args (call-arg-strings zloc)
                   a    (find-arity-for-call arities (count args))]
               (cond
                 (:error a)
                 (if single-fixed?
                   ;; back-compat error kw for the single-arity legacy path
                   {:error :arity-mismatch :reason (:reason a)}
                   a)

                 :else
                 (recur (z/next (z/replace zloc
                                  (parser/parse-string
                                   (inline-replacement-str a args))))
                        (inc rewrote))))

             (and (= :token (z/tag zloc))
                  (symbol? (rescue nil (z/sexpr zloc)))
                  (= short-name (name (z/sexpr zloc))))
             {:error  :non-call-reference
              :reason "symbol appears outside a call position; cannot delete def safely"}

             :else (recur (z/next zloc) rewrote))))))))
