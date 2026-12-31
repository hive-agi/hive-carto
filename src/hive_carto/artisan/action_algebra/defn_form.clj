;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.defn-form
  "The `defn` form layout over rewrite-clj locs: the defn predicate and the
   arities of a defn."
  (:require [hive-carto.artisan.action-algebra.zip :refer [children core-head single-form Loc result-of]]
            [malli.core :as m]
            [hive-dsl.result :as r]
            [rewrite-clj.zip :as z]))

(def defn-heads
  "Unqualified head symbols that open a defn, public and private."
  '#{defn defn-})

(defn defn-loc?
  "True when `loc` is a list whose head is one of `defn-heads`, bare or
   `clojure.core`-qualified."
  [loc]
  (boolean
   (and loc
        (contains? defn-heads (core-head loc)))))

(m/=> defn-loc? [:=> [:cat [:maybe Loc]] :boolean])

(defn defn-root
  "Result of the loc of the only form of `source`, which must be a defn.
   Errors: `:source/unreadable`, `:source/not-one-form`, `:source/not-a-defn`."
  [source]
  (r/let-ok [root (single-form source)]
    (if (defn-loc? root)
      (r/ok root)
      (r/err :source/not-a-defn {}))))

(m/=> defn-root [:=> [:cat :string] (result-of Loc)])

(defn- unwrap-meta
  "The form a `^meta form` loc annotates; `loc` itself when it carries no
   metadata."
  [loc]
  (if (= :meta (z/tag loc))
    (recur (z/rightmost (z/down loc)))
    loc))

(defn- arity
  "The arity value map of the arity container `loc` at `path` whose arglist is
   its first child vector (metadata unwrapped), or nil when it has none. Body
   forms follow the arglist, excluding reader-discarded forms and a leading
   condition map that is not the last form."
  [loc path]
  (let [indexed (map-indexed vector (children loc))
        [[_ arg-loc] & after] (drop-while (fn [[_ c]] (not= :vector (z/tag (unwrap-meta c))))
                                          indexed)
        forms (remove (fn [[_ c]] (= :uneval (z/tag c))) after)
        forms (if (and (next forms) (= :map (z/tag (second (first forms)))))
                (rest forms)
                forms)]
    (when arg-loc
      {:loc loc
       :path path
       :arglist (unwrap-meta arg-loc)
       :body (mapv (fn [[idx c]] {:loc c :path (conj path idx)}) forms)})))

(defn arities
  "Every arity of the defn `root`, in source order, as value maps
   {:loc :path :arglist :body}. `:loc`/`:path` address the arity
   container (the defn for a single arity, else each arity list); `:arglist`
   is the arglist vector with metadata unwrapped; `:body` holds {:loc :path}
   for each body form, without reader-discarded forms or a leading condition
   map. Paths are non-trivia child indices from `root`. [] for a non-defn."
  [root]
  (let [kids (children root)
        vector-kid? #(= :vector (z/tag (unwrap-meta %)))
        arity-list? #(and (= :list (z/tag %)) (some-> (z/down %) vector-kid?))]
    (cond
      (not (defn-loc? root)) []
      (some vector-kid? kids) [(arity root [])]
      :else (into [] (keep-indexed (fn [idx kid]
                                     (when (arity-list? kid) (arity kid [idx]))))
                  kids))))

(def Arity
  "One arity value map of `arities`."
  [:map {:closed true}
   [:loc Loc]
   [:path [:vector nat-int?]]
   [:arglist Loc]
   [:body [:vector [:map [:loc Loc] [:path [:vector nat-int?]]]]]])

(m/=> arities [:=> [:cat Loc] [:vector Arity]])
