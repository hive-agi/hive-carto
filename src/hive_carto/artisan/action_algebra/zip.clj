;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.zip
  "Read-only rewrite-clj zipper primitives: parsing a source, reading a loc as
   data, child locs and head symbols. Depends on rewrite-clj and hive-dsl only."
  (:require [hive-dsl.result :as r]
            [rewrite-clj.zip :as z]
            [malli.core :as m]))

(defn loc?
  "True when `x` is a rewrite-clj zipper loc: a plain clojure.zip loc (a
   vector carrying `:zip/make-node` metadata) or a position-tracked loc (a map
   marked `:rewrite-clj.custom-zipper.core/custom?`)."
  [x]
  (boolean
   (or (and (vector? x) (contains? (meta x) :zip/make-node))
       (and (map? x) (:rewrite-clj.custom-zipper.core/custom? x)))))

(m/=> loc? [:=> [:cat :any] :boolean])

(def Loc
  "A rewrite-clj zipper loc, plain or position-tracked. Generates the root of
   a real defn."
  [:fn {:gen/elements [(z/of-string "(defn f [x] (let [y 1] (+ x y)))")
                       (z/of-string "(defn g [a b] (swap! st inc) (+ a b))")
                       (z/of-string "(defn h [x] (if x (inc x) 0))" {:track-position? true})]}
   loc?])

(defn result-of
  "Schema of a hive-dsl Result whose ok value satisfies `schema`:
   {:ok value} or {:error qualified-keyword ...}."
  [schema]
  [:or [:map [:ok schema]] [:map [:error :qualified-keyword]]])

(m/=> result-of [:=> [:cat :any] vector?])

(defn parse
  "Result of the loc of the first form of `source`. Error
   `:source/unreadable` when it does not parse."
  [source]
  (r/try-effect* :source/unreadable (z/of-string source)))

(m/=> parse [:=> [:cat :string] (result-of Loc)])

(defn single-form
  "Result of the loc of the only form in `source`. Errors:
   `:source/unreadable`, `:source/not-one-form`."
  [source]
  (r/let-ok [root (parse source)]
    (if (and root (nil? (z/right root)))
      (r/ok root)
      (r/err :source/not-one-form {}))))

(m/=> single-form [:=> [:cat :string] (result-of Loc)])

(defn sexpr
  "Result of the sexpr of `zloc`. Error `:zip/unreadable-form` when it does
   not read as data."
  [zloc]
  (r/try-effect* :zip/unreadable-form (z/sexpr zloc)))

(m/=> sexpr [:=> [:cat Loc] (result-of :any)])

(defn safe-sexpr
  "The ok value of `(sexpr zloc)`, nil for an error."
  [zloc]
  (:ok (sexpr zloc)))

(m/=> safe-sexpr [:=> [:cat Loc] :any])

(defn children
  "Immediate child locs of `loc`, left to right, skipping whitespace and
   comments; nil for a leaf. Reader-discarded forms are children."
  [loc]
  (some->> (z/down loc)
           (iterate z/right)
           (take-while some?)))

(m/=> children [:=> [:cat Loc] [:maybe [:sequential Loc]]])

(defn head-sym
  "Unqualified head symbol of a list or `#()` loc, or nil. `clojure.core/when`
   and `when` give the same head."
  [loc]
  (when (contains? #{:list :fn} (z/tag loc))
    (let [s (some-> (z/down loc) safe-sexpr)]
      (when (symbol? s) (symbol (name s))))))

(defn core-head
  "Head symbol of a list loc when it is bare or `clojure.core`-qualified,
   unqualified; nil otherwise. `clojure.core/reify` and `reify` give `reify`,
   `s/defn` gives nil."
  [loc]
  (when (= :list (z/tag loc))
    (let [s (some-> (z/down loc) safe-sexpr)]
      (when (and (symbol? s) (contains? #{nil "clojure.core"} (namespace s)))
        (symbol (name s))))))

(m/=> core-head [:=> [:cat Loc] [:maybe :symbol]])

(m/=> head-sym [:=> [:cat Loc] [:maybe :symbol]])
