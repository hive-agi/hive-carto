;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.sigma
  "The relocation functor sigma — an invertible, longest-prefix-first,
   token-boundary-aware namespace prefix rename.

     prefix-sigma  {from to ...} | ([from to] ...) -> Sigma
     apply-sigma   Sigma, ns-or-qn string          -> string
     invert-sigma  Sigma                           -> Sigma
     invertible?   Sigma                           -> boolean
     rewrite-text  Sigma, source text              -> source text

   `prefix-sigma` admits only invertible sigmas, so for every Sigma it returns,
   (apply-sigma (invert-sigma s) (apply-sigma s x)) = x.

   Pure. No IO."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-carto.relocate.core.schema :as schema]))

;; ---------------------------------------------------------------------------
;; construction
;; ---------------------------------------------------------------------------

(defn- ->sigma
  "Build a Sigma from [from to] pairs WITHOUT checking invertibility, ordered
   longest from-prefix first so the most specific prefix wins. Blank
   from-prefixes are dropped."
  [pairs]
  {:sigma/prefix-map
   (->> (seq pairs)
        (map (fn [[f t]] [(str f) (str t)]))
        (remove (fn [[f _]] (str/blank? f)))
        (sort-by (fn [[f _]] (- (count f))))
        vec)})

(defn invert-sigma
  "Swap every [from to] pair. Order is re-derived (longest new-from first)."
  [{:keys [:sigma/prefix-map]}]
  (->sigma (map (fn [[f t]] [t f]) prefix-map)))

;; ---------------------------------------------------------------------------
;; boundary-aware matching
;; ---------------------------------------------------------------------------

(defn- prefix-hit?
  "True when `s` is exactly `p` or continues past `p` at a namespace-segment
   boundary (`.` or `/`)."
  [^String s ^String p]
  (and (str/starts-with? s p)
       (or (= (count s) (count p))
           (let [c (.charAt s (count p))]
             (or (= c \.) (= c \/))))))

(defn apply-sigma
  "Rename one namespace/qualified-name string under `sigma`. The first (longest)
   from-prefix that hits at a segment boundary is replaced; if none hit, `s` is
   returned unchanged. Applies at most one pair."
  [{:keys [:sigma/prefix-map]} s]
  (let [s (str s)]
    (or (some (fn [[f t]]
                (when (prefix-hit? s f)
                  (str t (subs s (count f)))))
              prefix-map)
        s)))

(defn invertible?
  "True when the forward rename is injective, so the inverse recovers every
   input. Non-invertible when one pair's to-prefix is a segment-prefix of
   another pair's to-prefix WITHOUT the from-prefixes nesting by the identical
   remainder — then two distinct sources collide on one target and the inverse
   loses one. The check is pairwise: exact for one- and two-pair sigmas,
   conservative (may refuse an otherwise-safe sigma) for three or more."
  [{:keys [:sigma/prefix-map]}]
  (every?
   (fn [[fi ti]]
     (every?
      (fn [[fj tj]]
        (or (not (prefix-hit? tj ti))
            (and (prefix-hit? fj fi)
                 (= (subs tj (count ti)) (subs fj (count fi))))))
      prefix-map))
   prefix-map))

(defn prefix-sigma
  "Build a Sigma from a {from-prefix to-prefix} map (or seq of [from to] pairs),
   ordered longest from-prefix first. Blank from-prefixes are dropped.
   Throws :relocate/sigma-not-invertible when the pairs do not round-trip."
  [from->to]
  (let [sigma (->sigma from->to)]
    (when-not (invertible? sigma)
      (throw (ex-info "sigma is not invertible"
                      {:type :relocate/sigma-not-invertible
                       :sigma/prefix-map (:sigma/prefix-map sigma)})))
    sigma))

;; ---------------------------------------------------------------------------
;; source-text rewrite
;; ---------------------------------------------------------------------------

(def ^:private token-tail
  "Chars that continue a symbol token to the RIGHT of a from-prefix."
  (into #{} "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789.*+!-_?$%&=<>'"))

(def ^:private token-head
  "Chars that, immediately LEFT of a from-prefix, prove the prefix is interior
   to a longer token. Excludes the reader chars `'` `#` `:`, which precede a
   token rather than continue one."
  (into #{} "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789.*+!-_?$%&=<>/"))

(defn- boundary-before?
  [^String text ^long i]
  (or (zero? i)
      (not (token-head (.charAt text (dec i))))))

(defn- boundary-after?
  [^String text ^long end ^long n]
  (or (= end n)
      (let [c (.charAt text end)]
        (or (= c \.) (= c \/) (not (token-tail c))))))

(defn- hit-at
  [^String text ^long i ^long n prefix-map]
  (some (fn [[^String f t]]
          (let [end (+ i (.length f))]
            (when (and (<= end n)
                       (.startsWith text f i)
                       (boundary-after? text end n))
              [f t])))
        prefix-map))

(defn rewrite-text
  "Rewrite every token-boundary occurrence of each from-prefix in `text` to its
   to-prefix, longest-first, in one left-to-right pass; a rewritten region is
   never rescanned. A hit requires a non-token char (or start) before the prefix
   AND a segment boundary (`.`/`/`), end-of-text, or non-token char after it."
  [{:keys [:sigma/prefix-map]} text]
  (let [^String text (str text)
        n (.length text)]
    (loop [i 0, out (StringBuilder.)]
      (if (>= i n)
        (str out)
        (if-let [[^String f ^String t] (when (boundary-before? text i)
                                         (hit-at text i n prefix-map))]
          (recur (+ i (.length f)) (.append out t))
          (recur (inc i) (.append out (.charAt text i))))))))

;; ---------------------------------------------------------------------------
;; m/=> contract spine
;; ---------------------------------------------------------------------------

(m/=> prefix-sigma [:=> [:cat :any] schema/Sigma])
(m/=> invert-sigma [:=> [:cat schema/Sigma] schema/Sigma])
(m/=> invertible?  [:=> [:cat schema/Sigma] :boolean])
(m/=> apply-sigma  [:=> [:cat schema/Sigma :string] :string])
(m/=> rewrite-text [:=> [:cat schema/Sigma :string] :string])
