(ns hive-carto.artisan.carto.algebra.cancellation
  (:require [clojure.set :as set]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-spi.log.ports :as log]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as s]))

(declare pair-cancels? last-replace-form-indexes require-pair-drop-indexes simplify)

(defn pair-cancels?
  "True iff atomic ops `x` and `y` cancel each other.

   Recognised cancellations:
     - :patch/add-require    + :patch/remove-require   same {:file :ns}
     - :patch/remove-require + :patch/add-require      same {:file :ns}"
  [x y]
  (let [xv (:adt/variant x)
        yv (:adt/variant y)]
    (cond
      (and (= xv :patch/add-require) (= yv :patch/remove-require))
      (and (= (:file x) (:file y)) (= (:ns x) (:ns y)))

      (and (= xv :patch/remove-require) (= yv :patch/add-require))
      (and (= (:file x) (:file y)) (= (:ns x) (:ns y)))

      :else false)))

(defn last-replace-form-indexes
  "Walk indexed flat ops; for each `:patch/replace-form` qn, remember
   only the LAST occurrence index. Returns a set of indexes to DROP
   (every replace-form except the last per qn)."
  [indexed]
  (let [last-by-qn (reduce
                    (fn [acc [i op]]
                      (if (= :patch/replace-form (:adt/variant op))
                        (assoc acc (:qn op) i)
                        acc))
                    {}
                    indexed)
        keep-set   (set (vals last-by-qn))]
    (->> indexed
         (filter (fn [[_ op]]
                   (= :patch/replace-form (:adt/variant op))))
         (map first)
         (remove keep-set)
         set)))

(defn require-pair-drop-indexes
  "Walk indexed flat ops; whenever a require-add and require-remove with
   the same `{:file :ns}` both appear (any order), mark BOTH indexes for
   drop. Each op participates in at most one cancellation."
  [indexed]
  (let [require-ops (filter (fn [[_ op]]
                              (#{:patch/add-require :patch/remove-require}
                               (:adt/variant op)))
                            indexed)]
    (loop [remaining require-ops
           consumed  #{}]
      (if (empty? remaining)
        consumed
        (let [[i op] (first remaining)]
          (if (contains? consumed i)
            (recur (rest remaining) consumed)
            (let [partner (some (fn [[j op']]
                                  (when (and (not= i j)
                                             (not (contains? consumed j))
                                             (pair-cancels? op op'))
                                    j))
                                (rest remaining))]
              (if partner
                (recur (rest remaining) (conj consumed i partner))
                (recur (rest remaining) consumed)))))))))

(defn simplify
  "Cancel inverse-pair ops in `patch`. Pure; returns a new CartoPatch.

   Cancellation rules:
     1. `:patch/add-require` + `:patch/remove-require` with the same
        `{:file :ns}` (in either order) → both dropped.
     2. Multiple `:patch/replace-form` ops on the same `:qn` → keep only
        the LAST (later writes shadow earlier writes).

   Example:
     (simplify
       (concat-patch
         (carto-patch :patch/replace-form {:qn \"a/x\" :new-body \"v1\"})
         (carto-patch :patch/replace-form {:qn \"a/x\" :new-body \"v2\"})
         (carto-patch :patch/add-require    {:file \"a.clj\" :ns \"x\" :as nil})
         (carto-patch :patch/remove-require {:file \"a.clj\" :ns \"x\"})))
       => only the v2 replace-form survives.

   Other ops (insert/delete/create/alias/insert-declare) pass through
   untouched — their cancellation needs pre-state and is out of scope
   for phase-1 algebra."
  [patch-in]
  (let [flat     (patch/flatten-patch patch-in)
        indexed  (vec (map-indexed vector flat))
        drop-rep (last-replace-form-indexes indexed)
        drop-req (require-pair-drop-indexes indexed)
        drop-set (set/union drop-rep drop-req)
        kept     (->> indexed
                      (remove (fn [[i _]] (contains? drop-set i)))
                      (mapv second))]
    (when (seq drop-set)
      (log/debug "patch-algebra/simplify: dropped" (count drop-set) "of"
                 (count flat) "ops"))
    (apply patch/concat-patch kept)))

(m/=> pair-cancels? [:=> [:cat s/Patch s/Patch] :boolean])

(m/=> last-replace-form-indexes [:=> [:cat [:sequential s/IndexedOp]] [:set :int]])

(m/=> require-pair-drop-indexes [:=> [:cat [:sequential s/IndexedOp]] [:set :int]])

(m/=> simplify [:=> [:cat s/Patch] s/Patch])
