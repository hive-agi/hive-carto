;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.require-merge
  "Pure calculation: what an :add-require does to a source whose ns form may
   ALREADY require the target namespace.

   CARTO-TX-SPLICE-REVERT instance 3: add-require matched an existing libspec
   by :ns alone, wrote nothing, and the transaction still counted
   `requires-added 1` -- the requested `:as` alias was silently dropped. The
   decision is made here, explicitly, before any write:

     {:action :absent}                      ns not required: append as usual
     {:action :noop   :reason kw}           everything requested already there
     {:action :merge  :new-content s ...}   requested :as / :refer folded into
                                            the existing entry (other keys kept)
     {:action :refuse :reason kw ...}       a DIFFERENT :as, or an entry that
                                            cannot be rewritten losslessly

   No IO: the caller reads the file and writes :new-content."
  (:require [rewrite-clj.zip :as z]
            [hive-dsl.result :as r]
            [hive-shape.emit.ns-spec :as ns-spec]))

;; =============================================================================
;; L0 -- libspec location
;; =============================================================================

(defn existing-libspec
  "zloc at the :require libspec for `target-ns` in `source`, or nil when the
   ns form, the :require clause or the entry is absent (or source unparsable)."
  [source target-ns]
  (some-> (r/rescue nil (z/of-string source))
          ns-spec/zloc->ns-form
          ns-spec/require-clause-loc
          (ns-spec/libspec-loc target-ns)))

(defn- lossless-map?
  "True when `m` (libspec->map of `loc`) carries every option the entry has.
   libspec->map keeps only :as and :refer; rewriting an entry that also holds
   :rename / :as-alias / :exclude from `m` would drop those options."
  [loc m]
  (or (= :token (z/tag loc))
      (let [n (count (r/rescue [] (z/sexpr loc)))]
        (= n (+ 1 (* 2 (count (dissoc m :ns))))))))

;; =============================================================================
;; L1 -- pure fold of a request into an existing libspec map
;; =============================================================================

(defn- requested-refers [refer]
  (cond (keyword? refer) refer
        (seq refer)      (mapv str refer)
        :else            nil))

(defn fold-request
  "Pure: fold a requested {:as :refer} into the EXISTING libspec map `have`.
   Returns {:action :noop|:merge|:refuse ...}; :merge carries :libspec."
  [have {:keys [as refer]}]
  (let [as       (some-> as str)
        want     (requested-refers refer)
        have-as  (:as have)
        have-ref (:refer have)]
    (cond
      (and (nil? (:ns have)) (or as want))
      {:action :refuse :reason :unmergeable-libspec}

      (and as have-as (not= as have-as))
      {:action :refuse :reason :alias-conflict :have-as have-as}

      :else
      (let [add-as?  (boolean (and as (not have-as)))
            ref-adds (cond
                       (nil? want)       nil
                       (= :all have-ref) nil
                       (keyword? want)   (when-not (= want have-ref) want)
                       :else             (not-empty
                                          (vec (remove (set (when (vector? have-ref) have-ref))
                                                       want))))]
        (if (or add-as? ref-adds)
          {:action  :merge
           :added   (cond-> {} add-as? (assoc :as as) ref-adds (assoc :refer ref-adds))
           :libspec (cond-> have
                      add-as?             (assoc :as as)
                      (keyword? ref-adds) (assoc :refer ref-adds)
                      (vector? ref-adds)  (assoc :refer (into (if (vector? have-ref) have-ref [])
                                                              ref-adds)))}
          {:action :noop :reason :already-required})))))

;; =============================================================================
;; L2 -- plan over source text
;; =============================================================================

(defn plan
  "Decide what `{:ns :as :refer}` does to `source`. See ns docstring."
  [source {:keys [ns] :as request}]
  (if-let [loc (existing-libspec source ns)]
    (let [have     (ns-spec/libspec->map loc)
          decision (fold-request have request)]
      (cond
        (not= :merge (:action decision))
        decision

        (not (lossless-map? loc have))
        {:action :refuse :reason :unmergeable-libspec}

        :else
        (assoc decision :new-content
               (z/root-string (ns-spec/replace-spec loc (:libspec decision))))))
    {:action :absent}))
