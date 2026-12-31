;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.plugin.ref-scan
  "IRefScan implementation combining Carto cut edges with live clj-kondo
   references. Either probe may abstain independently; returned evidence names
   its probe so confidence remains honest in the pure consumer index."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.read.cut-edges :as cut-edges]
            [hive-carto.carto-editing.kondo-cache :as kondo]
            [hive-carto.relocate.core.sigma :as sigma]
            [hive-carto.relocate.port :as port]
            [hive-shape.parse.anchor :as anchor]))

(defn- repo-paths [{:keys [:repo/root :repo/source-roots]}]
  (if (seq source-roots)
    (mapv #(str root "/" %) source-roots)
    [root]))

(defn- claimed? [sig x]
  (let [s (some-> x str)]
    (and (not (str/blank? s))
         (not= s (sigma/apply-sigma sig s)))))

(defn- qn [ns-name var-name]
  (when (and ns-name var-name)
    (some-> (anchor/qn-anchor ns-name var-name)
            anchor/anchor->qn)))

(defn- source-qns [analysis sig]
  (->> (:var-definitions analysis)
       (keep (fn [d]
               (when (claimed? sig (:ns d))
                 (qn (:ns d) (:name d)))))
       distinct sort vec))

(defn- row-of [m]
  (let [row (or (:row m) (:line m))]
    (when (and (integer? row) (pos? row)) row)))

(defn- evidence [probe from to m]
  (cond-> {:ref/probe probe :ref/to (str to)}
    (not (str/blank? (str from))) (assoc :ref/from (str from))
    (not (str/blank? (str (:filename m)))) (assoc :ref/file (str (:filename m)))
    (row-of m) (assoc :ref/line (row-of m))))

(defn- kondo-evidence [analysis sig]
  (let [var-refs
        (keep (fn [u]
                (when (claimed? sig (:to u))
                  (when-let [to (qn (:to u) (:name u))]
                    (evidence :kondo-ref (or (qn (:from u) (:from-var u)) (:from u)) to u))))
              (:var-usages analysis))
        ns-refs
        (keep (fn [u]
                (when (claimed? sig (:to u))
                  (evidence :kondo-ref (:from u) (:to u) u)))
              (:namespace-usages analysis))]
    (->> (concat var-refs ns-refs)
         distinct
         (sort-by (juxt :ref/from :ref/to :ref/file :ref/line))
         vec)))

(defn- candidate-nses [analysis]
  (into #{}
        (comp (keep identity) (map str))
        (concat (map :name (:namespace-definitions analysis))
                (map :ns (:var-definitions analysis))
                (map :from (:var-usages analysis)))))

(defn- qn-ns [x]
  (some-> x str anchor/parse-anchor anchor/anchor->ns))

(defn- cut-evidence [cut-result analysis]
  (let [candidate (candidate-nses analysis)]
    (->> (get-in cut-result [:ok :inbound])
         (keep (fn [{:keys [from to] :as edge}]
                 (when (and from to (contains? candidate (qn-ns from)))
                   (evidence :cut-edge from to edge))))
         distinct
         (sort-by (juxt :ref/from :ref/to))
         vec)))

(defrecord RefScanner [analyze-fn cut-result]
  port/IRefScan
  (-dangling-refs [_ repo sig]
    (let [analysis (analyze-fn (repo-paths repo))]
      (if (:error analysis)
        []
        (into (kondo-evidence analysis sig)
              (cut-evidence @cut-result analysis))))))

(defn ->ref-scanner
  "Build a scanner for one source relocation. Options permit deterministic
   tests: :analyze-fn and :cut-edge-fn. Cut analysis is delayed and shared by
   every candidate repo."
  ([source-repo sig] (->ref-scanner source-repo sig {}))
  ([source-repo sig {:keys [analyze-fn cut-edge-fn]
                     :or {analyze-fn kondo/analyze
                          cut-edge-fn cut-edges/compute-cut-edges}}]
   (let [analysis (analyze-fn (repo-paths source-repo))
         qns      (if (:error analysis) [] (source-qns analysis sig))]
     (->RefScanner
      analyze-fn
      (delay (if (seq qns)
               (cut-edge-fn {:qns qns :scope nil})
               {:error :empty-qns}))))))
