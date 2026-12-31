;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.plugin.layering
  "INsLayering realization over the artisan ns-declaration parser
   (artisan.carto.plan.ns-refs/parse-source-ns-decl) — the ground-truth
   :require edges of each source file, restricted to the moved namespace set.

   Reads ns declarations directly, so it works on an unscanned cross-repo
   source; a carto-KG-backed provider over scanned :depends-on edges is a
   drop-in replacement behind INsLayering."
  (:require [hive-carto.relocate.port :as port]
            [hive-carto.artisan.carto.plan.ns-refs :as ns-refs]))

(defn- required-nses
  "The set of namespaces `file` requires, as strings."
  [file]
  (->> (:requires (ns-refs/parse-source-ns-decl file))
       (keep :ns)
       (map str)
       set))

(defrecord CartoLayering []
  port/INsLayering
  (-ns-deps [_ _repo ns-files]
    (let [moved (into #{} (comp (map first) (filter some?) (map str)) ns-files)]
      (into {}
            (map (fn [[from-ns file]]
                   [(str from-ns)
                    (->> (required-nses file)
                         (filter moved)
                         (remove #{(str from-ns)})
                         sort vec)]))
            ns-files))))

(defn ->layering
  "An INsLayering that reads ns :require declarations from source."
  []
  (->CartoLayering))
