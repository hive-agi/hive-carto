(ns ^:typed.clojure hive-carto.carto-editing.typed-locate-leaf
  "Typed tier for locate-leaf: LeafPos/LeafLoc aliases PROJECTED from the malli
   schemas (hive-spi.schema.typed/schema->type — single-source, MALLI-P5 lever)
   + annotated wrappers over the pure locate fns. Check: clojure -M:typed."
  (:require [typed.clojure :as t]
            [hive-carto.carto-editing.locate-leaf :as ll]
            [hive-shape.parse.edn :as pe]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; Projections of locate-leaf.schema/LeafPos + LeafLoc via schema->type:
(t/defalias LeafPos
  (t/HMap :mandatory {:key-line t/AnyInteger :key-col t/AnyInteger
                      :val-line t/AnyInteger :val-col t/AnyInteger
                      :key-str t/Str :val-str t/Str}))

(t/defalias LeafLoc
  (t/HMap :mandatory {:file t/Str :line t/AnyInteger :col t/AnyInteger
                      :form-text t/Str}
          :optional  {:leaf? t/Bool :target-line t/AnyInteger
                      :target-col t/AnyInteger}))

(t/ann hive-carto.carto-editing.locate-leaf/qn->key-path [t/Str :-> t/Str])
(t/ann hive-shape.parse.edn/locate-key-path
       (t/IFn [t/Str t/Str :-> (t/U nil LeafPos)]
              [t/Str t/Str (t/U nil (t/Map t/Any t/Any)) :-> (t/U nil LeafPos)]))

(t/ann typed-key-path-roundtrip [t/Str :-> t/Str])
(defn typed-key-path-roundtrip
  "Type-checked exemplar: qn->key-path composes as Str -> Str."
  [qn]
  (ll/qn->key-path (ll/qn->key-path qn)))

(t/ann typed-locate [t/Str t/Str :-> (t/U nil t/Str)])
(defn typed-locate
  "Type-checked exemplar: a located leaf's value text, or nil."
  [src kpath]
  (when-let [pos (pe/locate-key-path src kpath)]
    (:val-str pos)))