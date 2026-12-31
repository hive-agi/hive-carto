;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.clusterers.constraint
  "U5.1 IGraphClusterer adapter — constraint-solver layout.

   Wraps `solver/solve` behind the `IGraphClusterer` protocol so
   `suggest-extraction` can drive it through the standard
   `:clusterer {:type :constraint-solver}` config path. No new
   knobs are exposed on the protocol surface itself; tunables flow
   through the adapter's constructor and into `solver/solve`.

   ## Wiring
   Loaded by `cartography.handlers.composites` (side-effect require)
   so the `defmethod p/make-clusterer :constraint-solver` registers
   at boot. Without that require the multimethod registry stays
   empty and dispatch returns `:unknown-algorithm`.

   ## Constructor knobs
   The full `cfg` map passed to `make-clusterer` is captured and
   merged into solver opts at `cluster` time. This lets the caller
   specify constraint inputs once at config time:

       {:type           :constraint-solver
        :max-coupling   5
        :max-public    12
        :size-lo      100
        :size-hi      200
        :pinned-of    {qn → label}
        :strata       {qn → int}
        :effects-of   {qn → #{tag}}
        :loc-of       {qn → loc-int}
        :weights      {...}
        :iterations  2000
        :seed          42
        :temperature  {:t0 1.0 :alpha 0.95 :min 1.0e-3}
        :pinned-source \"current-ns\"   ; stay-bucket label}

   ## Output
   Per `IGraphClusterer/cluster` contract: a seq of `#{qn}` sets,
   each between `[min-size, max-size]`. The pinned-source bucket
   (if any) is excluded — those qns stay put, they are not
   candidates for extraction."
  (:require [hive-carto.artisan.carto.suggest.protocols :as p]
            [hive-carto.artisan.carto.suggest.solver :as solver]))

(defrecord ConstraintSolver [cfg]
  p/IGraphClusterer
  (cluster [_ graph opts]
    (let [merged (merge cfg opts)
          sol    (solver/solve graph merged)]
      (solver/solution->clusters sol merged))))

(defmethod p/make-clusterer :constraint-solver
  [cfg]
  (->ConstraintSolver cfg))
