;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.homoiconic
  "Fixture derive hook — a THIN CALLER over the src homoiconic lowerings in
   `action-algebra.derive`. Maps a fixture case's `:derive <kind>` to a plan
   ctx built from before/ source-as-data, dispatching to the pure src
   derivations: rename -> `derive/derive-rename-lowered`; extract-effect ->
   `derive/extract-effect-bodies`.

   The derivations (and their rewrite-clj helpers `rename-sym`,
   `top-level-forms`, `form-refs?`, `split-qn`) moved to src so the live
   `resolve-ctx` boundary, the carto recipes and this harness share ONE home
   (AA-DERIVE-CONSOLIDATE). This ns is now only the OCP dispatch surface the
   fixture harness calls — it holds no rewrite-clj logic of its own."
  (:require [hive-carto.artisan.action-algebra.derive :as derive]))

(defmulti derive-ctx
  "Build a plan ctx from before/ source for a fixture case that declares
   `:derive <kind>` instead of hand-supplying bodies. Dispatch on kind."
  (fn [kind _plan _before] kind))

(defmethod derive-ctx :rename
  [_ {:keys [action ctx]} before]
  (let [qn  (:qn action)
        rel (get-in ctx [:file-of qn])
        txt (get before rel)
        derived (derive/derive-rename-lowered {:text txt :qn qn :new-name (:new-name action) :rel rel})]
    (merge-with merge (or ctx {}) derived)))

;; extract-effect-to-boundary: COMPUTE the pure source body + the hoisted
;; boundary form from before/ source-as-data (derive/extract-effect-bodies, the
;; same fn the live resolve-ctx uses). The :ctx supplies only :file-of plumbing
;; (qn + boundary-ns paths); the bodies are derived, never hand-supplied.
;; :source[qn] is harvested so the snapshot inverse stays byte-exact.
(defmethod derive-ctx :extract-effect
  [_ {:keys [action ctx]} before]
  (let [qn          (:qn action)
        bns         (:boundary-ns action)
        [_ns-part short] (derive/split-qn qn)
        rel         (get-in ctx [:file-of qn])
        file-text   (get before rel)
        defn-text   (:text (first (filter #(= (:name %) short) (derive/top-level-forms file-text))))
        {:keys [pure-body boundary-body]}
        (derive/extract-effect-bodies {:source defn-text :effects (:effects action) :boundary-fn (:boundary-fn action)})]
    (-> (or ctx {})
        (assoc-in [:proposed qn] pure-body)
        (assoc-in [:proposed bns] boundary-body)
        (assoc-in [:source qn] defn-text))))
