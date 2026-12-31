;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.reconcile
  "Line-tag reconcile: after an incremental re-index, bring every OTHER row of
   the file back into agreement with the outline's line numbers.

     Collect   the file's rows (`bridges/query-memory`, resolved softly)
     Promote   `divergence/authoritative-entries` + `drifted-lines` (pure)
     Boundary  one `store/update-row-line!` tag rewrite per drifted row"
  (:require [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.artisan.carto.apply.propagation.store :as store]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.divergence :as divergence]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.tags :as scan-tags]
            [hive-spi.log.ports :as log]
            [malli.core :as m]))

(defn reconcile-line-tags!
  "After an incremental re-index of `file-path`, bring every OTHER row of the
   file back into agreement with the outline's line numbers.

   A structural edit shifts the forms below it without changing them: their
   rows keep the right content, id and embedding and a wrong `line:` tag. The
   repair is one tag rewrite per drifted row (`store/update-row-line!`), never
   a re-index. Rows are selected by canonical identity
   (`divergence/authoritative-entries`) and compared through
   `divergence/drifted-lines` - the probe's own core, so what is repaired is
   exactly what the probe would report. `skip-qns` are the forms this pass
   already rewrote.

   Returns {:checked n :drifted n :reconciled n :reembedded n :failed n}."
  [{:keys [file-path ns-name forms project-id skip-qns]}]
  (let [canonical (carto-config/canonical-project-id project-id)
        rows      (if-let [qm (common/resolve-fn 'hive-carto.carto-editing.bridges/query-memory)]
                    (or (qm ["carto" (str "file:" file-path)] project-id :limit 5000) [])
                    [])
        entries   (divergence/authoritative-entries rows scan-tags/extract-tag
                                                    digest/generate-entry-id canonical)
        by-qn     (into {} (map (fn [e] [(scan-tags/extract-tag "qn:" (:tags e)) e])) entries)
        indexed   (divergence/indexed-lines
                   (divergence/authoritative-rows entries scan-tags/extract-tag
                                                  digest/generate-entry-id canonical))
        actual    (divergence/outline-lines ns-name forms)
        skip      (set skip-qns)
        drift     (remove #(contains? skip (:qn %))
                          (divergence/drifted-lines indexed actual))
        outcomes  (mapv (fn [{:keys [qn actual]}]
                          (let [e (get by-qn qn)]
                            (:mode (store/update-row-line!
                                    {:id (:id e) :tags (:tags e) :line actual}))))
                        drift)
        counts    (frequencies outcomes)]
    (when (seq drift)
      (log/info "Carto line reconcile:" file-path (count drift) "row(s) drifted,"
                (get counts :metadata 0) "retagged,"
                (get counts :reembed 0) "re-embedded"))
    {:checked    (count indexed)
     :drifted    (count drift)
     :reconciled (get counts :metadata 0)
     :reembedded (get counts :reembed 0)
     :failed     (get counts nil 0)}))

(def ReconcileCounts
  [:map
   [:checked [:int {:min 0}]] [:drifted [:int {:min 0}]]
   [:reconciled [:int {:min 0}]] [:reembedded [:int {:min 0}]] [:failed [:int {:min 0}]]])

(m/=> reconcile-line-tags! [:=> [:cat [:map [:file-path :any] [:ns-name [:maybe :string]]
                                       [:forms [:maybe [:sequential :map]]]
                                       [:project-id :any]
                                       [:skip-qns {:optional true} [:maybe [:sequential :any]]]]]
                            ReconcileCounts])
