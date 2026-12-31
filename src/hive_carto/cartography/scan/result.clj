;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.result
  "L2 Boundary (CPPB): pure diagnostics + result shaping for the scan pipeline.

   Turns a scan-project-core* return into {:errors :warnings}, dispatches the
   post-scan reconcile mark-and-sweep (full-scope vs per-file), and assembles
   the nine shared result keys both scan roots return. Each root then merges
   only its 1-2 root-specific keys (:files/:hashes vs :updated-files).

   Depends only downward: scan.diagnostics (L4 pure), cartography.reconcile,
   cartography.scope, cartography.config, hive-dsl.result. Never requires the
   scan facade — no cycle."
  (:require [hive-carto.cartography.scan.diagnostics :as diagnostics]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.scope :as cscope]
            [hive-carto.cartography.config :as carto-config]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scan.edge-policy :as edge-policy]
            [hive-carto.cartography.scan.capability :as capability]))

(defn assemble-diagnostics
  "Fold scan/rescan diagnostics into {:errors [str] :warnings [str]}.

   `:kind` is :scan or :rescan (drives the silent-* sanity checks + the heap
   abort-warn wording). `:disk-clj?`, when non-nil, feeds the pure-cljel
   false-'0 files' guard (full-scan only). `:split-cljel?` true routes ALL
   per-file parser failures from core-r's :collect-errors into :warnings
   (full-scan path) — a lone unreadable file degrades, never scope-errors;
   false keeps the incremental path's historical shape (they are dropped).
   `:core-r` is the scan-project-core* return (read for :aborted?/:aborted-at/
   :heap-pct/:collect-errors/:edge-write-outcome).

   Edge-write outcomes, off the ONE value object:
     - an ultimately-failed write (edge-policy/failure-error) is a hard ERROR,
       never a buried warning, so finalize-scope! marks the scope :error;
     - a PARTIAL write (edge-policy/partial-warning) is a WARNING — the committed
       edges stand, so it must not error the whole scan — but it is still
       INCOMPLETE, hence reconcile-skipped + :needs-rescan (see `assemble`);
     - :transactor-present? routes silent-edges-warning to its :transactor-absent
       sub-case."
  [{:keys [kind files forms edges collected-edges call-graph-input-size
           disk-clj? core-r split-cljel? requested-scope project-dir
           project-id project-root-scope]}]
  (let [outcome    (:edge-write-outcome core-r)
        err        (diagnostics/silent-failure-error
                    (cond-> {:files files :forms forms :kind kind
                             :requested-scope requested-scope
                             :project-dir project-dir
                             :project-id project-id
                             :project-root-scope project-root-scope}
                      (some? disk-clj?) (assoc :disk-clj? disk-clj?)))
        warn       (diagnostics/silent-edges-warning
                    {:forms forms :edges edges
                     :collected-edges collected-edges
                     :call-graph-input-size call-graph-input-size
                     :kind kind
                     :transactor-present? (:transactor-present? outcome)})
        write-err  (edge-policy/failure-error outcome)
        part-warn  (edge-policy/partial-warning outcome)
        abort-warn (when (:aborted? core-r)
                     (let [[k n] (:aborted-at core-r)]
                       (format "heap-pressure: aborted at batch %d/%d (%d%% heap) — partial %s, re-run when memory recovers"
                               k n (:heap-pct core-r)
                               (if (= kind :scan) "scan" "rescan"))))
        {perfile-warns :warnings
         real-errs     :errors} (when split-cljel?
                                  (diagnostics/perfile-parse-warnings
                                   (:collect-errors core-r)))
        malformed (diagnostics/malformed-form-names (:form-name-failures core-r))
        malformed-warn (diagnostics/malformed-form-names-warning malformed)]
    (cond-> {:errors   (cond-> (vec real-errs)
                         err       (conj err)
                         write-err (conj write-err))
             :warnings (cond-> (vec perfile-warns)
                         warn           (conj warn)
                         part-warn      (conj part-warn)
                         abort-warn     (conj abort-warn)
                         malformed-warn (conj malformed-warn))}
      malformed (assoc :malformed-form-names malformed))))

(defn reconcile!
  "Run the post-scan mark-and-sweep reconcile (unless heap-aborted, the edge
   write failed, or reconcile is disabled by config) then invalidate the
   scanned project's scope cache entries. `:mode` :full sweeps the whole scope;
   :files sweeps only edges whose :from is one of the rescanned `:ids`.

   `:write-ok?` false SKIPS every destructive reconcile action (defaults true) — the NO-NUKE
   gate: a scan whose edge write ultimately failed must NEVER retract the prior
   good scan's edges, or the scope would go fully-indexed -> empty.

   `:legacy-aggregate-ids` and `:legacy-aggregate-locations` are legacy facts
   whose current siblings are all exact occurrences. They pass through the same
   complete-write gate, so a partial occurrence write keeps its aggregate
   fallback.

   Returns the retracted edge count (0 when skipped)."
  [{:keys [mode project-id scan-start ids legacy-aggregate-ids
           legacy-aggregate-locations aborted? write-ok?]
    :or   {write-ok? true}}]
  (let [safe?     (and (carto-config/reconcile-on-scan?)
                       (not aborted?)
                       write-ok?)
        retracted (when safe?
                    (case mode
                      :full  (r/rescue-log "carto/reconcile full-scope" nil
                               (:retracted (reconcile/sweep-full-scope! project-id scan-start)))
                      :files (r/rescue-log "carto/reconcile files" nil
                               (:retracted (reconcile/sweep-files! project-id ids scan-start)))))
        migrated  (when safe?
                    (r/rescue-log "carto/reconcile superseded aggregates" nil
                      (:retracted (reconcile/retract-superseded-aggregate-edges!
                                   project-id legacy-aggregate-ids))))
        located-migrated
        (when safe?
          (r/rescue-log "carto/reconcile superseded located aggregates" nil
            (:retracted (reconcile/retract-superseded-located-aggregate-edges!
                         project-id legacy-aggregate-locations))))]
    (cscope/invalidate-on-scan! project-id)
    (+ (long (or retracted 0))
       (long (or migrated 0))
       (long (or located-migrated 0)))))

(defn qns->ns-index
  "Group qualified names into {ns-name #{qn ...}}. A name carrying no '/' is
   dropped. Pure."
  [qns]
  (reduce (fn [acc qn]
            (let [s (str qn)
                  i (.lastIndexOf s "/")]
              (if (pos? i)
                (update acc (subs s 0 i) (fnil conj #{}) s)
                acc)))
          {}
          qns))

(defn reconcile-snippets!
  "Retract snippet rows whose qn vanished from the namespaces this scan
   re-indexed. `keep-qns` is the authoritative qn set the scan just wrote.

   Only namespaces PRESENT in `keep-qns` are considered, so a file the scan
   never reached keeps every row. Skipped when reconcile is disabled by config,
   the scan heap-aborted, the write was incomplete, or `keep-qns` is empty.

   Returns the retracted count."
  [{:keys [project-id keep-qns aborted? write-ok?] :or {write-ok? true}}]
  (let [ns->keep (qns->ns-index keep-qns)]
    (if (or (not (carto-config/reconcile-on-scan?))
            aborted?
            (not write-ok?)
            (empty? ns->keep))
      0
      (long (or (r/rescue-log "carto/reconcile snippets" nil
                  (:retracted (reconcile/retract-stale-by-ns! project-id ns->keep)))
                0)))))

(defn assemble
  "Assemble the shared scan result map from the core-loop return `core-r`, the
   `diag` {:errors :warnings} from assemble-diagnostics, and the `reconciled`
   count. Roots merge their own :files/:hashes or :updated-files onto this.

   `:needs-rescan` is true whenever the edge write was INCOMPLETE (:partial or a
   failure): the reconcile sweep was skipped, so stale edges remain un-swept and
   a later clean scan must finish the job.

   It is ALSO true when `:snippets-unlanded` is positive: some collected forms
   have no snippet row because their upsert was dropped (stale-index leg 1).
   finalize-scope! persists the flag, so a scope that lost upserts is never
   reported as cleanly indexed.

   `:edge-classes` stamps the result with what THIS scanner can mint, so a
   later routing decision can tell an index that predates an edge class from
   one whose scope simply has nothing of that kind. It records capability, not
   counts — a scope with no contracts still stamps :schema-edges.

   The per-family counts are projected off the SAME `capability/families` the
   stamp derives from, so the result reports a count for every class it claims
   to mint. Naming a subset by hand is how :schema-edges and :render-edges came
   to be written by the scan and absent from its own report."
  [core-r {:keys [errors warnings malformed-form-names]} reconciled]
  (let [unlanded (long (or (:unlanded core-r) 0))]
    (into {:snippets          (count (:all-ids core-r))
           :snippets-unlanded unlanded
           :edges             (:edge-count core-r)
           :edge-classes      capability/current
           :reconciled        (or reconciled 0)
           :needs-rescan      (or (edge-policy/dirty? (:edge-write-outcome core-r))
                                  (pos? unlanded)
                                  (some? malformed-form-names))
           :errors            errors
           :warnings          (cond-> warnings
                                (pos? unlanded)
                                ((fnil conj [])
                                 (format "snippet-upserts: %d collected forms did not land in the index; scope marked needs-rescan"
                                         unlanded)))}
          (concat (map (fn [{:keys [family]}] [family (get core-r family)])
                       capability/families)
                  (when malformed-form-names
                    [[:malformed-form-names malformed-form-names]])))))
