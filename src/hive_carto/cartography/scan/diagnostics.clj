;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.diagnostics
  "Pure scan diagnostics: silent-failure / edge-gap classifiers and the
   per-file reply fold. No IO, no state."
  (:require [hive-carto.cartography.scan.collect :as collect]))

(declare silent-failure-error silent-edges-warning merge-parser-reply)

(def ^:private malformed-name-sample-limit 5)

(defn malformed-form-names
  "Summarize explicit collector failures for the scan result. The count covers
   every rejected form; the sample is bounded and ordered by collection."
  [failures]
  (when (seq failures)
    {:count (count failures)
     :sample (vec (take malformed-name-sample-limit failures))}))

(defn malformed-form-names-warning
  "Human-readable diagnostic for a malformed-form-names report, including the
   same bounded sample carried structurally in the scan result."
  [{:keys [count sample]}]
  (when count
    (format "malformed-form-names: %d form(s) rejected; sample: %s"
            count (pr-str sample))))

(defn silent-failure-error
  "Return an error string if a scan silently produced nothing, else nil, for
   {:files :forms :kind :disk-clj?}. Pure. Public: used by scan."
  [{:keys [files forms kind disk-clj? requested-scope project-dir
           project-id project-root-scope]
    :or   {kind :scan}}]
  (cond
    (and (zero? (or files 0)) disk-clj?)
    (let [requested (or requested-scope project-dir)
          root-scope (or project-root-scope project-id)]
      (str "Silent scan failure: 0 files resolved via LSP but the project "
           "directory contains Clojure source on disk — scope/project-root "
           "misroute. Narrow directory scans are unsupported."
           (when requested (str " Requested scope: " requested "."))
           (if root-scope
             (str " Run `carto scan :scope " root-scope "` instead.")
             " Resolve and scan the containing project-root scope instead.")))

    (and (pos? (or files 0)) (zero? (or forms 0)))
    (case kind
      :rescan (str "Silent rescan failure: " files
                   " files matched but 0 forms indexed.")
      (str "Silent scan failure: " files
           " files resolved via LSP but 0 forms indexed. "
           "Likely causes: stale LSP bridge :error cache, "
           "outline resolver unavailable, or structural analysis "
           "returning empty. Check hive-mcp analysis bridge-status "
           "and ~/.cache/hive-lsp/."))))

(defn silent-edges-warning
  "Return a warning string if a scan indexed forms but produced zero edges,
   else nil, for {:forms :edges :collected-edges :call-graph-input-size :kind
   :transactor-present?}. Names the fired sub-case (:lsp-empty /
   :transactor-absent / :kg-write-zero / :ambiguous). `:transactor-present?`
   false routes the collected-but-uncommitted case to :transactor-absent;
   nil/true keeps :kg-write-zero. Pure. Public: used by scan."
  [{:keys [forms edges collected-edges call-graph-input-size kind transactor-present?]
    :or   {kind :scan}}]
  (when (and (pos? (or forms 0))
             (zero? (or edges 0)))
    (let [sub (cond
                (zero? (or call-graph-input-size -1))
                :lsp-empty

                (and (some? collected-edges) (pos? collected-edges))
                (if (false? transactor-present?)
                  :transactor-absent
                  :kg-write-zero)

                :else
                :ambiguous)
          base (case kind
                 :rescan (str "Silent rescan edge gap: " forms
                              " forms indexed but 0 call/proto/macroexp edges.")
                 (str "Silent scan edge gap: " forms
                      " forms indexed but 0 call/proto/macroexp edges."))]
      (case sub
        :lsp-empty
        (str base
             " LSP call-graph was empty for this scope (var-defs>0, "
             "call-graph=0). Likely causes: stale sidecar cache "
             "(`~/.cache/hive-lsp/<scope>/call-graph.edn` missing or "
             "out of date), extract.bb did not run, or in-process "
             "clojure-lsp.api/dump produced no var-usages.")

        :transactor-absent
        (str base
             " LSP and edge collection produced " collected-edges
             " edges, but the KG `:carto` write-bridge was ABSENT "
             "(transactor nil) during the edge phase — every chunk was "
             "dropped before it reached Datalevin. This is a bridge/"
             "degradation transient (e.g. an MCP reconnect in flight), NOT "
             "a breaker/WAL/schema fault. The edge write was retried and "
             "still failed, so the scope is marked dirty (needs rescan) and "
             "the reconcile-sweep was SKIPPED to protect the prior scan's "
             "edges. Re-run once the bridge is back "
             "(`(slots/describe-slot :carto)` => :slot/ok).")

        :kg-write-zero
        (str base
             " LSP and edge collection produced " collected-edges
             " edges, but `batch-add-kg-edges!` returned 0 with a PRESENT "
             "transactor — KG write side dropped them all. Likely causes: "
             "`:carto` slot circuit-breaker is open (check "
             "`hive-mcp.knowledge-graph.slots.breaker` logs for "
             "'tripped open'), datalevin txn-log corruption (check "
             "`:storage/wal-corrupt` events from heal-sweep), or "
             "schema mismatch on insert.")

        :ambiguous
        (str base
             " Read-form/write-form will still resolve qns, but "
             "caller/callee queries will be empty. Likely causes: "
             "LSP call-graph extraction failed, no inter-fn "
             "references in scope, KG write path returned 0, or "
             "macroexpand overlay disabled.")))))

(defn merge-collected-file
  "Fold one file's collected entries into a batch accumulator
   {:entries :errors :parsed-files :qn->file}.

   `:parsed-files` records that this file was read WITHOUT error, and
   `:qn->file` attributes every form it yielded back to it. Together they are
   the evidence a per-file freshness certificate is earned against downstream:
   a file that is absent from `:parsed-files`, or that keeps a qn the index
   never took, has not been proven indexed and must not be recorded fresh.

   A file that parsed and yielded NO forms still lands in `:parsed-files` —
   empty is a fact about the file, not a failure to index it. A file with
   explicit collection failures does not certify: its index is incomplete."
  [acc file-path entries]
  (let [failures (collect/collection-failures entries)]
    (cond-> (-> acc
                (update :entries merge entries)
                (update :qn->file (fnil into {})
                        (zipmap (keys entries) (repeat file-path))))
      (empty? failures) (update :parsed-files (fnil conj #{}) file-path)
      (seq failures) (update :form-name-failures (fnil into []) failures))))

(defn merge-parser-reply
  "Fold one warm-pool parser reply into a batch accumulator
   {:entries :errors :parsed-files :qn->file}. An errored reply contributes its
   message and NOTHING else — the file it names stays uncertified.
   Public: used by scan."
  [acc r]
  (cond
    (= :result/ok  (:adt/variant r)) (merge-collected-file acc (:file r) (:entries r))
    (= :result/err (:adt/variant r)) (update acc :errors conj (str (:file r) ": " (:detail r)))
    :else acc))

(defn perfile-parse-warnings
  "Route per-file parser-reply error strings to {:errors [] :warnings [...]}.

   Every string here is ONE file's read/parse failure: `merge-parser-reply`
   folds a warm-pool `:result/err` reply per file as \"<file>: <detail>\", so
   the whole batch is per-file gaps, never a scope-fatal fault. Scope errors
   (0 files, 0 forms, edge-write failure) are detected STRUCTURALLY elsewhere
   in `assemble-diagnostics`; a single unreadable file must not escalate the
   whole scope to :error while every other file indexed cleanly. So all
   per-file parse errors are :warnings (visible + degraded); :errors stays
   empty. Pure."
  [error-strings]
  {:errors   []
   :warnings (vec error-strings)})
