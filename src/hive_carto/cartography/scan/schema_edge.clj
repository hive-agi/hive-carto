;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.schema-edge
  "SCHEMA-AA-5: index attached-schema satellites as first-class carto KG edges.

   A `(m/=> subj …)` / `(s/fdef subj …)` form is a satellite of its subject fn,
   nameless in carto's own outline, so it never becomes a snippet entry and is
   invisible to the code graph. This ns emits a `:has-schema` KG edge from the
   subject fn's entry-id to a synthetic satellite id, carrying the satellite's
   source text so a fn's contract is queryable straight off the graph (datalog
   / impact) instead of only re-parsed at refactor time.

   The subject is resolved through the SATELLITE FILE's own ns form, so a
   satellite written `alias/f` or `other.ns/f` links to the var in that other
   namespace instead of self-filtering against a qn no file declares. Its own
   `:file`/`:line`/`:col` ride on the edge, which both makes the satellite
   addressable and mints an occurrence-distinct edge id.

   Split: `schema-edges` is PURE (linked satellites + name->id -> edge maps);
   `collect-schema-edges` is the thin IO shell that reads `file-ns` sources —
   mirroring how `:collect-mxo-fn` reads file-ns for the macroexpand overlay."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.carto-editing.attached-schema :as as]))

(defn schema-edges
  "PURE. Build `:has-schema` edge maps from `satellites` (linked satellites,
   each carrying `:subject-qn`, `:text`, `:head-name` and, when read from disk,
   `:file`/`:line`/`:col`) and `name->id` ({qualified-name -> entry-id}).

   One edge per satellite whose `:subject-qn` resolves in `name->id`. A subject
   that resolves nowhere — its fn is out of scope this scan, or its qualifier
   names nothing the ns form declares — self-filters, as does a satellite whose
   subject could not be resolved at all.

   The `:to` id is `schema:<subject-qn>#<idx>`, indexed WITHIN the subject over
   satellites ordered by (file, line, col). Ordering by coordinate rather than
   by arrival means the id no longer depends on the order files were read —
   which matters now that two FILES can carry satellites for one subject — and
   adding a satellite to sibling fn A still never shifts fn B's edge id.

   Edge shape mirrors `scan.edge/collect-call-edges`: the satellite payload
   rides `->kg-edge-tx`'s optional :schema-* keys, and the satellite's own
   coordinates ride the :file/:line/:col keys every edge family already has."
  [satellites name->id]
  (into []
        (mapcat
         (fn [[subj-qn sats]]
           (when-let [from-id (get name->id subj-qn)]
             (for [[idx s] (map-indexed vector (sort-by (juxt :file :line :col) sats))]
               (cond-> {:from           from-id
                        :to             (str "schema:" subj-qn "#" idx)
                        :relation       :has-schema
                        :source-type    :schema-attached
                        :confidence     1.0
                        :schema-text    (:text s)
                        :schema-head    (:head-name s)
                        :schema-subject subj-qn}
                 (:file s) (assoc :file (:file s))
                 (:line s) (assoc :line (:line s))
                 (:col s)  (assoc :col (:col s))))))
         (group-by :subject-qn (filter :subject-qn satellites)))))

(defn read-satellites
  "IO: read each file in `file-ns` ({abs-path -> ns-name}) and extract its
   function-schema satellites via `attached-schema/all-schemas`, each stamped
   with the `:file` it was read from. `read-fn` (default: guarded slurp) is
   injected for testability. Files that can't be read, or carry no satellite,
   contribute nothing.

   Satellites come back FLAT rather than grouped by namespace: each already
   carries the `:subject-qn` `all-schemas` resolved against the file's own ns
   form, and that qn — not the reading file's namespace — is what the subject
   belongs to. Grouping by the reading file's ns is exactly the assumption that
   made a cross-file satellite unlinkable."
  ([file-ns] (read-satellites file-ns (fn [p] (rescue nil (slurp p)))))
  ([file-ns read-fn]
   (into []
         (mapcat
          (fn [[path ns-name]]
            (when (and (string? ns-name) (not (str/blank? ns-name)))
              (mapv #(assoc % :file path) (some-> (read-fn path) as/all-schemas)))))
         file-ns)))

(defn collect-schema-edges
  "IO shell: `file-ns` ({abs-path -> ns-name}) + `name->id` ({qn -> entry-id})
   -> `:has-schema` edge maps. Reads sources, then delegates to the pure
   `schema-edges`. Returns [] when no file carries a satellite."
  [file-ns name->id]
  (schema-edges (read-satellites file-ns) name->id))
