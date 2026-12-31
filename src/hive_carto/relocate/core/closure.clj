;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.closure
  "The pure relocation pipeline — compose sigma + waves into a reviewable
   RelocationManifest. No IO: the effectful boundary hands in a PlanInput
   (all data already collected) and gets a manifest back.

   Contract:
     apply-renames    Sigma [ns..] -> [renamed-ns..]
     ns->target-file  from-root to-root Relocation-partial -> path
     unclaimed        [all-file..] #{claimed-file..} -> [file..]
     build-manifest   PlanInput -> RelocationManifest

   `ns->target-file` takes TWO roots (source index-root + target index-root)
   and derives the extension from :rel/from — NEVER a literal \".clj\".

   Refusal is NOT decided here: `build-manifest` folds the registered rule-chain
   (relocate.rules.builtin) over the draft manifest and derives
   :manifest/refuse? from the resulting :manifest/violations."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-carto.relocate.core.rules :as rules]
            [hive-carto.relocate.core.schema :as schema]
            [hive-carto.relocate.core.sigma :as sigma]
            [hive-carto.relocate.core.wave :as wave]
            [hive-carto.relocate.rules.builtin :as builtin]
            [hive-shape.fs.source-exts :as ext]))

;; ---------------------------------------------------------------------------
;; kind / path helpers (pure)
;; ---------------------------------------------------------------------------

(def ^:private ext->kind ext/tracked-ext->dialect)

(defn- file-ext
  "The dotted extension of a path's basename (lowercased), or nil."
  [path]
  (let [base (last (str/split (str path) #"/"))
        i    (str/last-index-of (str base) ".")]
    (when (and i (pos? i)) (str/lower-case (subs base i)))))

(defn kind-of
  "Derive a :rel/kind from the file EXTENSION of `path`. Unknown extensions are
   :opaque — the classifier never assumes .clj."
  [path]
  (get ext->kind (file-ext path) :opaque))

(defn- ns->rel-path
  "Munge a namespace to its source-relative file path stem (dashes->underscores,
   dots->/). No extension."
  [ns]
  (-> (str ns) (str/replace "-" "_") (str/replace "." "/")))

(defn- relativize
  "Path of `abs-file` relative to `root`, or nil when `abs-file` is not under
   `root`. Never fabricates a path from the basename."
  [root abs-file]
  (let [abs-file (str abs-file)
        pfx      (str root "/")]
    (when (str/starts-with? abs-file pfx)
      (subs abs-file (count pfx)))))

;; ---------------------------------------------------------------------------
;; renames + target files
;; ---------------------------------------------------------------------------

(defn apply-renames
  "Map every namespace string through `sigma`."
  [sigma nses]
  (mapv #(sigma/apply-sigma sigma %) nses))

(defn ns->target-file
  "Compute the target file path for a relocation under two index-roots.
   For a namespace-bearing file (:rel/to-ns present) the path is rebuilt from
   the target namespace + the SOURCE extension; for an opaque/edn payload it is
   the source path relativized from `from-root` onto `to-root`.
   nil when an opaque payload is not under `from-root`."
  [from-root to-root {:keys [:rel/from :rel/to-ns]}]
  (let [ext (or (file-ext from) "")]
    (if (and to-ns (not (str/blank? to-ns)))
      (str to-root "/" (ns->rel-path to-ns) ext)
      (when-let [rel (relativize from-root from)]
        (str to-root "/" rel)))))

(defn unclaimed
  "Every file in `all-files` not present in the `claimed` set, de-duplicated
   and sorted."
  [all-files claimed]
  (->> all-files (remove (set claimed)) distinct sort vec))

;; ---------------------------------------------------------------------------
;; the pipeline
;; ---------------------------------------------------------------------------

(defn- ns-root
  "Repo-root-relative source-root of a namespace-bearing file: `from-file` with
   the path `from-ns` munges to (dashes->_, dots->/, plus the file extension)
   stripped from its end. nil when `from-file`'s path is not consistent with
   `from-ns`, or the derived root is not under `repo-root`. This is the ONLY
   root under which `from-ns` sits at `from-file` — never a length-guess among
   declared roots, which double-counts an overlapping deeper root."
  [repo-root from-ns from-file]
  (let [ext    (or (file-ext from-file) "")
        suffix (str "/" (ns->rel-path from-ns) ext)
        f      (str from-file)]
    (when (str/ends-with? f suffix)
      (relativize repo-root (subs f 0 (- (count f) (count suffix)))))))

(defn- rooted?
  "True when the `[from-ns from-file]` pair's path is consistent with its
   namespace under `repo-root` — i.e. a source-root is derivable for it."
  [repo-root [from-ns from-file]]
  (some? (ns-root repo-root from-ns from-file)))

(defn- claimed?
  "True when `sigma` actually renames `from-ns` — i.e. the namespace falls under
   a from-prefix. An unchanged namespace is unclaimed."
  [sigma from-ns]
  (and from-ns (not= from-ns (sigma/apply-sigma sigma from-ns))))

(defn- ->relocation
  "Build one Relocation. `from-file` MUST be rooted (callers partition unrooted
   files out first), so the source-root derived from its namespace — multi- or
   nested-segment included — is preserved onto the target and never dropped or
   doubled."
  [sigma src-root tgt-root [from-ns from-file]]
  (let [to-ns   (sigma/apply-sigma sigma from-ns)
        sr      (ns-root src-root from-ns from-file)
        from-rt (str src-root "/" sr)
        to-rt   (str tgt-root "/" sr)]
    {:rel/from-ns from-ns
     :rel/to-ns   to-ns
     :rel/from    from-file
     :rel/to      (ns->target-file from-rt to-rt {:rel/from from-file :rel/to-ns to-ns})
     :rel/kind    (kind-of from-file)}))

(defn- tier-map->waves
  "Re-group a {ns tier} map into an ordered vector of waves, tier 0 (innermost)
   first; namespaces within a wave sorted."
  [ns->tier]
  (->> ns->tier
       (group-by val)
       (sort-by key)
       (mapv (fn [[_ kvs]] (vec (sort (map key kvs)))))))

(defn build-manifest
  "PlanInput -> RelocationManifest (pure). Applies sigma to every
   namespace-bearing source file, partitions the claimed namespaces into waves,
   lists unclaimed files, then folds the registered refusal rule-chain over the
   draft manifest: every rule that fires contributes a Violation to
   :manifest/violations, and :manifest/refuse? is derived from those — true iff
   some violation blocks.

   The target-layout guard fires only when the target is :existing (has declared
   source-roots); a :create target adopts the source layout, so the draft it
   sees carries an empty :manifest/off-target-layout.

   Closure: every file in :plan/all-files appears in exactly one of
   :manifest/relocations, :manifest/unclaimed, :manifest/unrooted or
   :manifest/ignored-referenced. Total and pairwise-disjoint even when the input
   carries duplicate ns-files or ignored entries."
  [{:keys [:plan/intent :plan/all-files :plan/ns-files :plan/ns-deps
           :plan/ignored-referenced :plan/target-clean?]}]
  (let [{:keys [:intent/mode :intent/source :intent/target :intent/sigma]} intent
        src-root    (:repo/root source)
        tgt-root    (:repo/root target)
        bootstrap   (if (seq (:repo/source-roots target)) :existing :create)
        ignored     (set ignored-referenced)
        nfs         (distinct ns-files)
        ;; an ignored-but-claimed file is surfaced, never relocated: drop it from
        ;; both relocations and unclaimed
        claimed-nfs (filterv (fn [[fns f]] (and (claimed? sigma fns)
                                                (not (ignored f))))
                             nfs)
        ;; a claimed file whose path is not consistent with its namespace under
        ;; the source root has no derivable target: surface it and refuse
        unrooted    (->> claimed-nfs
                         (remove (fn [nf] (rooted? src-root nf)))
                         (mapv second) distinct sort vec)
        rooted-nfs  (filterv (fn [nf] (rooted? src-root nf)) claimed-nfs)
        relocations (mapv #(->relocation sigma src-root tgt-root %) rooted-nfs)
        ;; a relocation lands off-layout when its target file's ns-derived root
        ;; (repo-relative, same shape as a declared source-root) is not among the
        ;; target repo's declared source-roots; only meaningful for :existing
        tgt-roots   (set (:repo/source-roots target))
        off-layout  (if (= bootstrap :existing)
                      (->> relocations
                           (remove #(contains? tgt-roots
                                               (ns-root tgt-root (:rel/to-ns %) (:rel/to %))))
                           (mapv :rel/to) distinct sort vec)
                      [])
        moved-set   (into #{} (map first) rooted-nfs)
        w-adj       (into {} (map (fn [[k vs]] [k (zipmap vs (repeat 1))])) ns-deps)
        moved-adj   (wave/restrict-adjacency w-adj moved-set)
        {:keys [waves cycles]} (wave/partition-waves moved-adj)
        draft       {:manifest/mode               mode
                     :manifest/bootstrap          bootstrap
                     :manifest/sigma              sigma
                     :manifest/relocations        relocations
                     :manifest/waves              (tier-map->waves waves)
                     :manifest/cycles             cycles
                     :manifest/unclaimed          (unclaimed all-files
                                                             (-> ignored
                                                                 (into unrooted)
                                                                 (into (map :rel/from) relocations)))
                     :manifest/unrooted           unrooted
                     :manifest/off-target-layout  off-layout
                     :manifest/ignored-referenced (vec (distinct ignored-referenced))
                     :manifest/consumers          []
                     :manifest/dep-delta          []
                     :manifest/repo-patches       [{:repo-patch/repo    (:repo/id target)
                                                    :repo-patch/scope   nil
                                                    :repo-patch/creates relocations}]
                     :manifest/target-clean?      (boolean target-clean?)}
        violations  (rules/apply-rules (builtin/rule-chain) draft)]
    (assoc draft
           :manifest/violations violations
           :manifest/refuse?    (rules/refuse? violations))))

;; ---------------------------------------------------------------------------
;; m/=> contract spine
;; ---------------------------------------------------------------------------

(m/=> apply-renames   [:=> [:cat schema/Sigma [:sequential :string]] [:vector :string]])
(m/=> ns->target-file [:=> [:cat :string :string :map] [:maybe :string]])
(m/=> unclaimed       [:=> [:cat [:sequential :string] [:set :string]] [:vector :string]])
(m/=> build-manifest  [:=> [:cat schema/PlanInput] schema/RelocationManifest])
