;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.relocate
  "Boundary for `carto relocate plan` — collect the two repos' source facts
   (effectful, via the IRepoFs / INsLayering ports) and run the pure
   build-manifest pipeline. Returns a reviewable RelocationManifest. ZERO writes
   to any repo.

   Params:
     :from-prefix   (required) source namespace prefix, e.g. \"hive-knowledge\"
     :to-prefix     (required) target namespace prefix, e.g. \"hive-carto\"
     :source        source scope (project-id or abs path)  | :source-root abs
     :target        target scope (project-id or abs path)  | :target-root abs
     :mode          \"copy\" (default; the only authorized mode)
     :fs :layering   (optional) injected port impls — the DIP swap for tests."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.search-paths :as search-paths]
            [hive-carto.relocate.core.sigma :as sigma]
            [hive-carto.relocate.core.closure :as closure]
            [hive-carto.relocate.core.deps :as dep-core]
            [hive-carto.relocate.port :as port]
            [hive-carto.relocate.plugin.deps-read :as deps-read]
            [hive-carto.relocate.plugin.fs :as fs]
            [hive-carto.relocate.plugin.layering :as layering]
            [hive-carto.relocate.plugin.ref-scan :as ref-scan]
            [hive-shape.parse :as sparse]
            [hive-carto.relocate.core.schema :as schema]
            [malli.core :as m]
            [hive-shape.fs.source-exts :as ext]
            [hive-carto.cartography.admission :as admission]))

;; ---------------------------------------------------------------------------
;; effectful collectors
;; ---------------------------------------------------------------------------

(defn- resolve-root
  "Absolute repo root for an explicit :root path or a resolvable scope; nil when
   neither resolves."
  [root scope]
  (or (some-> root str)
      (some-> (config/resolve-scope-or-pwd scope) config/scope->project-dir)))

(defn- repo-id
  "Stable repo id for dependency reporting. Preserve a logical scope id, but
   never turn an absolute filesystem path into a namespaced lib symbol."
  [scope root]
  (cond
    (keyword? scope) scope
    (and (string? scope) (not (.isAbsolute (io/file scope)))) (keyword scope)
    :else (keyword (.getName (io/file root)))))

(def ^:private dialect-exts ext/clojure-syntax-exts-ordered)

(defn- ns-file-of
  "[:ns-name file] for a clojure-dialect file whose ns declaration parses; nil
   otherwise (opaque / edn / unparseable — surfaced via unclaimed instead)."
  [read-fn file]
  (when (some #(str/ends-with? file %) dialect-exts)
    (let [decl (try (sparse/extract-ns-declaration (read-fn file)) (catch Throwable _ nil))
          nm   (:ns-name decl)]
      (when (and nm (not (str/blank? nm))) [nm file]))))

(defn- ignored-referenced
  "Files swept from the un-ignored index-roots that live under a root the
   configured search-paths would have SUBTRACTED, and that sigma nonetheless
   claims. Returns [] when the source repo's kept-roots cannot be established —
   an unresolvable scope must hide nothing, never classify every root ignored."
  [source-root scope no-ignore-roots all-files claim?]
  (let [kept    (->> (search-paths/scope->search-paths
                      (if (str/blank? (str scope)) source-root scope))
                     (filter #(str/starts-with? (str %) (str source-root "/")))
                     set)
        ign-abs (if (empty? kept)
                  #{}
                  (->> no-ignore-roots
                       (map #(str source-root "/" %))
                       (remove kept)
                       set))
        under?  (fn [f] (some #(str/starts-with? (str f) (str % "/")) ign-abs))]
    (if (empty? ign-abs)
      []
      (->> all-files (filter under?) (filter claim?) distinct sort vec))))

;; ---------------------------------------------------------------------------
;; handler
;; ---------------------------------------------------------------------------

(defn- consumer-facts
  "One ConsumerFact per candidate consumer repo: its dangling references and
   declared dependencies. [] when no reference scanner applies."
  [refs dep-reader candidates sig]
  (if refs
    (mapv (fn [repo]
            (admission/check-cancelled!)
            {:consumer-fact/repo repo
             :consumer-fact/refs (vec (port/-dangling-refs refs repo sig))
             :consumer-fact/deps (vec (port/-declared-deps dep-reader repo))})
          candidates)
    []))

(defn- enriched-manifest
  "Build the manifest of a conforming `plan` and enrich it with the consumer
   repos' reference and dependency facts."
  [plan {:keys [src-repo tgt-repo sig]} {:keys [consumer-repos ref-scanner deps-reader]}]
  (let [candidates (vec (or consumer-repos
                            (deps-read/discover-sibling-repos src-repo tgt-repo)))
        dep-reader (or deps-reader (deps-read/->deps-reader))
        refs       (or ref-scanner
                       (when (seq candidates)
                         (ref-scan/->ref-scanner src-repo sig)))
        facts      (consumer-facts refs dep-reader candidates sig)
        consumers  (dep-core/consumer-index src-repo facts)]
    (dep-core/enrich-manifest
     (closure/build-manifest plan) tgt-repo consumers)))

(defn plan-relocation
  "Collect the two repos' source facts through the injected ports and run the
   pure build-manifest pipeline. Returns the raw RelocationManifest map, or
   {:error msg} when a required param / root is unresolvable or the collected
   PlanInput does not conform. No writes.

   Ports default to the real filesystem, ns-declaration layering, live reference
   scan and read-only dependency-manifest reader. Pass :fs/:layering/
   :ref-scanner/:deps-reader to inject fakes (the DIP swap point)."
  [{:keys [from-prefix to-prefix source target source-root target-root mode
           fs layering] :as params}]
  (let [fsp      (or fs (fs/->fs))
        lyr      (or layering (layering/->layering))
        src-root (resolve-root source-root source)
        tgt-root (resolve-root target-root target)]
    (cond
      (str/blank? (str from-prefix)) {:error "Provide :from-prefix — the source namespace prefix"}
      (str/blank? (str to-prefix))   {:error "Provide :to-prefix — the target namespace prefix"}
      (nil? src-root) {:error "Cannot resolve :source (scope or :source-root) to a directory"}
      (nil? tgt-root) {:error "Cannot resolve :target (scope or :target-root) to a directory"}
      :else
      (let [sig       (sigma/prefix-sigma {(str from-prefix) (str to-prefix)})
            src-repo  {:repo/id           (repo-id source src-root)
                       :repo/root         src-root
                       :repo/source-roots (port/-source-roots fsp {:repo/root src-root})}
            tgt-repo  {:repo/id           (repo-id target tgt-root)
                       :repo/root         tgt-root
                       :repo/source-roots (port/-source-roots fsp {:repo/root tgt-root})}
            all-files (port/-source-files fsp src-repo)
            ns-files  (into [] (keep (fn [f]
                                       (admission/check-cancelled!)
                                       (ns-file-of (fn [x] (port/-read-file fsp x)) f)))
                            all-files)
            ns-deps   (do (admission/check-cancelled!) (port/-ns-deps lyr src-repo ns-files))
            claim?    (fn [f] (when-let [[nm _] (ns-file-of (fn [x] (port/-read-file fsp x)) f)]
                                (not= nm (sigma/apply-sigma sig nm))))
            ign-ref   (ignored-referenced
                       src-root source (:repo/source-roots src-repo) all-files claim?)
            plan      {:plan/intent {:intent/mode   (keyword (or mode "copy"))
                                     :intent/source src-repo
                                     :intent/target tgt-repo
                                     :intent/sigma  sig}
                       :plan/all-files          (vec all-files)
                       :plan/ns-files           ns-files
                       :plan/ns-deps            ns-deps
                       :plan/ignored-referenced ign-ref
                       :plan/target-clean?      (port/-git-clean? fsp tgt-repo)}]
        (if (schema/valid? :relocate/plan-input plan)
          (enriched-manifest plan {:src-repo src-repo :tgt-repo tgt-repo :sig sig} params)
          {:error (str "relocate collected a non-conforming PlanInput: "
                       (pr-str (:errors (m/explain schema/PlanInput plan))))})))))

(defn handle-relocate-plan
  "Plan a cross-repo relocation; returns a RelocationManifest text-result. No
   writes. Refuses (in-manifest, via :manifest/refuse?) on a dependency cycle or
   a dirty target. A manifest that does not conform to the schema is an error,
   never a returned plan."
  [params]
  (let [res (plan-relocation params)]
    (cond
      (:error res) (common/error-result (:error res))
      (not (schema/valid? :relocate/manifest res))
      (common/error-result
       (str "relocate-plan produced a non-conforming manifest: "
            (pr-str (:errors (m/explain schema/RelocationManifest res)))))
      :else (common/text-result (assoc res :command "relocate-plan")))))
