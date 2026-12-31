;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.split-ns
  "Meta-recipe: decompose one monolithic ns into N stratified sibling files
   + emit a façade re-exporting the public surface.

   Wraps the `extract-namespace` recipe + a façade-write step, composing
   the per-partition patches into a single transactional CartoPatch via
   `patch/concat-patch`. The façade write is returned alongside the patch
   as a `:facade-spit` action (no `:patch/replace-file` variant exists yet).

   Belongs to recipes/ as a meta-recipe — composes other recipes.

   Intended invocation pattern:

     (require '[hive-carto.artisan.carto.recipes.split-ns :as split])
     (require '[hive-carto.carto-editing.patch-apply :as papply])

     (let [{:keys [patch facade-spit dry-run]}
           (split/split-namespace
             {:source-file \"src/.../monolith.clj\"
              :source-ns   \"app.monolith\"
              :partition   [{:target-ns   \"app.monolith.foo\"
                             :target-file \"src/app/monolith/foo.clj\"
                             :source-qns  [\"app.monolith/foo-a\" \"app.monolith/foo-b\"]
                             :visibility  :public}
                            {:target-ns   \"app.monolith.bar\"
                             :target-file \"src/app/monolith/bar.clj\"
                             :source-qns  [\"app.monolith/bar-a\"]
                             :visibility  :public}]
              :source-ns-doc \"Thin façade — re-exports app.monolith.{foo,bar}/*\"
              :scope \"hive\"
              :preview? false})]
       (when patch
         (papply/apply-patch! patch))
       (when (and facade-spit (not dry-run))
         (spit (:file facade-spit) (:content facade-spit))))

   Visibility semantics:
     :public  — façade emits `(def x sub/x)`
     :private — façade emits `(def ^:private x sub/x)`  (rare)
     :drop    — façade does not re-export this qn"
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.artisan.carto.recipes.extract-ns :as extract-ns]
            [hive-spi.log.ports :as log]
            [hive-shape.emit.render :as render]
            [hive-carto.artisan.carto.kernel.libspec :as libspec]))

(defn- partition-entry-valid?
  [{:keys [target-ns source-qns]}]
  (and (string? target-ns)
       (not (str/blank? target-ns))
       (sequential? source-qns)
       (seq source-qns)))

(defn- derive-alias
  "Last segment of fq ns as alias. Mirrors plan/ns-refs/derive-alias but
   inlined to avoid pulling the plan stratum into a recipes meta-recipe."
  [target-ns]
  (last (str/split target-ns #"\.")))

(defn- format-ns-form
  "Emitted source for the facade `(ns ...)` form.

   `libspecs` are libspec MAPS ({:ns :as [:refer]}), not strings. The form is
   assembled as data and rendered by hive-shape, so the emitted source is
   always readable Clojure and `source-ns-doc` reads back byte-identically
   whatever it contains (double quotes, backslashes, newlines).

   Libspecs render through kernel.libspec/spec->str: byte-equal to
   hive-shape's ns-spec/spec->str (generative test), but skips cljfmt for the
   plain [ns :as a] shape this facade always emits. Measured 2026-10-23,
   4-partition facade: 588 us -> 140 us per form."
  [source-ns source-ns-doc libspecs]
  (let [doc?           (and source-ns-doc (not (str/blank? source-ns-doc)))
        require-clause (when (seq libspecs)
                         (cons :require
                               (map #(render/raw (libspec/spec->str %)) libspecs)))]
    (render/render-form
     (concat (list 'ns (symbol source-ns))
             (when doc? [source-ns-doc])
             (when require-clause [require-clause])))))

(defn- format-def-alias
  [{:keys [visibility short-name target-alias]}]
  (let [priv (if (= :private visibility) "^:private " "")]
    (format "(def %s%s %s/%s)" priv short-name target-alias short-name)))

(defn- build-facade-content
  "Render the new source-file content as a thin façade: (ns ...) form
   with :requires pointing at each target, then (def x sub/x) re-export
   lines for every (visibility != :drop) qn."
  [{:keys [source-ns source-ns-doc partition]}]
  (let [enriched (mapv (fn [{:keys [target-ns target-alias] :as e}]
                         (assoc e :target-alias (or target-alias (derive-alias target-ns))))
                       partition)
        libspecs (mapv (fn [{:keys [target-ns target-alias]}]
                         {:ns target-ns :as target-alias})
                       enriched)
        ns-form  (format-ns-form source-ns source-ns-doc libspecs)
        def-lines (->> enriched
                       (mapcat (fn [{:keys [source-qns visibility target-alias]
                                     :or {visibility :public}}]
                                 (when (not= visibility :drop)
                                   (mapv (fn [qn]
                                           (format-def-alias
                                             {:visibility   visibility
                                              :short-name   (second (file-ops/parse-qn qn))
                                              :target-alias target-alias}))
                                         source-qns))))
                       vec)
        section-divider (str ";; "
                             (apply str (repeat 77 \=))
                             "\n;; Re-exports — façade pattern\n;; "
                             (apply str (repeat 77 \=)))]
    (str ns-form "\n\n"
         section-divider "\n\n"
         (str/join "\n" def-lines)
         "\n")))

(defn split-namespace
  "Decompose `source-ns` into N targets per `partition` and emit a façade.

   Returns:
     {:patch        composed CartoPatch (all extract-namespace results
                    concat'd via patch/concat-patch)
      :facade-spit  {:file path :content string} — write the façade
                    AFTER the patch applies cleanly; no :patch/replace-file
                    variant exists in the carto patch ADT yet
      :extracts     vec of individual extract-namespace results (for debug)
      :partition    canonicalized partition (each entry has :target-alias)
      :dry-run      true when :preview? was set
      :error        ... :detail ... when any precondition fails}

   Params:
     :source-file   — path to monolith (required)
     :source-ns     — fq ns string (required)
     :partition     — vec of partition-spec maps (required):
                        {:target-ns       \"fq.ns\" (required)
                         :target-file     \"src/...clj\" (optional; derived)
                         :target-alias    \"ns-tail\" (optional; auto)
                         :source-qns      [\"src.ns/a\" ...] (required)
                         :visibility      :public (default) | :private | :drop
                         :extra-requires  optional vec of libspec maps}
     :source-ns-doc — façade docstring (optional)
     :scope         — carto scope (default \"hive-mcp\")
     :preview?      — when true, only render façade-spit; return composed
                      patch but with :dry-run true"
  [{:keys [source-file source-ns partition source-ns-doc scope preview?]
    :or {scope "hive-mcp" preview? false}}]
  (cond
    (str/blank? source-ns)
    {:error "source-ns required"}

    (or (empty? partition)
        (not (every? partition-entry-valid? partition)))
    {:error "partition must be a non-empty vec of valid spec maps"}

    :else
    (let [enriched-partition
          (mapv (fn [{:keys [target-ns target-alias] :as e}]
                  (assoc e :target-alias (or target-alias (derive-alias target-ns))))
                partition)

          ;; SPLIT-NS-V2: full sibling map {qn -> {:ns target-ns :as alias}}.
          ;; Each extract receives this map minus its own qns so bare refs
          ;; to other clusters get rewritten to `alias/short-name` + the
          ;; sibling libspec gets injected into the target file's :require.
          full-sibling-aliases
          (into {}
                (mapcat (fn [{:keys [target-ns target-alias source-qns]}]
                          (map (fn [qn] [qn {:ns target-ns :as target-alias}])
                               source-qns))
                        enriched-partition))

          sibling-qn->target-ns
          (into {} (map (fn [[qn {:keys [ns]}]] [qn ns]) full-sibling-aliases))

          ;; 1. Run extract-namespace per partition entry
          extracts
          (mapv (fn [{:keys [target-ns target-file source-qns visibility]
                      :or {visibility :public}}]
                  (let [vis            (if (= :private visibility) :private :public)
                        own-qns        (set source-qns)
                        sibling-subset (into {}
                                             (remove (fn [[qn _]] (own-qns qn)))
                                             full-sibling-aliases)]
                    (extract-ns/extract-namespace
                      {:source-qns       source-qns
                       :target-ns        target-ns
                       :target-file      target-file
                       :source-file      source-file
                       :visibility       vis
                       :alias-mode       :none   ; façade is emitted separately
                       :sibling-aliases  sibling-subset
                       ;; Guard is still useful for catching genuinely missing
                       ;; deps (not in any sibling cluster). extract-ns now
                       ;; subtracts sibling short-names internally before
                       ;; reporting.
                       :scope            scope})))
                enriched-partition)

          extract-errors (filter :error extracts)]

      (if (seq extract-errors)
        {:error    :extracts-failed
         :detail   (mapv #(select-keys % [:error :detail]) extract-errors)
         :extracts extracts}
        (let [composed (reduce patch/concat-patch patch/empty-patch extracts)
              facade-content (build-facade-content
                               {:source-ns     source-ns
                                :source-ns-doc source-ns-doc
                                :partition     enriched-partition})]
          (log/info "split-namespace:" source-ns "->" (count enriched-partition)
                    "targets;" (count (:ops composed))
                    "patch ops composed; façade" (count facade-content) "bytes")
          {:patch       composed
           :facade-spit {:file source-file :content facade-content}
           :extracts    extracts
           :partition   enriched-partition
           :sibling-qn->target-ns sibling-qn->target-ns
           :dry-run     preview?})))))

(defn preview-facade
  "Render only the façade content for `source-ns` + `partition`, without
   touching extract-namespace. Useful for visual review of the planned
   re-exports before committing to the full split."
  [{:keys [source-ns source-ns-doc partition]}]
  (build-facade-content
    {:source-ns     source-ns
     :source-ns-doc source-ns-doc
     :partition     (mapv (fn [{:keys [target-ns target-alias] :as e}]
                            (assoc e :target-alias
                                   (or target-alias (derive-alias target-ns))))
                          partition)}))
