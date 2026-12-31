;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.rename
  "Recipe: rename-symbol — produces a CartoPatch that renames a qn
   across all callers, updating definition site + every reference.

   Pure — reads via queries, produces patch data only."
  (:require [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.read :as queries]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.artisan.carto.plan.resolve-qns :as resolve-qns]
            [hive-dsl.result :refer [rescue]]
            [hive-spi.log.ports :as log]
            [hive-carto.artisan.carto.kernel.target :as target]
            [hive-carto.carto-editing.satellite-sites :as sites]))

(defn- rename-target?
  "True when `tok` is a symbol whose unqualified name equals `old-name`.
   Keywords are intentionally excluded — they share spelling with vars
   but are not var references."
  [tok old-name]
  (and (symbol? tok) (= (clojure.core/name tok) old-name)))

(defn- renamed-symbol
  "Build the replacement symbol: preserve any namespace prefix on `tok`,
   swap the unqualified name for `new-name`."
  [tok new-name]
  (if-let [s-ns (namespace tok)]
    (symbol s-ns new-name)
    (symbol new-name)))

(defn rename-in-form-text
  "Replace references to `old-name` with `new-name` in `form-text`.

   AST walk via rewrite-clj: substitutes symbol TOKEN nodes whose
   unqualified name equals `old-name`. Handles all three reference
   shapes uniformly:
   - bare `old-name`            (same-ns reference)
   - `alias/old-name`           (aliased reference)
   - `full.ns/old-name`         (fully qualified reference)

   Strings, comments, and keywords are skipped because the zipper
   sees them as non-symbol nodes, which eliminates the false-positive
   substring matches the regex implementation produced.

   The `:token` guard is load-bearing, not an optimisation. `z/sexpr` of a
   `:meta` node answers the symbol it WRAPS, metadata and all, so a bare
   `symbol?` test matches `^:private old-name` and `z/replace` then swaps the
   whole wrapper for a plain symbol: the rename silently un-privates the def
   and drops every other reader-macro tag on it. Skipping the wrapper lets the
   walk descend to the symbol token inside, which renames correctly and leaves
   the metadata exactly where it was.

   `ns-name` is retained for API compatibility: the zipper preserves
   any namespace prefix on the matched symbol verbatim, so no separate
   fully-qualified pass is required."
  [form-text old-name new-name _ns-name]
  (loop [zloc (z/of-string form-text)]
    (if (z/end? zloc)
      (z/root-string zloc)
      (let [tok (when (= :token (z/tag zloc))
                  (rescue :?_current-ns_?/skip
                    (z/sexpr zloc)))]
        (if (rename-target? tok old-name)
          (recur (z/next (z/replace zloc (renamed-symbol tok new-name))))
          (recur (z/next zloc)))))))

(defn constructor-names
  "Generated constructor symbol renames for a defrecord/deftype: the positional
   `->Old` and the map `map->Old` factory fns Clojure auto-generates. Returns a
   map {\"->Old\" \"->New\", \"map->Old\" \"map->New\"}. Harmless when the symbol
   is not a record type — those tokens simply never appear to match."
  [old-name new-name]
  {(str "->" old-name)    (str "->" new-name)
   (str "map->" old-name) (str "map->" new-name)})

(defn rename-all-in-text
  "Like `rename-in-form-text` but in ONE AST walk also swaps the generated
   defrecord/deftype constructor symbols (->Old/map->Old → ->New/map->New).
   Used by single-file rename so renaming a record type also fixes its
   constructor call sites. Namespace prefixes on matched symbols are preserved."
  [form-text old-name new-name _ns-name]
  (let [ctor (constructor-names old-name new-name)]
    (loop [zloc (z/of-string form-text)]
      (if (z/end? zloc)
        (z/root-string zloc)
        (let [tok (rescue :?_current-ns_?/skip
                    (z/sexpr zloc))]
          (cond
            (rename-target? tok old-name)
            (recur (z/next (z/replace zloc (renamed-symbol tok new-name))))

            (and (symbol? tok) (contains? ctor (clojure.core/name tok)))
            (recur (z/next (z/replace zloc (renamed-symbol tok (get ctor (clojure.core/name tok))))))

            :else
            (recur (z/next zloc))))))))

(defn rename-complete?
  "True when no symbol reference to `old-name` survives in `content`.

   The oracle is the substitution itself — re-running the rename must be a
   no-op — so this can never disagree with what the rename would match."
  [content old-name new-name]
  (= content (rename-all-in-text content old-name new-name nil)))

(defn single-file-rename
  "KG-free rename within ONE file. Renames every reference to the qn's short
   name — plus the generated defrecord/deftype constructors `->Old`/`map->Old`
   — to `new-name`, via a whole-file AST walk (`rename-all-in-text`). No KG, no
   caller graph: cross-FILE callers are NOT updated (surfaced as `:caveat`).

   This is the fallback for dep-less / unscanned projects where the KG-backed
   `rename-symbol` cannot resolve the qn or discover callers.

   Params: {:qn str :new-name str :file str}
   Returns {:ok true :file str :new-content str :changed? bool :caveat str}
           or {:error str}."
  [{:keys [qn new-name file]}]
  (cond
    (str/blank? file)     {:error "single-file rename requires :file (absolute path)"}
    (str/blank? new-name) {:error "new-name is required"}
    :else
    (let [[_ns old-name] (file-ops/parse-qn qn)
          old-name       (or old-name qn)]
      (if (str/blank? old-name)
        {:error (str "qn must carry a name to rename: " qn)}
        (rescue {:error (str "Cannot read file: " file)}
          (let [src (slurp file)
                out (rename-all-in-text src old-name new-name nil)]
            {:ok         true
             :file       file
             :old-name   old-name
             :new-name   new-name
             :new-content out
             :changed?   (not= src out)
             :caveat     "single-file mode: cross-file callers NOT updated (no KG — run carto scan for a project-wide rename)"}))))))

;; =============================================================================
;; Rename Symbol Composite
;; =============================================================================

(defn rename-symbol
  "Build a CartoPatch that renames a qualified symbol across all callers.

   Pure — reads KG edges but produces patch DATA, no disk writes.

   Params:
     :qn       — qualified name to rename (e.g. my.ns/old-name)
     :new-name — new short name (e.g. new-name)
     :scope    — project scope (default hive-mcp)

   Ports (defaults are the live index):
     :resolve-fn — (fn [qn scope]) -> {:file :form-text …}, default
                   `resolve-qns/resolve-qn`
     :callers-fn — `queries/carto-callers` shape
     :schemas-fn — the :has-schema lookup `satellite-sites` reads

   FILES. A satellite rewrite names the copy in the checkout `:scope` names
   (`satellite-sites/satellite-files` maps every file through
   `write-target/qn-write-file`): under a linked worktree's scope the
   worktree's own copy of each contract file. A contract file the worktree
   holds no copy of is not a site there and gets no op, so one main-only file
   cannot get the whole rename refused as :patch/outside-scope.

   Returns CartoPatch or {:error str}.

   Strategy:
   1. Resolve qn to file:line via KG
   2. Discover callers via queries/carto-callers (unions over all of the qn's
      snippet entry-ids)
   3. For each caller: read form text, build :patch/replace-form replacing
      old-name references with new-name
   4. Build :patch/replace-form for the definition itself
   5. Rewrite the subject of every attached (m/=> old-name …)/(s/fdef old-name …)
      satellite via a positional (nameless-form) replace so the contract tracks
      its renamed target — including satellites written in ANOTHER file, which
      `satellite-sites` finds through the :has-schema index. The rewriter
      preserves any namespace prefix on the matched symbol, so a satellite
      spelled `alias/old` stays `alias/old-renamed` rather than losing its
      qualifier.
   6. Compose all patches"
  [{:keys [qn new-name scope resolve-fn callers-fn schemas-fn]
    :or   {scope      "hive-mcp"
           resolve-fn resolve-qns/resolve-qn
           callers-fn queries/carto-callers}}]
  (cond
    (str/blank? qn)
    {:error "qn is required (qualified name, e.g. my.ns/old-name)"}

    (str/blank? new-name)
    {:error "new-name is required (e.g. new-name)"}

    :else
    (let [[ns-name old-name] (file-ops/parse-qn qn)]
      (if-not (and ns-name old-name)
        {:error (str "qn must be qualified (ns/name): " qn)}

        (let [resolution (resolve-fn qn scope)]
          (if (:error resolution)
            resolution

            (let [{:keys [form-text file]} resolution
                  def-new-body (rename-in-form-text form-text old-name new-name ns-name)
                  def-patch    (when (not= form-text def-new-body)
                                 (patch/carto-patch :patch/replace-form
                                                    {:qn qn :new-body def-new-body}))

                  caller-qns   (->> (callers-fn {:qn qn :scope scope})
                                    (map :qn)
                                    distinct
                                    (remove #(= % qn)))

                  caller-patches
                  (into []
                        (keep (fn [cqn]
                                (let [r (resolve-fn cqn scope)]
                                  (when (and r (not (:error r)) (:form-text r))
                                    (let [new-body (rename-in-form-text
                                                    (:form-text r) old-name new-name ns-name)]
                                      (when (not= (:form-text r) new-body)
                                        (patch/carto-patch :patch/replace-form
                                                           {:qn cqn :new-body new-body})))))))
                        caller-qns)

                  ;; Attached-schema carry: rewrite each (m/=> old-name …) subject
                  ;; in place, in EVERY file that declares a contract for this qn.
                  ;; Positional replace (satellites are nameless); descending
                  ;; [line col] WITHIN each file so a length-changing rewrite never
                  ;; shifts a not-yet-applied same-file position (SCHEMA-AA-7).
                  schema-patches
                  (into []
                        (mapcat
                         (fn [[sfile sats]]
                           (->> sats
                                (sort-by (juxt :line :col) #(compare %2 %1))
                                (keep (fn [sch]
                                        (let [nb (rename-in-form-text
                                                  (:text sch) old-name new-name ns-name)]
                                          (when (not= (:text sch) nb)
                                            (patch/carto-patch
                                             :patch/replace-form
                                             {:new-body nb
                                              :target (target/file-position-target
                                                       {:file sfile
                                                        :line (:line sch)
                                                        :col  (:col sch)})}))))))))
                        (group-by :file
                                  (sites/satellite-sites (cond-> {:qn qn :scope scope :file file}
                                                           schemas-fn (assoc :schemas-fn schemas-fn)))))]

              (log/debug "rename-symbol:" qn "->" new-name
                         "def-patch?" (boolean def-patch)
                         "caller-patches:" (count caller-patches)
                         "schema-patches:" (count schema-patches))

              (apply patch/concat-patch
                     (concat (when def-patch [def-patch])
                             caller-patches
                             schema-patches)))))))))
