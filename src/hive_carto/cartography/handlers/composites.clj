(ns hive-carto.cartography.handlers.composites
  "Handlers for extract-namespace, rename-symbol, prune-requires,
   carto_move_forms, carto_update_callers_requires."
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
 :refer
 [text-result
  error-result
  coerce-string-vec
  coerce-bool
  normalize-params
  iso-gate-opts
  preview-requested?]]
            [hive-carto.carto-editing.composites :as composites]
            [hive-carto.carto-editing.move-forms :as mf]
            [hive-carto.carto-editing.update-callers :as upc]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.artisan.carto.suggest.core :as suggest-core]
            [hive-carto.carto-editing.path-rewrite :as path-rewrite]
            ;; Load built-in suggest impls so their defmethods register at
            ;; boot. `suggest-core` intentionally depends only on protocols
            ;; (DIP); without these side-effect requires the multimethod
            ;; registries stay empty and every call returns
            ;; :unknown-algorithm.
            [hive-carto.artisan.carto.suggest.clusterers.connected]
            [hive-carto.artisan.carto.suggest.clusterers.constraint]
            [hive-carto.artisan.carto.suggest.clusterers.greedy]
            [hive-carto.artisan.carto.suggest.clusterers.ns-prefix]
            [hive-carto.artisan.carto.suggest.scorers.coupling]
            [hive-carto.artisan.carto.suggest.scorers.modularity]
            [hive-carto.artisan.carto.suggest.rankers.simple]
            [hive-carto.artisan.carto.suggest.rankers.pareto]
            [hive-carto.artisan.carto.suggest.namers.prefix]
            [hive-carto.artisan.carto.suggest.namers.role-token]
            [hive-carto.carto-editing.move-namespace :as move-ns]
            [hive-carto.cartography.mutation-runner :as mutation]
            [hive-carto.artisan.carto.suggest.clusterers.label-prop]
            [hive-carto.artisan.carto.recipes.rename :as rename]
            [hive-carto.cartography.search-paths :as sp]
            [hive-carto.carto-editing.kondo-cache :as kc]
            [hive-carto.cartography.refs :as refs]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.read.callees :as callees]
            [hive-carto.cartography.handlers.foreign-tx :as foreign-tx]
            [hive-carto.cartography.handlers.rename-verdict :as rv]))

(defn- qn-short-name
  "Name half of a qualified name (`foo.bar/baz` -> `\"baz\"`). nil when the qn
   carries no `/`."
  [qn]
  (second (str/split (str qn) #"/" 2)))

(defn- extract-edge-migration
  "The call edges an extract-namespace RELABELS, plus the aliases it mints.

   Moving a form does not change what it calls — it changes the namespace the
   call is ATTRIBUTED to. Every edge leaving a moved form is therefore the
   relabel of an edge that already existed, in three shapes:
     - leaving the cluster  moved/f -> X              callee unchanged
     - inside the cluster   moved/f -> moved/g        both ends relabelled
     - the op's own aliases old-ns/f -> target-ns/f, minted by
                            :alias-mode :def-private for back-compat

   Declaring them here keeps the iso gate both meaningful and usable: the gate
   still refuses a genuinely new edge — which is exactly what is left over once
   the mechanical consequences are subtracted — and the caller is no longer
   asked to transcribe ~19 of its own per extracted cluster.

   Reads the PRE-move callee sets from the stored index, so it must run before
   the patch is applied. Returns [{:from qn :to qn} ...], sorted and distinct."
  [source-qns target-ns alias-mode scope]
  (let [moved    (into {}
                       (keep (fn [q]
                               (when-let [n (qn-short-name q)]
                                 [q (str target-ns "/" n)])))
                       source-qns)
        relabel  (fn [q] (get moved q q))
        callees  (:qn->callees
                  (callees/batch-call-edges-by-qn {:qns   (vec (keys moved))
                                                   :scope scope}))
        relabels (for [[old new-qn] moved
                       callee       (get callees old)
                       to           (distinct [callee (relabel callee)])]
                   {:from new-qn :to to})
        aliases  (when (= :def-private alias-mode)
                   (for [[old new-qn] moved] {:from old :to new-qn}))]
    (vec (sort-by (juxt :from :to) (distinct (concat relabels aliases))))))

(defn- extract-alias-reexports
  "The re-export points extract-namespace MINTS. Under `:alias-mode
   :def-private` a source qn is left behind as an alias forwarding into the
   target ns; once the op also re-points the callers, each is an orphaned
   re-export BY CONSTRUCTION.

   Declaring them is the difference between the gate reporting a fault and the
   op rubber-stamping its own intent. `:alias-mode :none` mints nothing, so
   there is nothing to declare. Every UNDECLARED orphan still fails.

   The 3-arity reads the aliases off the built `patch`'s :patch/alias-def ops:
   the recipe emits an alias only where `plan-alias/alias-needed?` says one is
   used, and the waiver is derived from those SAME ops, so it never waives a
   re-export the op did not mint. Short names are unique within one
   extraction (they all land in one target ns)."
  ([source-qns alias-mode]
   (when (= :def-private alias-mode)
     (vec (sort source-qns))))
  ([source-qns alias-mode patch]
   (when (= :def-private alias-mode)
     (let [minted (into #{}
                        (comp (filter #(= :patch/alias-def (:adt/variant %)))
                              (map :name))
                        (patch/flatten-patch patch))]
       (vec (sort (filter #(contains? minted (qn-short-name %)) source-qns)))))))

(defn handle-extract-namespace
  "Extract N forms from their source files into a new target namespace.
   Builds a CartoPatch (data), optionally previews, then applies with
   snapshot-based rollback.

   Params:
     source-qns  — vec of qualified names [\"ns/fn-a\" \"ns/fn-b\"]
     target-ns   — destination namespace string
     target-file — optional explicit file path (derived from target-ns if nil)
     file        — optional source file (alias source-file): read the source-qns
                   from it when the KG misses them (single-file, KG-free)
     visibility  — \"public\" (default) or \"private\"
     alias-mode  — \"def-private\" (default) or \"none\"
     scope       — project scope (default: hive-mcp)
     preview?    — dry-run: return patch preview without applying

   The iso-gate controls (:allowed-new-edges, :allowed-missing-requires,
   :allowed-orphaned-reexports, :skip-verify?, :verify?) reach `apply-patch!`
   through `iso-gate-opts`, the same projection every other apply-patch!
   handler uses.

   The op DECLARES ITS OWN edge migration on top of whatever the caller passed:
   `extract-edge-migration` derives the relabelled call edges from
   (source-qns, target-ns) and `extract-alias-reexports` names the back-compat
   aliases it mints, so an ordinary extraction needs no hand-written waivers.
   Both are derived from the PRE-move index and are reported as
   :declared-edges / :declared-reexports; anything left over is a genuinely new
   edge and still fails the gate.

   :project-dir is resolved HERE and injected, because the recipe's fallback
   guesses <hive-root>/<project-id> and so names a directory a project laid
   out any other way does not have — the new target file then lands outside
   the scope and the patch is refused."
  [{:keys [source-qns target-ns target-file source-file file visibility alias-mode scope preview?]
    :as   params}]
  (let [qn-vec (coerce-string-vec source-qns)
        scope* (config/resolve-scope-or-pwd scope)
        mode   (keyword (or alias-mode "def-private"))
        ;; Every preview spelling (`:preview true` included) previews.
        preview? (or preview? (preview-requested? params))]
    (cond
      (empty? qn-vec)
      (error-result (str "Provide 'source-qns' — non-empty vector of qualified names "
                         "(e.g. [\"my.ns/foo\" \"my.ns/bar\"])"))

      (str/blank? target-ns)
      (error-result "Provide 'target-ns' — destination namespace string")

      :else
      (let [patch-or-err (composites/extract-namespace
                          {:source-qns  qn-vec
                           :target-ns   target-ns
                           :target-file target-file
                           :source-file (some #(when-not (str/blank? %) %) [source-file file])
                           :visibility  (keyword (or visibility "public"))
                           :alias-mode  mode
                           :project-dir (config/scope->project-dir scope*)
                           :scope       scope*})]
        (if (:error patch-or-err)
          (error-result (:error patch-or-err)
                        (merge (select-keys patch-or-err [:reason :file])
                               (:detail patch-or-err)))
          (if preview?
            (text-result (assoc (patch/render-preview patch-or-err)
                                :command "extract-namespace"
                                :preview? true))
            ;; Derived BEFORE the apply: the migration reads the moved forms'
            ;; callee sets off the pre-move index, which the patch invalidates.
            (let [migration (extract-edge-migration qn-vec target-ns mode scope*)
                  reexports (extract-alias-reexports qn-vec mode patch-or-err)
                  gate   (cond-> (iso-gate-opts params)
                           (seq migration)
                           (update :allowed-new-edges (fnil into []) migration)
                           (seq reexports)
                           (update :allowed-orphaned-reexports (fnil into []) reexports))
                  result (patch-apply/apply-patch! patch-or-err
                                                   (assoc gate :scope scope*))
                  ok?    (contains? result :ok)
                  base   {:command    "extract-namespace"
                          :scope      scope*
                          :source-qns qn-vec
                          :target-ns  target-ns
                          :preview?   false
                          :declared-edges     (count migration)
                          :declared-reexports (count reexports)
                          :ok?        ok?}]
              (text-result
               (if ok?
                 (merge base (:ok result))
                 (merge base (dissoc result :ok)))))))))))

(defn handle-suggest-extraction
  "MCP handler for suggest-extraction. Parse params, invoke core/suggest-extraction,
   format a text-result (candidates) or error-result (missing-ns / unknown-algorithm)."
  [params]
  (let [{:keys [ns scope clusterer scorer ranker namer limit min-size max-size]
         :as   _p}
        (normalize-params params)
        ;; Accept :clusterer as either a keyword (:greedy-cohesion) or a map
        ;; ({:type :greedy-cohesion :weights ...}). Normalize to map.
        ;; Accept a string clusterer/scorer/etc. from the MCP layer, tolerating
        ;; a leading colon (":greedy-cohesion" AND "greedy-cohesion" both work).
        ;; Without the strip, (keyword ":greedy-cohesion") mints a malformed
        ;; keyword named ":greedy-cohesion" -> :unknown-algorithm.
        norm-cfg (fn [v default-type]
                   (cond
                     (keyword? v) {:type v}
                     (map? v)     v
                     (nil? v)     {:type default-type}
                     (string? v)  {:type (keyword (str/replace v #"^:" ""))}
                     :else        {:type (keyword (str v))}))
        result (suggest-core/suggest-extraction
                 {:ns         ns
                  :scope      (or scope "hive-knowledge")
                  :clusterer  (norm-cfg clusterer :connected-components)
                  :scorer     (norm-cfg scorer    :coupling-ratio)
                  :ranker     (norm-cfg ranker    :simple-cohesion)
                  :namer      (norm-cfg namer     :longest-common-prefix)
                  :limit      limit
                  :min-size   min-size
                  :max-size   max-size})]
    (if (:error result)
      (error-result {:command "suggest-extraction" :error result})
      (text-result  {:command "suggest-extraction" :candidates result}))))

(defn handle-kg-rewrite-paths
  "MCP handler for kg-rewrite-paths. Sed-like prefix rewrite across disc
   entities + memory-entry file tags — survives $HOME changes without
   deleting KG data.

   Params:
     :from       — old path prefix (e.g. \"/home/alice\")
     :to         — new path prefix (e.g. \"/home/charlie\")
     :scope      — project-id
     :dry-run?   — when true, return preview without transacting (default false)
     :entry-limit — max memory entries to scan (default 10000)"
  [params]
  (let [{:keys [from to scope dry-run? entry-limit]}
        (normalize-params params)
        result (path-rewrite/rewrite-paths!
                 (cond-> {:from from :to to :scope scope}
                   (some? dry-run?)    (assoc :dry-run?    (coerce-bool dry-run?))
                   (some? entry-limit) (assoc :entry-limit entry-limit)))]
    (if (:error result)
      (error-result {:command "kg-rewrite-paths" :error (:error result)})
      (text-result (assoc result :command "kg-rewrite-paths")))))

(defn- heal-incomplete-rename!
  "Finish a rename the KG-driven patch left partial.

   Caller discovery runs off KG edges, so a caller the index has not yet seen
   yields no patch and its reference to `old-name` survives — an uncompilable
   file reported as a success. For each file in `files`, re-read it and, if a
   reference survives, rewrite the whole file with the AST rename.

   Returns {:healed [file..] :still-incomplete [file..]}; both empty means the
   patch was already complete."
  [files qn new-name]
  (let [old-name (or (second (str/split (str qn) #"/" 2)) (str qn))]
    (reduce
     (fn [acc f]
       ;; Read, check and rewrite as one step under the file's carto lock, so
       ;; an edit landing between the read and the rewrite is never lost.
       (let [res (try (fg/update-file!
                       f (fn [src]
                           (when (and src (not (rename/rename-complete? src old-name new-name)))
                             (rename/rename-all-in-text src old-name new-name nil))))
                      (catch Throwable _ nil))]
         (cond
           (or (nil? res) (nil? (:old res)))          (update acc :still-incomplete conj f)
           (:written? res)                            (update acc :healed conj f)
           (rename/rename-complete? (:old res) old-name new-name) acc
           :else                                      (update acc :still-incomplete conj f))))
     {:healed [] :still-incomplete []}
     (distinct (remove str/blank? files)))))

(defn- live-callers
  "Every reference to `qn` re-derived from SOURCE by clj-kondo rather than read
   from stored KG edges. Returns

     {:files #{abs-path…}   every file holding a reference or a definition
      :qns   #{caller-qn…}} the enclosing form of each reference

   The rename patch discovers callers off `:depends-on` edges, so a caller the
   index has not seen yields no patch and its reference survives the rename.
   Source is the only evidence that settles which files and callers those are.

   Returns nil — never an empty map — when the analysis cannot run, so the
   caller can tell 'no other callers' from 'no evidence'."
  [qn scope]
  (r/rescue nil
    (when-let [paths (seq (sp/scope->search-paths scope))]
      (let [ana (kc/analyze (vec paths))]
        (when-not (:error ana)
          (let [{:keys [references definitions]} (refs/find-references ana (str qn))]
            {:files (into #{} (keep :file) (concat references definitions))
             :qns   (into #{} (keep :qn) references)}))))))

(defn- rename-edge-migration
  "The call edges a rename RELABELS: every caller that referenced `qn` now
   references the same var under `new-name`.

   A rename introduces no coupling that was not already there — it renames one
   END of edges that already exist. Declaring the migration here is what keeps
   the iso gate both meaningful and usable: the gate still refuses a genuinely
   new edge, and the caller is not asked to transcribe a list the op already
   knows."
  [qn new-name caller-qns]
  (let [ns-part (first (str/split (str qn) #"/" 2))
        new-qn  (str ns-part "/" new-name)]
    (mapv (fn [caller] {:from caller :to new-qn}) (sort caller-qns))))

(defn- single-file-fallback?
  "True when a rename whose qn did not resolve (`miss`) may rename by text in
   `file` alone. Not when the index has the name and the file no longer defines
   it (:qn-index-stale): what carries the name there is a parameter or a call."
  [file miss]
  (and (not (str/blank? file))
       (not= :qn-index-stale (:reason miss))))

(defn handle-rename-symbol
  "Rename a symbol across all callers. Builds a CartoPatch from KG edges,
   optionally previews, then applies.

   Params:
     qn       — qualified name to rename (e.g. \"my.ns/old-fn\")
     new-name — new short name (e.g. \"new-fn\")
     scope    — project scope (default: hive-mcp)
     file     — absolute path; enables a KG-free single-file fallback when the
                qn can't be resolved via the KG (dep-less / unscanned project).
                Cross-FILE callers are NOT updated in this mode.
     preview? — dry-run
     allow-unverified? — accept a rename whose source caller discovery could
                not run as :ok? true

   Caller discovery for the patch runs off stored KG edges, which can miss a
   file the index has not seen. Source settles two things the KG cannot:

     - WHICH FILES TO CHECK. `live-callers` re-derives every referencing file
       with clj-kondo BEFORE the patch is applied, unioned with the files the
       patch touched. Each is re-read afterwards and any surviving reference is
       rewritten; :healed-files names those, and :still-incomplete downgrades
       :ok? to false.
     - WHICH EDGES THE OP ITSELF RELABELS. Those are declared to the iso gate
       via `rename-edge-migration`, so a rename no longer asks its caller to
       transcribe its own edge migration.

   When live discovery cannot run, only the touched files are checked: the
   answer carries :caller-discovery :kg-only, :caller-evidence :unavailable and
   :ok? false unless :allow-unverified?. A name that also names a clojure.core
   var carries :warning, since a stale caller resolves to the core var
   silently. The verdict is `rename-verdict/rename-outcome`.

   A qn a FOREIGN language tier owns is renamed by that tier's own reference
   sites, through `handlers.foreign-tx/rename-symbol`, which answers nil for
   every Clojure qn."
  [{:keys [qn function new-name scope file preview?] :as params}]
  (let [qn     (or qn function)
        scope* (config/resolve-scope-or-pwd scope)
        ;; Every preview spelling (`:preview true` included) previews.
        preview? (or preview? (preview-requested? params))]
    (cond
      (str/blank? qn)
      (error-result "Provide 'qn' — qualified name to rename (e.g. \"my.ns/old-fn\")")

      (str/blank? new-name)
      (error-result "Provide 'new-name' — new short name (e.g. \"new-fn\")")

      :else
      (or
       (foreign-tx/rename-symbol params)
       (let [patch-or-err (composites/rename-symbol
                           {:qn       qn
                            :new-name new-name
                            :scope    scope*})]
         (if (:error patch-or-err)
           ;; KG resolution missed. With an explicit :file, fall back to a
           ;; single-file AST rename (no caller graph). Otherwise surface the
           ;; original (KG-cause) error.
           (if-not (single-file-fallback? file patch-or-err)
             (error-result (:error patch-or-err) (:detail patch-or-err))
             (let [sf (composites/single-file-rename
                       {:qn qn :new-name new-name :file file})]
               (cond
                 (:error sf)
                 (error-result (:error sf))

                 (not (:changed? sf))
                 (text-result {:command "rename-symbol" :qn qn :new-name new-name
                               :file file :mode :single-file :ok? true :changed? false
                               :note (str "No occurrences of '" (:old-name sf) "' found in " file)
                               :caveat (:caveat sf)})

                 preview?
                 (text-result {:command "rename-symbol" :qn qn :new-name new-name
                               :file file :mode :single-file :preview? true
                               :new-content (:new-content sf) :caveat (:caveat sf)})

                 :else
                 (do (fg/guarded-write! file (:new-content sf))
                     (text-result {:command "rename-symbol" :qn qn :new-name new-name
                                   :file file :mode :single-file :ok? true :changed? true
                                   :caveat (:caveat sf)})))))
           (if preview?
             (text-result (let [warning (rv/core-collision qn new-name)]
                            (cond-> (assoc (patch/render-preview patch-or-err)
                                           :command "rename-symbol"
                                           :preview? true)
                              warning (assoc :warning warning))))
             ;; Source-derived BEFORE the apply: once the def is renamed the old
             ;; qn no longer resolves, so this is the last moment the reference
             ;; set can be established from source.
             (let [callers (live-callers qn scope*)
                   gate    (cond-> (iso-gate-opts params)
                             (seq (:qns callers))
                             (update :allowed-new-edges (fnil into [])
                                     (rename-edge-migration qn new-name (:qns callers))))
                   result  (patch-apply/apply-patch! patch-or-err
                                                     (assoc gate :scope scope*))
                   applied (contains? result :ok)
                   payload (if applied (:ok result) (dissoc result :ok))
                   touched (or (seq (:files-changed payload))
                               (seq (keep :file (:results payload))))
                   suspect (distinct (concat touched (:files callers)))
                   heal    (when applied
                             (heal-incomplete-rename! suspect qn new-name))]
               (text-result
                (merge {:command  "rename-symbol"
                        :scope    scope*
                        :qn       qn
                        :new-name new-name
                        :preview? false}
                       payload
                       (rv/rename-outcome
                        {:applied?          applied
                         :callers           callers
                         :heal              heal
                         :scope             scope*
                         :qn                qn
                         :new-name          new-name
                         :allow-unverified? (true? (coerce-bool
                                                    (:allow-unverified? params)))})))))))))))

(defn handle-prune-requires
  "Remove unused requires from a file.

   Params:
     file     — absolute file path
     scope    — project scope (default: hive-mcp)
     preview? — dry-run"
  [{:keys [file scope preview?]}]
  (cond
    (str/blank? file)
    (error-result "Provide 'file' — absolute file path")

    :else
    (let [patch-or-err (composites/prune-requires
                        {:file  file
                         :scope (config/resolve-scope-or-pwd scope)})]
      (if (:error patch-or-err)
        (error-result (:error patch-or-err) (:detail patch-or-err))
        (if (zero? (patch/patch-count patch-or-err))
          (text-result {:command "prune-requires"
                        :ok      true
                        :pruned  0
                        :message "Nothing to prune"})
          (if preview?
            (text-result (assoc (patch/render-preview patch-or-err)
                                :command "prune-requires"
                                :preview? true))
            (let [result (patch-apply/apply-patch! patch-or-err
                                                   {:scope (config/resolve-scope-or-pwd scope)})
                  ok?    (contains? result :ok)
                  base   {:command    "prune-requires"
                          :scope      (config/resolve-scope-or-pwd scope)
                          :file       file
                          :preview?   false
                          :ok?        ok?}]
              (text-result
               (if ok?
                 (merge base (:ok result))
                 (merge base (dissoc result :ok)))))))))))

(defn handle-carto-move-forms
  "Atomically transfer top-level forms from their source namespaces into
   a single target namespace. Composes W1 primitives (delete-form /
   insert-form / ensure-require) with `compute-cut-edges` to derive
   requires + backward-compat re-exports. ACID semantics via filesystem
   snapshot + rollback on first failing step."
  [{:keys [qns target-ns scope preview?]}]
  (let [qn-vec (coerce-string-vec qns)]
    (cond
      (empty? qn-vec)
      (error-result (str "Provide 'qns' — non-empty vector of qualified names "
                         "(e.g. [\"my.ns/foo\" \"my.ns/bar\"])"))

      (str/blank? target-ns)
      (error-result "Provide 'target-ns' — destination namespace string")

      :else
      (let [result (mf/move-forms {:qns       qn-vec
                                   :target-ns target-ns
                                   :scope     scope
                                   :preview?  (boolean preview?)})
            ok?    (contains? result :ok)
            base   {:command    "carto_move_forms"
                    :scope      (config/resolve-scope-or-pwd scope)
                    :qns        qn-vec
                    :target-ns  target-ns
                    :preview?   (boolean preview?)
                    :ok?        ok?}]
        (text-result
         (cond
           ok?   (merge base (:ok result))
           :else (merge base (dissoc result :ok))))))))

(defn handle-move-namespace
  "Move a whole namespace in one Carto operation.

   Params:
     source-ns   - existing namespace to move
     target-ns   - destination namespace
     target-file - optional explicit target file path
     scope       - project scope or absolute project path
     directory   - absolute project path; preferred when available
     preview?    - dry-run plan without writes"
  [{:keys [source-ns target-ns target-file scope directory preview?]}]
  (let [preview?        (boolean (coerce-bool preview?))
        raw-scope       (or directory scope)
        effective-scope (config/resolve-scope-or-pwd raw-scope)
        project-dir     (config/scope->project-dir (or raw-scope effective-scope))
        result          (mutation/run-mutation!
                         {:operation :move-namespace
                          :scope effective-scope
                          :preview? preview?
                          :execute!
                          (fn []
                            (move-ns/move-namespace
                             (cond-> {:source-ns source-ns
                                      :target-ns target-ns
                                      :project-dir project-dir
                                      :preview? preview?}
                               (not (str/blank? target-file))
                               (assoc :target-file target-file))))})]
    (if (:error result)
      (error-result (:error result))
      (text-result
       (merge {:command "move-namespace"
               :scope effective-scope
               :project-dir project-dir
               :preview? preview?}
              (:ok result))))))

(defn handle-carto-update-callers
  "Propagate an ns extraction to every caller's :require declaration.

   Composes the W1 primitives: `cq/compute-cut-edges` → per-caller
   ns-edit (add-require target-ns, optionally remove-require source-ns)
   → atomic apply-with-rollback.

   Params:
     moved-qns                — vector of qualified names that moved [required]
     source-ns                — original ns [required]
     target-ns                — new ns [required]
     target-alias             — :as for target-ns (default: last dot-segment)
     scope                    — project scope (default: hive-mcp)
     preview?                 — dry-run: no disk writes (default false)
     remove-source-if-unused? — drop source-ns require when caller has no
                                un-moved source-ns deps (default true)

   Returns the public ROP from `upc/update-callers-requires!` lifted into
   the MCP text response."
  [{:keys [moved-qns source-ns target-ns target-alias scope
           preview? remove-source-if-unused?]}]
  (let [qn-vec (coerce-string-vec moved-qns)]
    (cond
      (empty? qn-vec)
      (error-result (str "Provide 'moved-qns' — non-empty vector of qualified "
                         "names that moved from source-ns to target-ns."))

      (str/blank? source-ns)
      (error-result "Provide 'source-ns' — original namespace string.")

      (str/blank? target-ns)
      (error-result "Provide 'target-ns' — new namespace string.")

      :else
      (let [result (upc/update-callers-requires!
                    {:moved-qns               qn-vec
                     :source-ns               source-ns
                     :target-ns               target-ns
                     :target-alias            (when-not (str/blank? target-alias)
                                                target-alias)
                     :scope                   scope
                     :preview?                (boolean (coerce-bool preview?))
                     :remove-source-if-unused? (let [b (coerce-bool
                                                        remove-source-if-unused?)]
                                                 (if (nil? b) true b))})
            ok?    (contains? result :ok)
            base   {:command   "carto_update_callers_requires"
                    :scope     (config/resolve-scope-or-pwd scope)
                    :source-ns source-ns
                    :target-ns target-ns
                    :moved-qns qn-vec
                    :ok?       ok?}]
        (text-result
         (if ok?
           (merge base (:ok result))
           (merge base {:error   (:error result)
                        :details (dissoc result :error)})))))))