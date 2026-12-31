;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.move-forms
  "Atomic multi-form transfer between namespaces (move-forms).

   Composes the W1 structural primitives into an ACID refactor:

     delete-form   (rewrite-clj remove)
     insert-form   (rewrite-clj append)
     ensure-require / ns-edit (ns-form surgery)
     compute-cut-edges (KG :depends-on partition for requires + re-exports)

   Pipeline (given `qns` + `target-ns` + `scope`):

     1. Resolve every qn to `{:file :name :source}` by reading form
        source verbatim via `structural/extract-form`.
     2. Derive requires-needed + inbound edges via
        `carto-editing.queries/compute-cut-edges`.
     3. Snapshot every file that will be touched
        (source files + target file + parent dirs of the target file).
     4. Create target ns file when missing, seeded with an ns stub that
        already pulls in the outbound `:require` targets.
     5. For each qn: insert verbatim source into the target file.
     6. For each qn: delete the form from its original source file.
     7. For each source file: add `(:require [target-ns :refer [...]])`
        carrying the short names that left THAT file, so survivors still
        calling a moved form by its bare name keep compiling. A name the
        file already :refers, still defines, or is about to re-export is
        dropped from the :refer; the require itself is never dropped.
     8. For each inbound caller-qn, write a `(def name target-ns/name)`
        re-export into the original source file — backward-compat band-
        aid until `update-callers-requires` rewrites call sites.
     9. Return {:ok {:files-changed [...] :forms-moved N
                     :re-exports-generated N :target-file str}}.

   On any step failure: restore every affected file from snapshot and
   return {:err {:reason kw :step kw :detail any}}. Never throws.

   Operations are modeled as a closed `RefactorOp` sum type so future
   variant additions ripple to `adt-case` consumers via compile-time
   exhaustiveness failures."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.adt :refer [defadt]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.move-forms-tx :as tx]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.config :as carto-config]
            [hive-shape.core :as structural]
            [hive-shape.fs.ops :as file-ops]
            [hive-spi.log.ports :as log]
            [hive-carto.carto-editing.attached-schema :as as]
            [hive-carto.carto-editing.satellite-sites :as sites]
            [rewrite-clj.zip :as z]))

;; =============================================================================
;; RefactorOp ADT
;; =============================================================================

(defadt RefactorOp
  "Closed sum of refactor operations executed by `move-forms`.

   - :refactor/create-file  — spit an ns stub for a brand-new target file
   - :refactor/insert       — append a top-level form to a file
   - :refactor/delete       — remove a named top-level form from a file
   - :refactor/add-require  — add `[ns ...]` to a file's `(:require)`
   - :refactor/re-export    — write a `(def sym target-ns/sym)` stub"
  [:refactor/create-file  {:file string? :content string?}]
  [:refactor/insert       {:file string? :new-body string?}]
  [:refactor/delete       {:file string? :name string?}]
  [:refactor/add-require  {:file string? :ns string?}]
  [:refactor/re-export    {:file string? :name string? :target-ns string?}])

;; =============================================================================
;; Snapshot / Restore (filesystem-level ACID)
;; =============================================================================

(def ^:private absent-sentinel
  "Snapshot sentinel: the file did not exist before the transaction.
   Rollback deletes it if it appeared mid-transaction."
  ::absent)

(defn- file-exists? [^String path]
  (.exists (io/file path)))

(defn- snapshot-files
  "Capture contents of every path in `paths` into `{path content}`.
   Missing files are marked with `absent-sentinel` so rollback deletes
   a file that appeared mid-transaction. Accepts any collection of
   path strings (set/vec/seq); de-duplicates internally."
  [paths]
  (let [unique (distinct (filter (every-pred string? seq) paths))]
    (reduce (fn [acc p]
              (assoc acc p
                     (if (file-exists? p)
                       (slurp p)
                       absent-sentinel)))
            {}
            unique)))

(defn- restore-files!
  "Restore every file to its snapshot state. Returns true iff every
   restore succeeded; individual failures are swallowed so one broken
   write doesn't block the rest of the restore.

   A file this transaction wrote (it has a post-image in `journal`) is
   restored only while it still holds that post-image: a file another edit
   changed since is left alone and makes the rollback report not-ok, instead
   of being overwritten with a snapshot that would erase that edit. A file
   with no journal entry was not written through a journaled path and is
   restored as before.

   Pure best-effort — callers must inspect the :rollback-ok? flag before
   concluding the filesystem is back to pre-transaction state.

   The 1-arity has no journal and restores every file unconditionally."
  ([snapshot] (restore-files! snapshot (atom {})))
  ([snapshot journal]
   (reduce
    (fn [ok? [p content]]
      (let [backup   (when-not (= content absent-sentinel) content)
            entry    (find @journal (fg/canonical-path p))
            this-ok? (r/rescue false
                       (if entry
                         (= :restored (fg/restore-if-unchanged! p backup (val entry)))
                         (do (if (some? backup)
                               (fg/atomic-write! p backup)
                               (fg/delete-file! p))
                             true)))]
        (and ok? this-ok?)))
    true
    snapshot)))

;; =============================================================================
;; QN / Path helpers
;; =============================================================================

(defn- qn->parts
  "'ns/fn' -> {:ns 'ns' :name 'fn'}.  Bare fn -> {:ns nil :name 'fn'}."
  [qn]
  (if-let [idx (str/last-index-of (str qn) "/")]
    {:ns (subs qn 0 idx) :name (subs qn (inc idx))}
    {:ns nil :name qn}))

(defn- ns->path
  "Convert a namespace string to its conventional src-path suffix
   (`foo.bar-baz` -> `foo/bar_baz`)."
  [ns-str]
  (-> ns-str
      (str/replace "." "/")
      (str/replace "-" "_")))

(defn- ns->target-file
  "Resolve a namespace to an on-disk file path. When the file exists,
   returns its absolute path; otherwise returns the conventional
   `<project-dir>/src/<ns-path>.clj` location for fresh creation."
  [target-ns project-dir]
  (or (file-ops/resolve-ns-to-file target-ns project-dir)
      (str project-dir "/src/" (ns->path target-ns) ".clj")))

;; =============================================================================
;; Form extraction (verbatim source)
;; =============================================================================

(defn- read-form-verbatim
  "Extract the verbatim source of `qn` plus any attached function-schema
   forms (associated by subject symbol) from its source file.
   Returns {:qn :ns :name :file :source :schemas} or nil on miss. Each
   schema is {:head-alias :head-name :subject :text :line :require}.
   With an explicit `file*`, that path wins over ns->file resolution, so a
   carto-search-pinned :file is honored even when resolve-ns-to-file cannot
   map the ns (empty-ns qn, or a cross-project row)."
  ([qn project-dir] (read-form-verbatim qn project-dir nil))
  ([qn project-dir file*]
   (let [{:keys [ns name]} (qn->parts qn)
         file (or file* (when ns (file-ops/resolve-ns-to-file ns project-dir)))]
     (when file
       (let [target (structural/extract-form {:file file :name name})]
         (when-not (:error target)
           (let [file-text (r/rescue nil (slurp file))
                 schemas   (when file-text (as/attached-schemas file-text name))]
             {:qn      qn
              :ns      ns
              :name    name
              :file    file
              :source  (:form-str target)
              :schemas (mapv #(assoc % :require (as/schema-require %)) schemas)})))))))

;; =============================================================================
;; NS stub + re-export stub
;; =============================================================================

(defn ns-stub
  "Generate a minimal `(ns ...)` file for a fresh target namespace.
   When `requires` is non-empty, seeds a `:require` clause with
   alphabetically sorted libspecs — deterministic output, safe for golden
   tests.

   Libspecs are rendered inline as `[ns]`, deliberately NOT via
   hive-shape.emit.ns-spec/spec->str: measured 2026-10-23 (criterium, 4
   requires) 4.7 us here vs 244 us via spec->str (a bare [ns] costs ~680 us
   through its cljfmt pass), and the inline form is total by construction:
   it never parses what it builds. an earlier bug report."
  [target-ns requires]
  (let [reqs (sort (distinct requires))
        req-clause
        (when (seq reqs)
          (str "\n  (:require "
               (str/join "\n            "
                         (map #(str "[" % "]") reqs))
               ")"))]
    (str "(ns " target-ns req-clause ")\n")))

(defn re-export-stub
  "Build a backward-compat re-export form: `(def name target-ns/name)`.
   When the original source file still has external callers using
   `ns/name`, this keeps them resolving while call sites are rewritten
   by `update-callers-requires`."
  [sym target-ns]
  (str "(def " sym " " target-ns "/" sym ")"))

;; =============================================================================
;; Inbound-edge -> re-export plan
;; =============================================================================

(defn- plan-re-exports
  "From the inbound cut-edges, derive the list of re-exports to write.
   An inbound edge has `:to` inside the moved set and `:from` outside.
   We emit a re-export in the ORIGINAL source file of the moved form so
   legacy callers (still referencing `original-ns/name`) keep resolving
   to `target-ns/name` while the callers-requires sweep runs async.

   Returns [{:source-file :name :target-ns} ...] deduped."
  [inbound forms target-ns]
  (let [forms-by-name (into {} (map (juxt :name identity) forms))]
    (->> inbound
         (keep (fn [{:keys [to]}]
                 (let [{nm :name} (qn->parts to)]
                   (when-let [form (get forms-by-name nm)]
                     {:source-file (:file form)
                      :name        nm
                      :target-ns   target-ns}))))
         distinct
         vec)))

;; =============================================================================
;; Execute pipeline (private, non-atomic — caller wraps with snapshot)
;;
;; Each step is {op-map -> r/ok | r/err}. `run-steps` threads them through a
;; short-circuiting reduce: first :err halts the chain and is returned verbatim.
;; Every op that already ran is visible on disk, so the caller's snapshot-based
;; rollback is what restores atomicity.
;; =============================================================================

(defn- step-ensure-require!
  "ROP wrapper around `file-ops/ensure-require-in-file`. Threads optional
   :as / :refer so a carried libspec (e.g. [malli.core :as m]) lands intact."
  [{:keys [file ns as refer step]}]
  (let [res (file-ops/ensure-require-in-file
             (cond-> {:file file :ns ns}
               as    (assoc :as as)
               refer (assoc :refer refer)))]
    (if (:error res)
      (r/err :ensure-require-failed
             {:step step :file file :ns ns :detail (:error res)})
      (r/ok res))))

(defn- step-insert-form!
  "ROP wrapper around `file-ops/insert-form-file` (append at EOF)."
  [{:keys [file new-body step name]}]
  (let [res (file-ops/insert-form-file {:file file :new-body new-body})]
    (if (:error res)
      (r/err :insert-form-failed
             {:step step :file file :name name :detail (:error res)})
      (r/ok res))))

(defn- step-delete-form!
  "ROP wrapper around `file-ops/delete-form-file`."
  [{:keys [file name]}]
  (let [res (file-ops/delete-form-file {:file file :qn name})]
    (if (:error res)
      (r/err :delete-form-failed
             {:step :delete-form :file file :name name
              :detail (:error res) :reason (:reason res)})
      (r/ok res))))

(defn- step-strip-schemas!
  "Remove the attached function-schema forms for `subjects` from `file`.
   No-op ok when the file carries none."
  [{:keys [file subjects]}]
  (r/rescue (r/err :strip-schemas-failed {:step :strip-schemas :file file})
    (let [text (slurp file)
          new  (as/strip-schemas text subjects)]
      (when (not= new text) (fg/atomic-write! file new))
      (r/ok {:file file :stripped? (not= new text)}))))

(def ^:private repoint-satellite-text
  "See hive-carto.carto-editing.satellite-sites/repoint-text — the one
   definition of the repoint rule, shared with the extract-ns path so the two
   cannot diverge on how a sibling's contract is retargeted."
  #'sites/repoint-text)

(defn- step-repoint-satellites!
  "Repoint the satellites in `file` that bind a moved subject at its NEW
   namespace.

   The rule, applied uniformly so a cross-file contract is never silently
   split: a satellite MOVES with its subject only when it lives in the
   subject's own file. One written in a sibling file is REPOINTED where it is
   — rewriting someone else's file to relocate their content is the more
   surprising half, and a contract is about a subject, not about a location.

   Repointed subjects are spelled FULLY QUALIFIED, so the sibling needs only a
   plain require of the target ns (added as its own step) and no alias has to
   be invented in a file this move does not own.

   The satellites are stripped and re-appended rather than spliced in place:
   the contract keeps its meaning, not its line number."
  [{:keys [file satellites target-ns]}]
  (r/rescue (r/err :repoint-schemas-failed {:step :repoint-schemas :file file})
    (let [text     (slurp file)
          qns      (into #{} (map :qn) satellites)
          stripped (as/strip-schemas text qns)
          repointed (str/join "\n"
                              (map (fn [s] (repoint-satellite-text (:text s) target-ns (:subject s)))
                                   satellites))
          new-text (str (str/trimr stripped) "\n\n" repointed "\n")]
      (fg/atomic-write! file new-text)
      (r/ok {:file file :repointed (count satellites)}))))

(defn- step-verify-schema-requires!
  "Pre-flight: confirm every carried schema require can be satisfied in the
   target without an alias/refer mismatch or collision. Fails loud (-> rollback)
   so no uncompilable target is committed as ok.

   Reconcile a unique target alias for the same library before applying the
   move; unresolved refer/alias conflicts still fail loud. Return rewritten
   satellite text alongside its resolved libspec for the insertion steps."
  [{:keys [target-file target-exists? requires-needed schemas]}]
  (if (empty? schemas)
    (r/ok {:verified 0 :schemas []})
    (r/rescue (r/err :schema-require-verify-failed
                     {:step :verify-schema-require :file target-file})
      (let [existing (concat (when target-exists? (as/ns-requires (slurp target-file)))
                             (map (fn [n] {:ns n}) requires-needed))
            resolved (loop [pending (seq schemas) known (vec existing) out []]
                       (if-let [schema (first pending)]
                         (let [answer (as/reconcile-schema known schema)]
                           (if (:conflict answer)
                             {:conflicts [(:conflict answer)]}
                             (recur (next pending)
                                    (conj known (:require answer))
                                    (conj out answer))))
                         {:schemas out}))]
        (if-let [bad (:conflicts resolved)]
          (r/err :schema-require-conflict
                 {:step :verify-schema-require :file target-file :conflicts bad})
          (r/ok {:verified (count schemas) :schemas (:schemas resolved)}))))))

(defn- step-create-target!
  "Create the target ns file with a seeded ns stub. Idempotent when the
   target already exists — returns ok without touching disk."
  [{:keys [target-file target-exists? target-ns requires-needed]}]
  (if target-exists?
    (r/ok {:created? false :file target-file})
    (let [wrote? (r/rescue false
                   (io/make-parents target-file)
                   (fg/atomic-write! target-file (ns-stub target-ns requires-needed))
                   true)]
      (if wrote?
        (r/ok {:created? true :file target-file})
        (r/err :create-file-failed
               {:step :create-file :file target-file})))))

(defn- run-steps
  "Execute a seq of ROP step thunks sequentially. Short-circuits on the
   first :err and returns it unchanged; on full success returns
   {:ok [step-result ...]}."
  [steps]
  (loop [remaining steps
         acc       []]
    (if (empty? remaining)
      (r/ok acc)
      (let [res ((first remaining))]
        (if (r/err? res)
          res
          (recur (rest remaining) (conj acc (:ok res))))))))

(defn- source-external-requires
  "Libspecs {:ns :as} the moved forms USE via an alias, resolved from each form's
   SOURCE FILE ns :require. compute-cut-edges derives requires only from KG
   :depends-on edges (indexed carto forms), so external libs (clojure.string
   etc.) never appear there and the moved code loses its requires — the target
   ns then won't compile. Scan the moved verbatim :source for `alias/sym` tokens
   and copy the owning aliased libspec. Bias to include (extra require is a
   benign lint warning; a missing one is a compile break)."
  [forms]
  (let [reqs-by-file (reduce (fn [m {:keys [file]}]
                               (if (and file (not (contains? m file)))
                                 (assoc m file (as/ns-requires (r/rescue "" (slurp file))))
                                 m))
                             {} forms)
        used-alias?  (fn [as]
                       (some (fn [{:keys [source]}]
                               (and source
                                    (re-find (re-pattern
                                              (str "\\b" (java.util.regex.Pattern/quote as) "/"))
                                             source)))
                             forms))]
    (->> forms
         (mapcat (fn [{:keys [file]}] (get reqs-by-file file)))
         (filter (fn [{:keys [as]}] (and as (used-alias? as))))
         (map (fn [{:keys [ns as]}] {:ns ns :as as}))
         distinct
         vec)))

(defn- moved-names-by-file
  "Short names of the moved forms grouped by the file they leave:
   {source-file #{name ...}}."
  [forms]
  (reduce (fn [m {:keys [file name]}]
            (cond-> m
              (and file name) (update file (fnil conj #{}) name)))
          {} forms))

(defn- refer-safe-names
  "Subset of `names` that can be :refer'd into `src-file` without shadowing:
   drops every name the file already :refers from another ns, every name it
   still defines at top level, and every name it still `declare`s. Reads
   `src-file` once; an unreadable file yields [] (no :refer). Returns a sorted
   vector — deterministic for golden tests."
  [src-file names]
  (if-let [text (r/rescue nil (slurp src-file))]
    (let [taken (-> (into #{} (mapcat :refer) (as/ns-requires text))
                    (into (as/defined-names text))
                    (into (as/declared-names text)))]
      (into [] (sort (remove taken (distinct names)))))
    []))

(defn- pipeline-steps
  "Build the ordered list of step thunks. Each thunk is nullary for
   uniform `run-steps` consumption. A moved form carries its attached
   function-schema form(s) and their require(s) into the target; a
   pre-flight verify fails loud on an unsatisfiable schema require.
   Each source file's target require carries the short names that left
   that file as :refer, minus any name that would shadow there."
  [{:keys [forms target-file target-exists? requires-needed
           re-exports source-files target-ns foreign-satellites]}]
  (let [all-schemas      (mapcat :schemas forms)
        resolved-schemas (atom [])
        subjects-by-file (reduce (fn [m {:keys [file name schemas]}]
                                   (cond-> m
                                     (seq schemas) (update file (fnil conj #{}) name)))
                                 {} forms)
        moved-by-file    (moved-names-by-file forms)
        re-exported      (reduce (fn [m {:keys [source-file name]}]
                                   (cond-> m
                                     (and source-file name)
                                     (update source-file (fnil conj #{}) name)))
                                 {} re-exports)]
    (concat
     ;; 0. Pre-flight: refuse a move whose carried schema require would leave
     ;;    the target uncompilable (alias/refer mismatch or collision).
     [(fn [] (let [answer (step-verify-schema-requires!
                           {:target-file target-file
                            :target-exists? target-exists?
                            :requires-needed requires-needed
                            :schemas all-schemas})]
               (when (r/ok? answer)
                 (reset! resolved-schemas (get-in answer [:ok :schemas])))
               answer))]
     ;; 1. Create target file if missing, seeded with outbound requires.
     [(fn [] (step-create-target!
              {:target-file     target-file
               :target-exists?  target-exists?
               :target-ns       target-ns
               :requires-needed requires-needed}))]
     ;; 2. Make sure every outbound require lives in the target ns, even
     ;;    when the file already existed with a partial :require.
     (for [ns-req requires-needed]
       (fn [] (step-ensure-require!
               {:file target-file :ns ns-req :step :add-require-target})))
     ;; 2b. Carry each attached schema's require (alias-preserving).
     [(fn [] (run-steps
               (for [{req :require} @resolved-schemas]
                 (fn [] (step-ensure-require!
                          (assoc req :file target-file :step :add-require-schema))))))]
     ;; 2c. Carry external-lib requires the moved forms use via an alias
     ;;     (compute-cut-edges / KG :depends-on misses non-indexed libs).
     (for [req (source-external-requires forms)]
       (fn [] (step-ensure-require!
               (assoc req :file target-file :step :add-require-external))))
     ;; 3. Insert each form's verbatim source into the target file.
     (for [{:keys [name source]} forms]
       (fn [] (step-insert-form!
               {:file target-file :new-body source
                :step :insert-form :name name})))
     ;; 3b. Insert each attached function-schema form into the target file.
     [(fn [] (run-steps
               (for [{schema :schema} @resolved-schemas]
                 (fn [] (step-insert-form!
                          {:file target-file :new-body (:text schema)
                           :step :insert-schema :name (:subject schema)})))))]
     ;; 4. Delete each form from its original source file.
     (for [{:keys [file name]} forms]
       (fn [] (step-delete-form! {:file file :name name})))
     ;; 4b. Strip each form's attached schema from its source file.
     (concat
      (for [[file subjects] subjects-by-file]
        (fn [] (step-strip-schemas! {:file file :subjects subjects})))
      ;; 4c. Repoint every satellite that lives OUTSIDE its subject's file at
      ;;     the subject's new namespace. Same-file satellites already moved
      ;;     with their subject in step 3b; a sibling's contract stays in the
      ;;     sibling and is retargeted, so a cross-file contract is never split
      ;;     between the two treatments. Runs AFTER the strip so a file that is
      ;;     both a source and a satellite holder is not handled twice.
      (for [[sfile sats] (group-by :file foreign-satellites)]
        (fn [] (step-repoint-satellites!
                {:file sfile :satellites sats :target-ns target-ns})))
      ;; 4d. …and require the target ns there, so the fully-qualified subject a
      ;;     repointed satellite now names actually resolves.
      (for [sfile (distinct (map :file foreign-satellites))]
        (fn [] (step-ensure-require!
                {:file sfile :ns target-ns :step :add-require-satellite}))))
     ;; 5. Add :require [target-ns :refer [moved-names]] to every source file
     ;;    so survivors that still call a moved form by its BARE short name
     ;;    keep resolving. Names computed inside the thunk: steps 4/4b have
     ;;    already run, so the file on disk holds exactly the survivors.
     ;;    A name step 6 is about to re-export as a local def is dropped from
     ;;    the :refer (a def over a referred var will not compile); the
     ;;    require itself is never dropped.
     (for [src-file source-files
           :when (not= src-file target-file)]
       (fn [] (let [shadowed (get re-exported src-file #{})
                    moved    (remove shadowed (get moved-by-file src-file))
                    safe     (refer-safe-names src-file moved)]
                (step-ensure-require!
                 (cond-> {:file src-file :ns target-ns :step :add-require-source}
                   (seq safe) (assoc :refer safe))))))
     ;; 6. Emit backward-compat re-exports for inbound callers (band-aid
     ;;    until update-callers-requires rewrites call sites).
     (for [{:keys [source-file name]} re-exports]
       (fn [] (step-insert-form!
               {:file source-file
                :new-body (re-export-stub name target-ns)
                :step :re-export :name name}))))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn move-forms
  "Atomically transfer a set of top-level forms into a target namespace.

   Params: {:qns       [qualified-name ...]   ;; required, non-empty
            :target-ns str                    ;; required, dest ns
            :scope     str                    ;; project-id, default hive-mcp
            :preview?  bool}                  ;; optional dry-run

   Returns:
     {:ok {:files-changed        [path ...]
           :forms-moved          N
           :re-exports-generated N
           :target-file          str
           :requires-needed      [ns ...]}}

     {:err {:reason :rollback|:empty-qns|:missing-target-ns|
                    :form-not-found|:cut-edges-failed|:exception
            :step   :read-form|:compute-cut-edges|:create-file|
                    :insert-form|:delete-form|:add-require-target|
                    :add-require-source|:re-export
            :detail any
            :rollback-ok? bool}}

   Preview mode (`:preview? true`) skips every disk write and returns
   {:ok {:preview? true :plan {...}}} — useful for diff review before
   committing to the full transaction."
  [{:keys [qns target-ns scope preview?]}]
  (cond
    (empty? qns)
    (r/err :empty-qns {:step :validate})

    (str/blank? target-ns)
    (r/err :missing-target-ns {:step :validate})

    :else
    (let [project-id  (carto-config/resolve-scope-or-pwd scope)
          project-dir (carto-config/scope->project-dir project-id)
          qns-vec     (vec (distinct qns))
          forms       (mapv #(read-form-verbatim % project-dir) qns-vec)
          missing     (into []
                            (keep-indexed (fn [i f]
                                            (when-not f (nth qns-vec i))))
                            forms)]
      (cond
        (seq missing)
        (r/err :form-not-found
               {:step :read-form :qns missing})

        :else
        (let [cut-res (cq/compute-cut-edges {:qns qns-vec :scope project-id})]
          (if-not (contains? cut-res :ok)
            (r/err :cut-edges-failed
                   {:step :compute-cut-edges :detail cut-res})
            (let [cut             (:ok cut-res)
                  requires-needed (vec (sort (:requires-needed cut)))
                  inbound         (:inbound cut)
                  target-file     (ns->target-file target-ns project-dir)
                  target-exists?  (file-exists? target-file)
                  source-files    (vec (distinct (map :file forms)))
                  re-exports      (plan-re-exports inbound forms target-ns)
                  foreign-satellites
                  (into []
                        (mapcat (fn [{:keys [qn file]}]
                                  (sites/foreign-sites {:qn qn :scope project-id :file file})))
                        forms)
                  touched         (cond-> (set source-files)
                                    true (conj target-file)
                                    ;; Every file holding a contract for a moved
                                    ;; form is rewritten by steps 4c/4d, so it
                                    ;; must be under the snapshot or a rollback
                                    ;; would leave it repointed at a move that
                                    ;; was undone.
                                    true (into (map :file foreign-satellites)))
                  tx-bundle       (tx/bundle
                                   {:qns qns-vec
                                    :target-ns target-ns
                                    :scope project-id}
                                   {:forms forms
                                    :target-file target-file
                                    :target-exists? target-exists?
                                    :requires-needed requires-needed
                                    :re-exports re-exports
                                    :source-files source-files
                                    :inbound inbound})]
              (if preview?
                (r/ok {:preview?              true
                       :plan                  {:forms-moved        (count forms)
                                               :re-exports-planned (count re-exports)
                                               :requires-needed    requires-needed
                                               :target-file        target-file
                                               :target-exists?     target-exists?
                                               :source-files       source-files}
                       :kg-plan-summary       (get-in tx-bundle [:summaries :kg-plan-summary])
                       :patch-summary         (get-in tx-bundle [:summaries :patch-summary])
                       :io-effects-summary    (get-in tx-bundle [:summaries :io-effects-summary])})
                ;; Every touched file stays locked from snapshot to commit or
                ;; rollback, and every write in between is atomic and journaled
                ;; (see `restore-files!`).
                (let [journal (fg/new-journal)]
                 (try
                  (fg/with-file-locks touched
                   (fg/with-guarded-writes journal
                (let [snapshot (snapshot-files touched)
                      pipe-ctx {:forms           forms
                                :target-file     target-file
                                :target-exists?  target-exists?
                                :requires-needed requires-needed
                                :re-exports      re-exports
                                :source-files    source-files
                                :target-ns       target-ns
                                :foreign-satellites foreign-satellites}
                      steps    (pipeline-steps pipe-ctx)
                      result   (run-steps steps)]
                  (if (r/ok? result)
                    (r/ok {:files-changed        (vec touched)
                           :forms-moved          (count forms)
                           :re-exports-generated (count re-exports)
                           :target-file          target-file
                           :target-created?      (not target-exists?)
                           :requires-needed      requires-needed
                           :kg-plan-summary      (get-in tx-bundle [:summaries :kg-plan-summary])
                           :patch-summary        (get-in tx-bundle [:summaries :patch-summary])
                           :io-effects-summary   (get-in tx-bundle [:summaries :io-effects-summary])})
                    ;; Failure: restore from snapshot, annotate with
                    ;; :rollback-ok? so callers know whether the on-disk
                    ;; state is back to pre-transaction content.
                    (let [rollback-ok? (restore-files! snapshot journal)
                          step         (get result :step)
                          inner-err    (dissoc result :error)]
                      (log/warn "move-forms rolling back:"
                                (:error result) step
                                (select-keys inner-err [:file :name :ns]))
                      (r/err :rollback
                             {:step         step
                              :reason       (:error result)
                              :detail       inner-err
                              :rollback-ok? rollback-ok?}))))))
                  (catch clojure.lang.ExceptionInfo e
                    (if (fg/conflict-error? e)
                      (r/err :file-locked {:detail (ex-message e)
                                           :file   (:file (ex-data e))})
                      (throw e)))))))))))))