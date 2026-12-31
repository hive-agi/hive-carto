;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.foreign-ops
  "The BOUNDARY of the foreign-tier edit path: read the file, land the plan,
   re-index the scope, project the answer onto the wire.

   Every handler answers nil when the target is not foreign, and nil is the
   fall-through signal — `form-ops` tries this route first and keeps its
   Clojure behaviour when the answer is nil. A classpath with no tier library
   pays one failed var lookup per call and nothing else.

   The effects go through `IWorkspace`, so a test drives this namespace with a
   double instead of a temp directory, and `*workspace*` is read at CALL time
   rather than captured at wiring time.

   Rationale: an earlier design decision, 20260901162419-4b72a136."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.foreign-form :as foreign]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common :refer [text-result error-result]]
            [hive-carto.cartography.handlers.polyglot :as polyglot]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.schema :as ls]
            [hive-carto.cartography.lang.tier :as lang-tier]
            [hive-carto.cartography.lang.bare-name :as bare-name]
            [hive-carto.cartography.lang.backend :as backend]
            [hive-carto.carto-editing.edit-progress :as progress]
            [hive-carto.cartography.lang.file-route :as route]
            [hive-carto.resolve :as hcr]
            [hive-carto.cartography.file-scope :as file-scope]))

;; =============================================================================
;; The workspace plug
;; =============================================================================

(defn polyglot-reindex!
  "Re-index a scope's foreign sources.

   Synchronous: an asynchronous scan would let the next query answer from the
   index this write just invalidated.

   With `files`, only those files' rows are WRITTEN. The tier still reads its
   whole module, because a compiler front end cannot type-check one file
   alone, but the embed, the hash and the reap are restricted to the files
   named. This is what makes a one-line edit cost one file's embedding rather
   than the scope's (an earlier bug report, item 4). The rows of a
   sibling file whose edges the edit changed stay as they were until the
   next scope-wide `auto`: a stated limit of the single-file policy."
  ([scope] (polyglot-reindex! scope nil))
  ([scope files]
   (polyglot/polyglot-leg! (cond-> {:scope scope :polyglot-mode :force}
                             (seq files) (assoc :only-files (set files))))))

(defn reindex-answer
  "The wire projection of what a polyglot leg answered for a re-index.

   `:reindexed?` is true only when the leg says it indexed AND its report did
   not fail; a leg that answered nothing usable is a reindex that did not
   happen, never a silent success. `:polyglot` carries the report's own
   status, counts and per-provider verdicts, so a caller can see WHICH
   provider indexed the file."
  [leg]
  (let [rep    (when (map? leg) (:report leg))
        status (when (map? rep) (:status rep))
        ok?    (and (map? leg)
                    (true? (:indexed? leg))
                    (or (nil? status) (= :ok (keyword status))))]
    (cond-> {:reindexed? ok?
             :polyglot   (merge (when (map? leg) (select-keys leg [:strategy :stale :deleted]))
                                (when (map? rep)
                                  (select-keys rep [:status :files :entries :warnings
                                                    :provider-status :reason :error])))}
      (not ok?) (assoc :reindex-error
                       (cond
                         (not (map? leg))           "the polyglot leg answered no report"
                         (not (true? (:indexed? leg))) "the polyglot leg did not index"
                         :else (str "the polyglot leg reported " (pr-str status)))))))

(defn write-failure
  "Pure: the Failure a refused or failed foreign write answers, from the
   thrown error's `message` and ex-data `data`. A write conflict (the file no
   longer holds the bytes the edit was planned from) is :changed-after-read,
   a lock timeout :locked, anything else :unwritable. Every answer says
   nothing was written, so a caller never mistakes a refusal for a partial
   write."
  [file {:keys [message data]}]
  (case (:error data)
    :carto/write-conflict
    {:error  (str "cannot write " file ": file changed after read; nothing written."
                  " Re-read it and plan the edit again.")
     :reason :changed-after-read}
    :carto/file-locked
    {:error (str message " Nothing written.") :reason :locked}
    {:error (str "cannot write " file ": " message "; nothing written")
     :reason :unwritable}))

(defrecord FileWorkspace [reindex-fn]
  ports/IWorkspace
  (read-source [_ file]
    (try (slurp file)
         (catch Throwable e {:error (str "cannot read " file ": " (ex-message e))
                             :reason :unreadable})))
  (write-source! [this file content]
    (ports/write-source! this file content nil))
  (write-source! [_ file content expected-hash]
    ;; Under the file's carto lock, replaced atomically, so a concurrent carto
    ;; edit of the same file waits instead of interleaving. With
    ;; `expected-hash` the write is refused unless the file still holds the
    ;; bytes the edit was planned from.
    (try (fg/guarded-write! file content expected-hash) {:ok true}
         (catch Throwable e
           (write-failure file {:message (ex-message e) :data (ex-data e)}))))
  (reindex! [_ scope]
    (try (reindex-answer (reindex-fn scope))
         (catch Throwable e {:reindexed? false :reindex-error (ex-message e)}))))

(def ^:dynamic *workspace*
  "The workspace edits land in. Holds the reindex VAR, not its value, so a
   redefinition is seen by the next call rather than frozen at load."
  (->FileWorkspace #'polyglot-reindex!))

;; =============================================================================
;; Collect
;; =============================================================================

(def ^:dynamic *locate*
  "The Collect seam: (qn scope) -> ForeignTarget | nil.

   Holds the VAR, so it resolves through it at call time rather than freezing
   the value at load, and a test drives these handlers without an index."
  #'foreign/locate)

(def ^:dynamic *tier-for*
  "The file seam: (file) -> tier | nil, the tier that owns a path.

   Holds the VAR for the same reason `*locate*` does. It is what lets a
   request addressed by `:file` + `:target-line`, with no qn at all, reach
   the tier instead of the Clojure reader."
  #'lang-tier/tier-for-path)

(defn- foreign-tier
  "The tier that owns `file`, or nil when no tier claims it."
  [file]
  (when (and (string? file) (not (str/blank? file)))
    (try (*tier-for* file) (catch Throwable _ nil))))

(defn- line-param
  "`:target-line` as a positive integer, or nil. The wire may carry it as a
   numeric string."
  [v]
  (let [n (cond (integer? v) v
                (and (string? v) (re-matches #"\d+" v)) (parse-long v))]
    (when (and n (pos? n)) n)))

(defn- by-name
  "A positional target for a BARE declaration name inside a foreign `file`:
   `name`, or `Container::name` / `Container.name` for a member. nil when no
   tier owns the file or the tier cannot parse; a Failure when the name
   matches no declaration, several (each candidate is named, with its line),
   or one the tier gave no position for."
  [qn file scope]
  (when-let [t (foreign-tier file)]
    (when (satisfies? ports/ILangParse t)
      (let [path   (.getAbsolutePath (java.io.File. ^String file))
            source (ports/read-source *workspace* path)
            parsed (if (ls/failure? source) source (ports/parse-source t source))]
        (if (ls/failure? parsed)
          parsed
          (let [hit (bare-name/resolve-bare-name (vec (:decls parsed)) qn path)]
            (if (:error hit)
              hit
              {:scope       (config/resolve-scope-or-pwd scope)
               :qn          nil
               :file        path
               :line        (:line hit)
               :tier        t
               :positional? true})))))))

(defn- target
  "The ForeignTarget a request addresses, plus the scope it was resolved in;
   nil when the request addresses nothing foreign, or a Failure when a bare
   name cannot be resolved to exactly one declaration.

   Three addresses. A qn resolves through the index. A qn the index does not
   know, with a `:file` a tier owns, is resolved by the tier's own parse of
   that file (`by-name`) into a positional target: a bare name as given, a
   qualified one by its declaration name (`declared-name`). Without the
   latter, a qualified qn the index missed fell through to the Clojure
   reader, which read a Rust `//!` line as an invalid symbol. With no qn, a `:file` a tier owns plus a
   `:target-line` is a POSITIONAL target (`:positional? true`, `:qn` nil):
   the line is not yet proven to start a declaration, and `edit` refuses
   before planning unless the tier proves it. Without this a positional
   write on a .go file fell through to the Clojure reader, which read `func`
   as the whole form and answered ok on corrupt Go.

   A request that names a `:file` and no `:scope` is scoped by that file:
   inside a linked worktree that is the worktree's own scope id, so the qn
   resolves through the worktree's rows FIRST and its parent's after. A
   located file that lives in the parent checkout is then rebased onto the
   worktree's copy (`config/rebase-into-worktree`), which is the file the
   caller asked about. Measured before this: `read-form :file <worktree>/...`
   answered the MAIN checkout's path, and a write addressed by that qn would
   have edited the wrong tree (an earlier bug report, item 3)."
  [{:keys [qn function scope file target-line]}]
  (let [qn    (or qn function)
        scope (if (and (str/blank? scope) (string? file) (not (str/blank? file)))
                (file-scope/owning-scope file)
                scope)]
    (if (and (string? qn) (not (str/blank? qn)))
      (let [pid (config/resolve-scope-or-pwd scope)]
        (if-let [t (*locate* qn pid)]
          (merge {:scope pid}
                 (update t :file #(config/rebase-into-worktree pid %)))
          (when (and (string? file) (not (str/blank? file)))
            (by-name (route/declared-name qn) file scope))))
      (when-let [line (line-param target-line)]
        (when-let [t (foreign-tier file)]
          {:scope       (config/resolve-scope-or-pwd scope)
           :qn          nil
           :file        (.getAbsolutePath (java.io.File. ^String file))
           :line        line
           :tier        t
           :positional? true})))))

(defn- file-mismatch
  "Refusal prose when the caller pinned a `:file` other than the one the index
   resolved. The Clojure write path keeps the same data-safety rule: a qn that
   is ambiguous across repos must never be written blind."
  [op qn indexed requested]
  (when (and (string? requested) (not (str/blank? requested))
             (not= (.getCanonicalPath (java.io.File. ^String requested))
                   (.getCanonicalPath (java.io.File. ^String indexed))))
    (str op " refused (data-safety): qn " qn " resolves in the carto index to "
         indexed " but :file was " requested
         ". Omit :file to accept the indexed target, or pass the matching path.")))

;; =============================================================================
;; Projection
;; =============================================================================

(defn- refusal
  "The wire answer for a Failure: its prose, plus the machine-readable
   `:reason` and `:starts-line` a caller can retry with."
  [op tier failure]
  (error-result
   (str op " (" (name (ports/language tier)) "): " (:error failure)
        (when (= :not-formatted (:reason failure))
          " — the tier refuses an edit whose output its own formatter would rewrite"))
   (select-keys failure [:reason :starts-line])))

(def default-write-check-languages
  "Languages whose landed single-form writes are compiled when config names
   none."
  #{:elm})

(def write-check-config-key
  "hive-mcp config key naming the languages compiled after a landed write."
  "services.carto.write-check-languages")

(defn- configured-write-check-languages
  "The configured language set, or nil when config names none."
  []
  (when-let [get-val (hcr/try-resolve 'hive-mcp.config.core/get-config-value)]
    (let [v (try (get-val write-check-config-key) (catch Throwable _ nil))]
      (when (or (sequential? v) (set? v)) (into #{} (map keyword) v)))))

(def ^:dynamic *write-check-languages*
  "() -> the set of languages compiled after a landed write. Holds a fn."
  (fn [] (or (configured-write-check-languages) default-write-check-languages)))

(def ^:dynamic *write-check-timeout-ms*
  "Bound on a write check, told to the tier."
  30000)

(def ^:dynamic *write-check-grace-ms*
  "How long past `*write-check-timeout-ms*` carto waits for the tier's answer
   before reporting the check as not measured."
  5000)

(defn- unmeasured
  [reason error]
  {:measured? false :reason reason :error error})

(defn write-check
  "The tier's compile of the one landed `file`, as the answer's `:check`, or
   nil when no check runs: `check?` false, a language not in
   `*write-check-languages*`, or a tier with no `ILangCheck`.

   The tier is called with opts `{:write-check? true :timeout-ms n}` and
   `root` the scope's project directory; a tier opted in here must honour
   `:write-check?` (compile `file` in its own project, bounded).

   A compile that ran answers `{:measured? true :ok bool :problems [...]}`
   plus what the tier's CheckAnswer reports. A compile that could not run or
   finish answers `{:measured? false :reason kw :error s}`. Never throws."
  [tier file scope check?]
  (when (and (not (false? check?))
             (satisfies? ports/ILangCheck tier)
             (contains? (set ((or *write-check-languages* (constantly #{})))) (ports/language tier)))
    (let [ms   *write-check-timeout-ms*
          wait (max 0 (+ ms *write-check-grace-ms*))
          fut  (future
                 (try (let [root (try (:project-dir (config/resolve-scan-scope scope))
                                      (catch Throwable _ nil))]
                        (ports/check-module tier root [file] {:write-check? true :timeout-ms ms}))
                      (catch Throwable e {:error (or (ex-message e) (str e)) :reason :check-threw})))
          out  (deref fut wait ::timeout)]
      (cond
        (= ::timeout out)
        (do (future-cancel fut)
            (unmeasured :timeout (str "the check did not answer within " wait " ms; not measured")))

        (ls/failure? out)
        (cond-> (unmeasured (or (some-> (:reason out) keyword) :check-failed) (str (:error out)))
          (:root out) (assoc :root (:root out)))

        (not (boolean? (:ok out)))
        (unmeasured :malformed-check-answer (pr-str out))

        :else
        (-> out
            (assoc :measured? true)
            (update :problems #(vec (or % []))))))))

(defn- landed
  "Write the plan and re-index. `source` is the text the plan was computed
   from: its hash rides on the write, so a file changed between the read and
   the write is refused and left untouched, as the Clojure tier does.

   Once the write lands, before the re-index starts, the call receipt
   (`edit-progress/*receipt*`, when bound) is set to a landed receipt, so a
   call whose deadline runs out during the re-index answers that the file is
   written and is not to be written again.

   After the write, `write-check` may add `:check`. Its verdict never changes
   `:ok` or `:verified?` and never rolls the write back."
  ([op tgt plan reindex? source] (landed op tgt plan reindex? source nil))
  ([op {:keys [qn file tier scope]} plan reindex? source check?]
   (let [base {:command        op
               :ok             true
               :qn             qn
               :file           file
               :language       (ports/language tier)
               :replaced-lines (:replaced-lines plan)
               :extent-source  (:extent-source plan)
               :rendered?      (:rendered? plan)
               :verified?      (:verified? plan)
               :mode           :foreign-tier}
         w    *workspace*
         out  (ports/write-source! w file (:new-content plan) (fg/content-hash source))]
     (if (ls/failure? out)
       (error-result (:error out) (select-keys out [:reason]))
       (do
         (some-> progress/*receipt*
                 (reset! {:command        op
                          :applied?       true
                          :landed?        true
                          :file           file
                          :scope          scope
                          :wrote          file
                          :index-outcome  {:reindex :pending
                                           :reason  "foreign-tier re-index still running"}
                          :note           (str "File contents are written. Do not re-write; "
                                               "confirm with code/carto read-file.")}))
         (let [check (write-check tier file scope check?)]
           (text-result (cond-> (merge base (if (false? reindex?)
                                              {:reindexed? false}
                                              (ports/reindex! w scope)))
                          check (assoc :check check)))))))))

;; =============================================================================
;; Handlers
;; =============================================================================

(defn- no-tier
  "Refusal for a `:file` whose extension neither a mounted tier nor the
   Clojure reader owns (`route/no-tier-message`); nil otherwise, so a Clojure
   file and a request with no `:file` still fall through."
  [op {:keys [file]}]
  (when-let [msg (route/no-tier-message op file (foreign-tier file))]
    (error-result msg {:reason :no-tier})))

(defn read-form
  "A foreign declaration's own source text, or nil when the qn is not foreign.

   Answers the DECLARATION and its extent; `:extent-source` names which
   authority resolved the end line. When the tier can PARSE, the same answer
   carries `:form-data` — the declaration as something to restructure, which
   is what the Clojure tier has always returned. A tier that cannot parse
   still answers text, and says so through `:parse-error` rather than by
   omitting a key the caller has to guess about.

   `:form-data` crosses this boundary as EDN TEXT, not as a map. The
   transport is JSON, and JSON has no namespaced keys: a node read back as
   `{\"kind\": \"go/func\"}` is no longer the `{:go/kind :go/func}` that
   `write-form` accepts. Handing back exactly the bytes the write path takes
   is the whole point of answering form data at all.

   A `:file` whose extension neither a tier nor the Clojure reader owns is
   refused (`no-tier`) rather than handed to the Clojure reader."
  [params]
  (if-let [{:keys [file line end-line tier qn] :as tgt} (target params)]
    (if (ls/failure? tgt)
      (refusal "read-form" (foreign-tier (:file params)) tgt)
      (let [source (ports/read-source *workspace* file)]
        (if (ls/failure? source)
          (error-result (:error source))
          (let [r (foreign/read-declaration tier source line end-line)]
            (if (ls/failure? r)
              (refusal "read-form" tier r)
              (text-result (cond-> {:command       "read-form"
                                    :qn            qn
                                    :file          file
                                    :line          (:start-line r)
                                    :end-line      (:end-line r)
                                    :col           1
                                    :content       (:text r)
                                    :language      (ports/language tier)
                                    :extent-source (:extent-source r)
                                    :mode          :foreign-tier}
                             (:form-data r) (assoc :form-data (pr-str (:form-data r)))
                             (:parse-error r) (assoc :parse-error (:parse-error r)))))))))
    (no-tier "read-form" params)))

(defn- unaddressed
  "Refusal for a request that names a `:file` a tier owns but addresses no
   declaration in it (no qn, no usable `:target-line`); nil otherwise.

   nil would fall through to the Clojure reader, which reads Go, Rust or Zig
   as s-expressions and answers ok on corrupt output. A foreign file is never
   handed to it."
  [op {:keys [file]}]
  (when-let [t (foreign-tier file)]
    (error-result (str op " (" (name (ports/language t)) "): " file
                       " is owned by the " (name (ports/language t))
                       " tier; address the declaration by :qn (the indexed qn, or"
                       " its bare name with :file, e.g. `key` or `Type::key`), or by"
                       " :file plus the :target-line it starts on"))))

(defn- edit
  "Shared body of write-form, insert-form and delete-form: the one place a
   foreign edit is planned and landed. A delete carries no `:new-body`.

   A positional target is proven first: the tier must parse a declaration
   starting at that line, or nothing is planned. `:insert-before` has no tier
   operation of its own and is planned by `foreign/plan-insert-before`.

   The backend's declared capabilities are checked before the file is read:
   a backend that does not declare `:write?` refuses every edit verb here
   through `backend/tier-refusal`, the one capability check, naming the
   backend and the missing capability.

   `:check? false` (or \"false\") skips the post-write compile."
  [op tier-op params]
  (if-let [{:keys [file line end-line tier qn positional?] :as tgt} (target params)]
    (if (ls/failure? tgt)
      (refusal op (foreign-tier (:file params)) tgt)
      (let [{:keys [new-body preview? reindex?]} params
            check?   (not (contains? #{false "false"} (:check? params)))
            denied   (backend/tier-refusal (keyword op) tier)
            mismatch (when-not positional? (file-mismatch op qn file (:file params)))]
        (cond
          denied
          (error-result (:error denied) (select-keys denied [:reason :backend :capability]))

          mismatch
          (error-result mismatch)

          (and (not= :delete tier-op)
               (or (not (string? new-body)) (str/blank? new-body)))
          (error-result (str "Provide 'new-body' — the " (name (ports/language tier))
                             " source, or this tier's form-data to render"))

          :else
          (let [source (ports/read-source *workspace* file)]
            (if (ls/failure? source)
              (error-result (:error source))
              (let [start (when positional? (foreign/declaration-start tier source line))
                    plan  (cond
                            (ls/failure? start)       start
                            (= :insert-before tier-op)
                            (foreign/plan-insert-before tier source line end-line new-body
                                                        {:path file})
                            :else
                            (foreign/plan tier tier-op source line end-line new-body
                                          {:path file}))]
                (cond
                  (ls/failure? plan) (refusal op tier plan)

                  preview?
                  (text-result (cond-> {:command        op
                                        :ok             true
                                        :preview?       true
                                        :qn             qn
                                        :file           file
                                        :language       (ports/language tier)
                                        :replaced-lines (:replaced-lines plan)
                                        :extent-source  (:extent-source plan)
                                        :rendered?      (:rendered? plan)
                                        :verified?      (:verified? plan)
                                        :new-content    (:new-content plan)
                                        :mode           :foreign-tier}
                                 (:deleted-text plan) (assoc :deleted-text (:deleted-text plan))))

                  :else (landed op tgt plan reindex? source check?))))))))
    (unaddressed op params)))

(defn write-form
  "Replace a foreign declaration, or nil when the qn is not foreign.

   `:new-body` is either source text or the tier's own form data, which is
   RENDERED — that is how a declaration is generated rather than typed. The
   answer's `:rendered?` says which happened. A `:file` whose extension no
   tier and not the Clojure reader owns is refused (`no-tier`)."
  [params]
  (or (edit "write-form" :replace params) (no-tier "write-form" params)))

(defn insert-form
  "Insert a new declaration after the foreign one `:after` (or `:qn`) names,
   or before the one `:before` names; nil when that anchor is not foreign.

   Naming both `:before` and `:after` is refused: the two anchors can
   disagree, and picking one silently would put the declaration somewhere it
   was not asked to go. A request with no anchor on a file a tier owns is
   refused rather than handed to the Clojure reader."
  [params]
  (let [before (let [b (:before params)] (when (and (string? b) (not (str/blank? b))) b))
        after  (or (:after params) (:qn params) (:function params))
        after  (when (and (string? after) (not (str/blank? after))) after)]
    (cond
      (and before after)
      (when (or (target (assoc params :qn before)) (target (assoc params :qn after)))
        (error-result (str "insert-form: name :before OR :after on the foreign tier, "
                           "not both — the anchors can disagree.")))

      before (edit "insert-form" :insert-before (assoc params :qn before))
      after  (edit "insert-form" :insert-after (assoc params :qn after))
      :else  (unaddressed "insert-form" params))))

(defn delete-form
  "Delete a foreign declaration, or nil when the qn is not foreign.

   The tier removes the declaration at its extent, doc comment included, and
   its formatter gates the result like every other foreign edit. Nothing
   here asks whether callers remain: a single delete is a single splice, and
   the module-level check belongs to `refactor-tx`."
  [params]
  (edit "delete-form" :delete params))

(def ^:private header-op->import-ops
  "ns-edit / ensure-require ops a tier's `:imports` entry can carry, as
   (params -> ImportOps). Any other op on a foreign file is refused."
  {:ensure-require (fn [{:keys [ns]}] {:add [ns]})
   :add-require    (fn [{:keys [ns]}] {:add [ns]})
   :remove-require (fn [{:keys [ns]}] {:remove [ns]})})

(defn header-edit
  "ensure-require / ns-edit on a file a language tier claims, or nil when no
   tier claims it (the Clojure path keeps it).

   Routes to the tier's `:imports` entry: `:ns` is the tier's own ImportPath.
   A tier without that entry, an op it cannot express, or Clojure-only params
   (:as, :refer, :new-ns, :class, :symbol) are refused by name. Writes only
   when `preview?` is false and the content changed, guarded by the hash of
   the bytes the edit was planned from."
  [command op {:keys [file ns preview?] :as params}]
  (when-let [tier (foreign-tier file)]
    (let [lang      (name (ports/language tier))
          ->ops     (get header-op->import-ops op)
          clj-only  (filterv #(let [v (get params %)] (and (some? v) (not (and (string? v) (str/blank? v)))
                                                          (not (and (sequential? v) (empty? v)))))
                             [:as :refer :new-ns :new-as :symbol :class])
          refuse    (fn [reason msg]
                      (error-result (str command " (" lang "): " msg "; nothing was read or written")
                                    {:reason reason}))]
      (cond
        (not (satisfies? ports/ILangImports tier))
        (refuse :no-imports-entry (str "the " lang " tier declares no :imports entry"))

        (nil? ->ops)
        (refuse :op-not-supported-by-tier
                (str "op " (pr-str op) " has no " lang " equivalent; supported: add-require, remove-require, ensure-require"))

        (seq clj-only)
        (refuse :clojure-only-params
                (str (pr-str clj-only) " are Clojure ns-form params; spell the " lang
                     " import whole in :ns (e.g. \"Dict as D exposing (Dict)\")"))

        (or (not (string? ns)) (str/blank? ns))
        (refuse :missing-ns "provide :ns, the import in the tier's own spelling")

        :else
        (let [path   (.getAbsolutePath (java.io.File. ^String file))
              source (ports/read-source *workspace* path)]
          (if (ls/failure? source)
            (error-result (:error source) (select-keys source [:reason]))
            (let [out (ports/edit-imports tier source (->ops params))]
              (if (ls/failure? out)
                (error-result (str command " (" lang "): " (:error out)
                                   (when (:reason out) (str " — " (:reason out))))
                              {:reason (:error out)})
                (let [new-content (:ok out)
                      changed?    (not= source new-content)
                      base        {:command command :ok true :file path :language (ports/language tier)
                                   :op op :ns ns :changed? changed? :mode :foreign-tier}]
                  (cond
                    preview?       (text-result (assoc base :preview? true :new-content new-content))
                    (not changed?) (text-result (assoc base :preview? false))
                    :else
                    (let [w (ports/write-source! *workspace* path new-content (fg/content-hash source))]
                      (if (ls/failure? w)
                        (error-result (:error w) (select-keys w [:reason]))
                        (text-result (assoc base :preview? false :written? true))))))))))))))
