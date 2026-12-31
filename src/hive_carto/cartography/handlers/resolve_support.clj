(ns hive-carto.cartography.handlers.resolve-support
  "Scope-independent on-disk resolution support for the form-op handlers.

   Contract:
     fallback-resolve-any : qn -> {:file :line :col :form-text} | nil
       Resolves a qn to a source location WITHOUT a caller-supplied scope,
       returning a hit only when exactly one file matches (data-safe for the
       write path); nil on no match or cross-repo ambiguity.
     miss-explanation     : (qn scope) | (qn scope diag) -> string
       Actionable qn-resolution-miss message; probes on disk so the caller
       learns whether the form exists in source (snippet-index hole -> pass
       :file / rescan) or is genuinely absent (typo / unscanned)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape.fs.ops :as file-ops]
            [hive-shape.core :as shape]))

(def ^:dynamic *hive-root*
  "Workspace directory whose children are the sibling repos searched on a miss.
   nil (the default) reads HIVE_ROOT, then <user.home>/PP/hive, per call."
  nil)

(defn- hive-root []
  (or *hive-root*
      (System/getenv "HIVE_ROOT")
      (str (System/getProperty "user.home") "/PP/hive")))

(defn- resolve-in-scope
  "`file-ops/fallback-resolve` against <hive-root>/<scope>: the qn's ns resolved
   to a file under that repo, then the named form located in it.
   {:file :line :col :form-text} or nil."
  [qn scope]
  (when-let [[ns-part fn-name] (file-ops/parse-qn qn)]
    (when-let [file (file-ops/resolve-ns-to-file ns-part (str (hive-root) "/" scope))]
      (let [form (shape/extract-form {:file file :name fn-name})]
        (when (and form (not (:error form)))
          {:file      file
           :line      (:start-line form)
           :col       1
           :form-text (:form-str form)})))))

(defn- sibling-scopes []
  (->> (some-> ^java.io.File (io/file (hive-root)) .listFiles seq)
       (filter #(.isDirectory ^java.io.File %))
       (map #(.getName ^java.io.File %))))

(defn ns-prefix-scope
  "Hive convention: a repo's dir name equals the first segment of every ns it
   owns (hive-carto.* -> repo `hive-carto`). Returns that segment or nil."
  [qn]
  (some-> qn (str/split #"/") first (str/split #"\.") first not-empty))

(defn fallback-resolve-any
  "Resolve `qn` to {:file :line :col :form-text} on disk WITHOUT a caller scope.
   Tries the ns-prefix-derived repo first (O(1) common case), then every sibling
   repo under the hive root (`*hive-root*`). Returns a hit only when exactly ONE
   distinct file matches; nil on no-match or cross-repo ambiguity."
  [qn]
  (or (when-let [s (ns-prefix-scope qn)]
        (resolve-in-scope qn s))
      (let [hits    (->> (sibling-scopes)
                         (keep (fn [s] (resolve-in-scope qn s)))
                         distinct)
            by-file (distinct (map :file hits))]
        (when (= 1 (count by-file)) (first hits)))))

(defn ns-file-any
  "Resolve the namespace name `ns-name` to its source file WITHOUT a caller
   scope. Same search order and ambiguity rule as `fallback-resolve-any`: the
   ns-prefix-derived repo first, then every sibling repo under the hive root,
   answering only when exactly ONE distinct file matches. Nil otherwise."
  [ns-name]
  (let [in-scope (fn [s]
                   (file-ops/resolve-ns-to-file ns-name (str (hive-root) "/" s)))]
    (or (when-let [s (ns-prefix-scope ns-name)]
          (in-scope s))
        (let [files (->> (sibling-scopes) (keep in-scope) distinct)]
          (when (= 1 (count files)) (first files))))))

(def resolution-mode-help
  (str "Resolution modes: indexed = qn resolved from the Carto snippet index; "
       "single-file = explicit :file parses only that file; fallback = direct "
       "namespace-to-source lookup used when the index misses."))

(defn miss-explanation
  "Actionable qn-resolution-miss message for the form-op handlers.

   Pass `diag` — the resolver's typed `{:resolved/miss :resolved/data}` — whenever
   the caller has it. Without it every miss reads as 'not indexed, probably a
   typo', which is false for a form that IS indexed and merely belongs to a tier
   this verb cannot parse."
  ([qn scope] (miss-explanation qn scope nil))
  ([qn scope diag]
   (let [miss      (:resolved/miss diag)
         data      (:resolved/data diag)
         hint      (:hint data)
         miss-tag  (some-> miss name)
         reason    (when (or miss-tag hint)
                     (str " [" (str/join ", " (remove nil? [miss-tag hint])) "]"))
         rescan-sc (or scope (ns-prefix-scope qn))]
     (cond
       ;; The row's indexed line lands on a different form in the file this
       ;; checkout holds: the row describes other bytes. Refused, never
       ;; guessed, so a write cannot replace whatever form sits there now.
       (= :resolved/index-stale miss)
       (str "qn '" qn "' refused (data-safety)"
            (when scope (str " under scope " scope))
            ": " hint)

       ;; Probing on disk would find main's copy and offer it as the answer.
       (= :resolved/worktree-shadowed miss)
       (str "qn '" qn "' is not indexed in scope " scope
            ": the worktree changed its file, so the parent's index row does not"
            " describe the worktree's copy. Whether that copy holds the form was"
            " not checked: scan the worktree, or pass :file."
            (when-let [pf (:parent-file data)]
              (str " The parent checkout still holds it in " pf
                   "; read it there with :file \"" pf "\" or the parent scope.")))

       ;; A tier is mounted that CAN edit this file, so the foreign write path
       ;; exists and this call simply did not take it. Saying "tier limit"
       ;; here denies a capability the host actually has.
       (and (= :resolved/foreign-dialect miss) (:tier-writable? data))
       (str "qn '" qn "' IS in the carto index"
            (when scope (str " (scope " scope ")"))
            " and its source is on disk at " (:file data)
            (when (:lang data) (str " (" (:lang data) ")"))
            ". A " (or (:lang data)
                       (some-> (:tier-language data) name)
                       "foreign")
            " language tier is MOUNTED and CAN edit this file: read-form,"
            " write-form, insert-form, delete-form, rewrite and refactor-tx all"
            " route to it. This call did not reach that route — the qn did not"
            " resolve as a foreign target in the scope this call used. Pass an"
            " explicit :scope (the project-id owning " (:file data) ") or"
            " :directory, and retry. This is NOT a tier limit.")

       ;; The entry IS indexed and its file IS on disk; only THIS verb cannot
       ;; render it. Reporting "not in the index / likely a typo" here would
       ;; send the caller to rescan a scope that is already correct.
       (= :resolved/foreign-dialect miss)
       (str "qn '" qn "' IS in the carto index"
            (when scope (str " (scope " scope ")"))
            " and its source is on disk at " (:file data)
            (when (:lang data) (str " (" (:lang data) ")"))
            ", but read-form/write-form parse Clojure and this form does not,"
            " and no mounted tier can edit it."
            " This is a TIER LIMIT, not a missing entry — rescanning will not"
            " change it. Use `carto definition` for its outline, `carto callers`"
            " / `carto callees` for its edges, or `carto read-file` for the source.")

       :else
       (let [on-disk (fallback-resolve-any qn)]
         (if on-disk
           (str "Could not resolve qn '" qn "' in the carto snippet index"
                (when scope (str " (scope " scope ")")) reason
                ", but it IS in source at " (:file on-disk) ":" (:line on-disk)
                ". The snippet is missing from the index despite the file being present"
                " — a form's vector upsert can be dropped under embedding-backend load"
                " during scan, so live source / structural-grep still show it while"
                " read-form/write-form miss. Recover now: pass :file \"" (:file on-disk)
                "\" for single-file mode, or rescan (`carto scan :scope " rescan-sc "`)."
                " " resolution-mode-help)
           (str "Could not resolve qn '" qn "': not in the carto index"
                (when scope (str " (scope " scope ")")) reason
                " AND not found in source under any known repo root. Likely a"
                " namespace/name typo, or the scope was never scanned — verify the qn,"
                " then `carto scan :scope " rescan-sc "`. "
                resolution-mode-help)))))))
