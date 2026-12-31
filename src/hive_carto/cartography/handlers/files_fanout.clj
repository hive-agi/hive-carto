;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.files-fanout
  "`files` on raw-splice and find-replace: ONE call applies the same edit to
   N files (CARTO-BATCH-WRITE P2).

   `files` is the alternative to `file`: a vector of paths (absolute, or
   relative to the scope root) or ONE glob string (`src/**/*.clj`, relative to
   the scope root, or absolute). Giving both `file` and `files` is refused.

   The call is compiled into ONE text transaction, one op per file with the
   same edit, and run by `text-tx/run-text-tx!`. It is never a loop over the
   single-file handler, so N files cost one plan, one verdict pass, sorted
   file locks, ONE ActionCommit (one action_undo restores every file) and ONE
   post-write index pass.

   All-or-nothing: every file is planned before anything is written. When any
   file fails its precondition (find-replace's expect count, a range out of
   bounds, a missing file) or its tier's verdict, the whole call is refused
   and nothing is written; the refusal names every failing file.

   Preview by default; `apply? true` (or `preview? false`) writes. The answer
   carries one row per file plus a :summary with the count of files changed."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch-scope :as patch-scope]
            [hive-carto.cartography.handlers.common :as common :refer [text-result]]
            [hive-carto.cartography.handlers.multi.op :as op]
            [hive-carto.cartography.handlers.op-facts :as op-facts]
            [hive-carto.cartography.handlers.text-tx :as text-tx]
            [hive-carto.cartography.handlers.find-replace :as find-replace]
            [hive-carto.cartography.handlers.raw-splice :as raw-splice]
            [hive-carto.cartography.write-scope :as write-scope]
            [hive-carto.carto-editing.file-diff :as file-diff])
  (:import [java.nio.file FileSystems Files FileVisitOption LinkOption Path]))

;; =============================================================================
;; The files param
;; =============================================================================

(defn files-given?
  "True when PARAMS carries a non-blank `:files`."
  [{:keys [files]}]
  (cond
    (string? files)     (not (str/blank? files))
    (sequential? files) (boolean (seq files))
    :else               false))

(defn glob?
  "True when path text S holds a glob metacharacter. Pure."
  [s]
  (boolean (re-find #"[*?\[{]" (str s))))

(defn- scope-root
  "The canonical root File of SCOPE, or nil."
  [scope]
  (when-not (str/blank? (str scope))
    (let [root (patch-scope/scope->canonical-root scope)]
      (when (r/ok? root) (:ok root)))))

(defn- absolute
  "PATH as an absolute path string: as given when absolute, else under ROOT.
   -> r/ok path | r/err."
  [root path]
  (cond
    (.isAbsolute (io/file path)) (r/ok (.getPath (io/file path)))
    root                         (r/ok (.getPath (io/file ^java.io.File root ^String path)))
    :else (r/err :files/unresolvable
                 {:file path
                  :message (str path " is relative and no scope root resolves it;"
                                " pass absolute paths or a scope")})))

(defn glob-base
  "The directory a walk for absolute glob PATTERN starts from: its leading
   segments that hold no metacharacter. Pure."
  [pattern]
  (let [lead (take-while (complement glob?) (butlast (str/split pattern #"/")))
        base (str/join "/" lead)]
    (if (str/blank? base) "/" base)))

(defn expand-glob
  "Absolute paths of the regular files matching PATTERN (absolute, or relative
   to ROOT), sorted. Nothing under a .git directory matches.
   -> r/ok [path] | r/err."
  [root pattern]
  (r/let-ok [abs (absolute root pattern)]
    (let [base    (io/file (glob-base abs))
          matcher (.getPathMatcher (FileSystems/getDefault) (str "glob:" abs))
          no-link (make-array LinkOption 0)]
      (if-not (.isDirectory base)
        (r/ok [])
        (with-open [s (Files/walk (.toPath base) (make-array FileVisitOption 0))]
          (r/ok (->> (iterator-seq (.iterator s))
                     (filter (fn [^Path p]
                               (and (Files/isRegularFile p no-link)
                                    (.matches matcher p)
                                    (not (str/includes? (str p) "/.git/")))))
                     (map str)
                     sort
                     vec)))))))

(defn- decode-files
  "A vector the wire stringified (\"[\\\"a\\\" \\\"b\\\"]\") read back; any other
   value unchanged."
  [files]
  (if (and (string? files) (str/starts-with? (str/triml files) "["))
    (let [decoded (op/decode-text files)]
      (if (sequential? (:ok decoded)) (vec (:ok decoded)) files))
    files))

(defn expand-files
  "The absolute, distinct target paths FILES names under SCOPE: a vector of
   entries (each a path or a glob) or one glob/path string.
   -> r/ok [path] (non-empty) | r/err."
  [files scope]
  (let [root    (scope-root scope)
        entries (let [f (decode-files files)] (if (string? f) [f] (vec f)))
        expand  (fn [e]
                  (let [e (str e)]
                    (cond
                      (str/blank? e) (r/err :files/blank {:message "files holds a blank entry"})
                      (glob? e)      (expand-glob root e)
                      :else          (let [a (absolute root e)]
                                       (if (r/ok? a) (r/ok [(:ok a)]) a)))))
        results (mapv expand entries)]
    (if-let [bad (first (filter r/err? results))]
      bad
      (let [paths (into [] (comp (mapcat :ok) (distinct)) results)]
        (if (empty? paths)
          (r/err :files/no-match
                 {:message (str "files " (pr-str files) " matched no file"
                                (when root (str " under " root)) "; nothing was written")})
          (r/ok paths))))))

;; =============================================================================
;; Compile: one op per file, the same edit
;; =============================================================================

(def ^:private edit-keys
  {"raw-splice"   [:line-range :byte-range :start-line :start-col :end-line :end-col
                   :start-byte :end-byte :new-text]
   "find-replace" [:find :replace :expect]})

(defn compile-ops
  "Pure: the text-tx op specs applying COMMAND's edit in PARAMS to each of
   PATHS, in path order."
  [command params paths]
  (let [edit (select-keys params (get edit-keys command))
        kind (keyword command)]
    (mapv (fn [p] (assoc edit :op kind :file p)) paths)))

;; =============================================================================
;; Answer
;; =============================================================================

(defn- file-rows
  "One row per target path, from a text-tx ANSWER."
  [paths {:keys [results hunks diffs files-changed failures invalid]}]
  (let [changed  (set files-changed)
        by-file  (group-by :file results)
        failed   (into {} (map (juxt :file identity)) failures)
        rejected (into {} (map (juxt :file identity)) invalid)]
    (mapv (fn [p]
            (let [fact (first (get by-file p))]
              (cond-> {:file p :changed? (contains? changed p)}
                (get hunks p)                (assoc :hunks (get hunks p))
                (:count fact)                (assoc :count (:count fact) :lines (:lines fact))
                (some? (:deleted-text fact)) (assoc :deleted-text (:deleted-text fact))
                (get diffs p)                (assoc :diff (get diffs p))
                (get failed p)               (assoc :refused (:message (get failed p))
                                                    :reason (:reason (get failed p)))
                (get rejected p)             (assoc :refused "rejected by its tier's verdict"
                                                    :diagnostic (:diagnostic (get rejected p))))))
          paths)))

(defn- shape-answer
  [command paths answer]
  (let [rows (file-rows paths answer)]
    (cond-> (-> answer
                (dissoc :results :hunks :diffs :ops-executed :failures :invalid)
                (assoc :command command :mode "files" :files rows
                       :summary {:files         (count paths)
                                 :files-changed (count (filter :changed? rows))
                                 :applied?      (boolean (:applied? answer))
                                 :refused       (count (filter :refused rows))}))
      (and (:ok? answer) (:preview? answer))
      (assoc :next "apply? true (or preview? false) writes every file as ONE ActionCommit"))))

(defn- refuse
  [command m]
  (text-result (merge {:command command :mode "files" :ok? false :applied? false} m)))

(defn- caller-scope
  "The scope the targets resolve under. A scope the tool boundary DERIVED
   (:scope-source :caller-cwd or :server-cwd, legacy :derived-from-cwd) names
   a cwd's project, not necessarily the files', so it is replaced by the
   project root of the first absolute `files` entry (nil when there is none)."
  [{:keys [scope scope-source files]}]
  (if (#{:caller-cwd :server-cwd :derived-from-cwd} scope-source)
    (:scope (write-scope/with-file-scope {:files (decode-files files)}))
    scope))

(defn preflight
  "Plan each op of OPS alone (`text-tx/plan-ops`, pure apart from one read
   per file) so EVERY file that fails its precondition is named, not only the
   first. -> {:failures [{:file :reason :message}] :diffs {path diff}}."
  [ops scope]
  (reduce (fn [acc spec]
            (let [res (text-tx/plan-ops [spec] scope)]
              (if (r/err? res)
                (update acc :failures conj {:file    (:file spec)
                                            :reason  (:reason res)
                                            :message (:message res)})
                (reduce-kv (fn [acc path {:keys [base current]}]
                             (if (= base current)
                               acc
                               (assoc-in acc [:diffs path] (file-diff/unified-diff path base current))))
                           acc
                           (:ok res)))))
          {:failures [] :diffs {}}
          ops))

(defn handle-files
  "Run COMMAND (\"raw-splice\" | \"find-replace\") over every file `:files`
   names, as ONE text transaction. See the ns doc."
  [command {:keys [file files] :as params}]
  (if-not (str/blank? (some-> file str))
    (refuse command {:error (str command ": pass `file` OR `files`, not both;"
                                 " nothing was written")
                     :file file :files files})
    (let [scope (caller-scope params)
          paths (expand-files files scope)]
      (if (r/err? paths)
        (refuse command {:error (:message paths) :reason (:error paths) :files files})
        (let [paths    (:ok paths)
              apply?   (or (common/truthy-param? (:apply? params))
                           (common/falsey-param? (:preview? params)))
              tx-scope (when (scope-root scope) scope)
              ops      (compile-ops command params paths)
              {:keys [failures diffs]} (preflight ops tx-scope)
              run      (fn []
                         (text-result
                          (shape-answer
                           command paths
                           (cond-> (text-tx/run-text-tx! ops {:scope tx-scope :preview? (not apply?)})
                             (not apply?) (assoc :diffs diffs)))))]
          (cond
            (seq failures)
            (text-result
             (shape-answer command paths
                           {:ok? false :applied? false :failures failures
                            :error :text-tx/plan-failed
                            :failed-files (mapv :file failures)
                            :message (str (count failures) " of " (count paths)
                                          " file(s) refused; nothing was written: "
                                          (str/join "; " (map #(str (:file %) ": " (:message %))
                                                              failures)))}))

            apply?
            (op-facts/with-operation-facts
             {:command command :scope scope}
             (fn []
               (run! op-facts/hold-pre-image! paths)
               (run)))

            :else (run)))))))

(defn handle-raw-splice
  "carto `raw-splice`: a call with `:files` runs `handle-files`; any other
   call is the single-file handler, unchanged."
  [params]
  (if (files-given? params)
    (handle-files "raw-splice" params)
    (raw-splice/handle-raw-splice params)))

(defn edits-given?
  "True when PARAMS carries a non-empty `:edits` vector. Pure."
  [{:keys [edits]}]
  (and (sequential? edits) (boolean (seq edits))))

(defn compile-edit-ops
  "Pure: the text-tx op specs for FILE's EDITS, in order. Each edit is a map
   with :find, :replace and optionally :expect (string keys are read too)."
  [file edits]
  (mapv (fn [e]
          (let [e (if (map? e) (into {} (map (fn [[k v]] [(keyword k) v])) e) {})]
            (assoc (select-keys e [:find :replace :expect])
                   :op :find-replace :file file)))
        edits))

(defn handle-edits
  "carto `find-replace` with `:edits [{:find :replace :expect?} ...]` on ONE
   `:file`: the edits run in order as ONE text transaction, each planned over
   the bytes the earlier ones left, and the file's tier judges only the FINAL
   bytes. A file with several merge-conflict hunks can therefore be resolved
   in one call, though no single hunk's edit leaves it parseable. All or
   nothing; preview by default, `apply? true` writes."
  [{:keys [file edits] :as params}]
  (cond
    (str/blank? (some-> file str))
    (refuse "find-replace" {:error "find-replace edits: provide :file"})

    (seq (:files params))
    (refuse "find-replace" {:error "find-replace: pass `file` with `edits`, not `files`; nothing was written"})

    :else
    (let [scope    (:scope params)
          apply?   (or (common/truthy-param? (:apply? params))
                       (common/falsey-param? (:preview? params)))
          tx-scope (when (scope-root scope) scope)
          ops      (compile-edit-ops file edits)
          run      (fn []
                     (text-result
                      (assoc (text-tx/run-text-tx! ops {:scope tx-scope :preview? (not apply?)})
                             :command "find-replace" :mode "edits")))]
      (if apply?
        (op-facts/with-operation-facts
         {:command "find-replace" :scope scope :file file}
         run)
        (run)))))

(defn handle-find-replace
  "carto `find-replace`: a call with `:files` runs `handle-files`, one with
   `:edits` runs `handle-edits`; any other call is the single-file handler,
   unchanged."
  [params]
  (cond
    (files-given? params) (handle-files "find-replace" params)
    (edits-given? params) (handle-edits params)
    :else                 (find-replace/handle-find-replace params)))
