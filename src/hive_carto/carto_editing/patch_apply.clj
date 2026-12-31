;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.patch-apply
  "Execute CartoPatch against the filesystem with snapshot-based rollback.

   Pipeline: flatten-patch -> snapshot affected files -> execute each op ->
   verify-isomorphism -> rollback on any failure."
  (:require [hive-carto.carto-editing.patch :as patch]
            [hive-shape.fs.ops :as file-ops]
            [hive-shape.parse.forms :as sform]
            [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-spi.log.ports :as log]
            [hive-shape.parse.anchor :as anchor]
            [hive-carto.carto-editing.attached-schema :as aschema]
            [hive-carto.artisan.carto.kernel.patch :as kpatch]
            [hive-carto.artisan.carto.kernel.target :as target]
            [malli.core :as m]
            [hive-carto.carto-editing.patch-scope :as patch-scope]
            [hive-carto.carto-editing.operation-events :as ops]
            [hive-carto.artisan.action-algebra.contract-registry :as creg]
            [hive-shape.parse.address :as form-address]
            [hive-carto.carto-editing.satellite-sites :as sites]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.carto-editing.leading-comments :as leading-comments]
            [hive-carto.structural :as structural]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.file-diff :as file-diff]
            [hive-carto.carto-editing.edn-file :as edn-file]
            [hive-carto.carto-editing.require-merge :as require-merge]
            [hive-carto.carto-editing.iso-baseline :as iso-baseline]
            [hive-carto.carto-editing.load-verify :as load-verify]
            [hive-carto.carto-editing.reader-lines :as reader-lines]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.cartography.write-target :as write-target]
            [hive-carto.cartography.source-forms :as source-forms]
            [hive-carto.cartography.name-guard :as name-guard]))

(declare strip-foreign-satellites!)

;; =============================================================================
;; Snapshot / Restore (filesystem-level ACID)
;; =============================================================================

(def ^:private absent-sentinel
  "Snapshot sentinel: the file did not exist before the transaction.
   Rollback deletes it if it appeared mid-transaction."
  ::absent)

(defn- file-exists? [^String path]
  (.exists (io/file path)))

(defn snapshot-files!
  "Capture contents of every path in `files` into `{path content}`.
   Missing files are marked with `absent-sentinel` so rollback deletes
   a file that appeared mid-transaction. Deduplicates internally."
  [files]
  (let [unique (distinct (filter (every-pred string? seq) files))]
    (reduce (fn [acc p]
              (assoc acc p
                     (if (file-exists? p)
                       (slurp p)
                       absent-sentinel)))
            {}
            unique)))

(defn post-images
  "Post-image hashes, {canonical-path sha256-or-nil}, that a guarded
   transaction attached as metadata to `x`: a snapshot from inside
   `apply-patch!`, or the Result `apply-patch!` returned. nil when absent."
  [x]
  (let [md (meta x)]
    (or (some-> md ::journal deref)
        (::post-images md)
        (some-> x :ok meta ::post-images))))

(defn rollback-report!
  "Restore the files of `snapshot` whose disk state is still what the
   transaction left, and report per file.

   `post-images` is {canonical-path hash} of the transaction's final write per
   file (a nil hash means it deleted the file). It defaults to the write
   journal a guarded `apply-patch!` attaches to its own snapshot. Per file:
     disk hash equals the pre-image          -> :unchanged, nothing written
     no post-image recorded for the file     -> restored unconditionally
     disk hash equals the recorded post-image -> restored
     otherwise                               -> :conflicts, left untouched
   A conflict is a file someone else changed after this transaction wrote it;
   restoring it would erase their edit.

   Restores go through `file-guard/atomic-write!` and `delete-file!`. Restored
   paths are also added to the snapshot's ::restored atom when present.

   Returns {:ok? :restored [path] :unchanged [path] :failed [path]
            :conflicts [{:file :expected-hash :actual-hash}]}; :ok? is true iff
   nothing conflicted or failed."
  ([snapshot]
   (rollback-report! snapshot (post-images snapshot)))
  ([snapshot post-images]
   (let [report (reduce
                 (fn [acc [p content]]
                   (let [absent?  (= content absent-sentinel)
                         pre-hash (when-not absent? (fg/content-hash content))
                         cur-hash (fg/file-hash p)
                         canon    (fg/canonical-path p)]
                     (cond
                       (= cur-hash pre-hash)
                       (update acc :unchanged conj p)

                       (and (contains? post-images canon)
                            (not= cur-hash (get post-images canon)))
                       (update acc :conflicts conj {:file          p
                                                    :expected-hash (get post-images canon)
                                                    :actual-hash   cur-hash})

                       (r/rescue false
                         (if absent?
                           (fg/delete-file! p)
                           (do (fg/atomic-write! p content) true)))
                       (update acc :restored conj p)

                       :else
                       (update acc :failed conj p))))
                 {:restored [] :unchanged [] :conflicts [] :failed []}
                 snapshot)]
     (when-let [restored-log (some-> snapshot meta ::restored)]
       (swap! restored-log into (:restored report)))
     (assoc report :ok? (and (empty? (:conflicts report))
                             (empty? (:failed report)))))))

(defn rollback!
  "Restore every file to its snapshot state, conditionally: see
   `rollback-report!`. Files marked absent are deleted if they appeared.
   Returns true iff every file is back at its pre-image or was left unchanged;
   a conflicting or failed file makes it false without blocking the rest."
  ([snapshot]
   (:ok? (rollback-report! snapshot)))
  ([snapshot post-images]
   (:ok? (rollback-report! snapshot post-images))))

(defn- rollback-fields
  "Roll `snapshot` back and describe the outcome for an err payload:
   {:rollback-ok? bool} plus :rollback-conflicts when a file was left alone
   because someone else changed it after this transaction wrote it."
  [snapshot]
  (let [rb (rollback-report! snapshot)]
    (cond-> {:rollback-ok? (:ok? rb)}
      (seq (:conflicts rb)) (assoc :rollback-conflicts (:conflicts rb)))))

;; =============================================================================
;; Single-op execution
;; =============================================================================

(defn- qn->file
  "Resolve a qualified name to its source file path.

   The carto index is consulted FIRST: it stores the absolute path of every
   form it scanned, and is right regardless of where the project lives. The
   `:IStructural` port's `guess-project-dir` is the fallback, for a qn the
   index has not seen (a form being created); it resolves through carto's own
   scope->project-dir, which derives the directory from the index or the
   project tree and only concatenates <hive-root>/<project-id> as a last
   resort. Resolving a scope by that concatenation alone was the failure in
   an earlier bug report: a project laid out any other way named a
   directory that is not there, `resolve-ns-to-file` returned nil, and the
   rewrite failed :file-not-found while holding a correctly-computed new body.

   Under a worktree (or checkout-path) scope the answer is moved into that
   checkout (`write-target/qn-write-file`): a row for a file the worktree did
   not touch carries the MAIN checkout's path, and splicing it wrote main
   (tool an earlier bug report)."
  [qn scope]
  (some->> (or (r/guard Exception nil
                 (not-empty (str (-> (cq/carto-definition {:qn qn :scope scope})
                                     first
                                     :file))))
               (when-let [[ns-part _] (file-ops/parse-qn qn)]
                 (let [project-dir (structural/guess-project-dir scope)]
                   (file-ops/resolve-ns-to-file ns-part project-dir))))
           (write-target/qn-write-file scope)))

(def ^:private qn-write-refusal
  "The refusal for a qn-resolved write outside the scope's checkout."
  #'write-target/qn-write-refusal)

(defn- qn->name
  "Extract the bare name from a qualified name 'ns/fn' -> 'fn'.
   A `<ns>/ns` qn is passed through whole — an earlier design decision.

   Delegates to `hive-shape.parse.anchor/->short-name` so the qn-vs-short
   normalisation is shared with form-ops handlers and extract-form-by-name."
  [qn]
  (if (and (string? qn) (str/ends-with? qn "/ns"))
    qn
    (or (anchor/->short-name qn) qn)))

(defn anchor-name
  "Project an insert anchor to the spelling `extract-form-by-name` resolves.

   Accepts a qn, a bare short name, or either carrying a `::dispatch` suffix,
   and KEEPS that suffix: `ns/multi::value` addresses that defmethod, never its
   defmulti. A `<ns>/ns` qn is passed through whole (the bare name `ns` does not
   resolve). Blank input projects to nil (no anchor, i.e. EOF); input that is
   not address syntax is returned unchanged so the lookup fails loudly instead
   of degrading to a neighbouring form."
  [x]
  (cond
    (not (string? x))        x
    (str/blank? x)           nil
    (str/ends-with? x "/ns") x
    :else (or (some-> (anchor/parse-anchor x)
                      anchor/unqualified-anchor
                      anchor/anchor->string)
              x)))

;; =============================================================================
;; insert-declare helpers — SLAP layers
;;
;;   L0 read-source-or-nil  (I/O)
;;   L1 ns-end-line         (parse)
;;   L2 inject-after-line   (transform)
;;   L3 apply-insert-declare! (op dispatch)
;; =============================================================================

(defn- read-source-or-nil
  "Slurp a file if it exists on disk, else nil. Pure read-only I/O."
  [^String file]
  (when (.exists (io/as-file file))
    (slurp file)))

(defn- ns-end-line
  "Return the 1-based line number of the closing paren of the first
   top-level (ns ...) form in `source-str`. Returns nil when no ns form
   is present or parsing fails."
  [source-str]
  (when source-str
    (some->> (sform/file-outline source-str)
             :forms
             (filter #(= :ns (:type %)))
             first
             :end-line)))

(defn- render-declare-body
  "Render a Clojure (declare ...) form listing `names` (vector of strings)."
  [names]
  (str "(declare " (str/join " " names) ")"))

(defn- inject-after-line
  "Return `source-str` with `insertion` spliced in immediately after
   `target-line` (1-based). The insertion is preceded by a blank line for
   readability. Caller owns disk I/O."
  [source-str target-line insertion]
  (let [lines (str/split-lines source-str)
        [head tail] (split-at target-line lines)]
    (str (str/join "\n" head)
         "\n\n" insertion
         (when (seq tail) (str "\n" (str/join "\n" tail)))
         (when (str/ends-with? source-str "\n") "\n"))))

(defn- apply-insert-declare!
  "Handle the `:patch/insert-declare` op: inject a (declare ...) form
   right after the target file's ns form. Returns r/ok result or r/err."
  [{:keys [file names] :as _op}]
  (let [src      (read-source-or-nil file)
        end-line (ns-end-line src)]
    (log/debug "patch: insert-declare" file "names=" names "ns-end-line=" end-line)
    (cond
      (nil? src)
      (r/err :insert-declare-failed {:reason :file-not-found :file file})

      (nil? end-line)
      (r/err :insert-declare-failed {:reason :no-ns-form :file file})

      :else
      (r/try-effect*
       :insert-declare-failed
       (let [decl     (render-declare-body names)
             updated  (inject-after-line src end-line decl)]
         (fg/atomic-write! file updated)
         {:ok true :file file :names names :after-line end-line})))))

(defn- mergeable-source?
  "True for the host Clojure dialects whose raw text IS the parsed text. A
   dialect file (.cljel ...) is normalised by the substrate before editing, so
   it keeps the substrate path untouched."
  [file]
  (boolean (re-find #"\.(clj|cljc|cljs|bb)$" (str file))))

(defn- apply-add-require!
  "Handle `:patch/add-require`. When the ns is ALREADY required the request is
   decided explicitly (require-merge/plan) instead of trusting a substrate that
   may match by :ns alone and drop the requested :as (CARTO-TX-SPLICE-REVERT
   instance 3):
     - missing alias / refers  -> merged into the existing entry, :merged? true
     - everything already there -> :changed? false (surfaces as a no-op, never
                                   as a require added)
     - a DIFFERENT :as          -> refused, r/err :add-require-failed
                                   {:reason :alias-conflict}
   A namespace not yet required goes to the substrate as before."
  [{:keys [file ns as refer]}]
  (log/debug "patch: add-require" file ns)
  (let [src      (when (mergeable-source? file) (read-source-or-nil file))
        decision (if src
                   (require-merge/plan src {:ns ns :as as :refer refer})
                   {:action :absent})
        base     {:ok true :file file :ns ns :op :add-require}]
    (case (:action decision)
      :noop
      (r/ok (assoc base :changed? false :reason (:reason decision)))

      :refuse
      (r/err :add-require-failed
             {:reason  (:reason decision)
              :file    file
              :ns      ns
              :as      as
              :have-as (:have-as decision)
              :message (str "add-require refused: " ns
                            (if (= :alias-conflict (:reason decision))
                              (str " is already required :as " (:have-as decision)
                                   "; will not add :as " as)
                              " is required through an entry that cannot be rewritten losslessly"))})

      :merge
      (r/try-effect* :add-require-failed
        (fg/atomic-write! file (:new-content decision))
        (assoc base :changed? true :merged? true
               :added (:added decision) :reason :merged-into-existing))

      (let [res (file-ops/ensure-require-in-file
                 (cond-> {:file file :ns ns}
                   as    (assoc :as as)
                   refer (assoc :refer refer)))]
        (if (:error res)
          (r/err :add-require-failed {:reason :add-require :file file :ns ns :detail (:error res)})
          (r/ok (assoc res :op :add-require)))))))

;; =============================================================================
;; Pre-graph capture — SLAP layer between apply-patch! and verify-isomorphism
;; =============================================================================

(defn- op->qns
  "Harvest qualified names mentioned by a single CartoPatch op. Used to
   seed `edges-around-qns` so the pre-graph snapshot covers every form
   the patch will touch. Unknown/file-scoped ops return an empty seq."
  [op]
  (let [form-qn (or (target/target-full-qn op) (:qn op))]
    (adt-case patch/CartoPatch op
      :patch/delete-form   (cond-> [] form-qn (conj form-qn))
      :patch/replace-form  (cond-> [] form-qn (conj form-qn))
      :patch/alias-def     (cond-> [] (:target-qn op) (conj (:target-qn op)))
      ;; file-only ops -- no qn to harvest
      :patch/insert-form      []
      :patch/add-require      []
      :patch/remove-require   []
      :patch/remove-import    []
      :patch/edn-assoc-in     []
      :patch/edn-dissoc-in    []
      :patch/create-file      []
      :patch/insert-declare   []
      :patch/empty            []
      :patch/concat           [])))

(defn- qns-in-patch
  "Union of all qns referenced by a flat patch op seq."
  [flat-ops]
  (into #{} (mapcat op->qns) flat-ops))

(defn- execute-address-op!
  [op]
  (let [variant (:adt/variant op)
        file (:file op)
        requested (:address op)
        source (when-not (str/blank? file)
                 (r/rescue nil (slurp file)))
        failure (if (= :patch/delete-form variant)
                  :delete-form-failed
                  :replace-form-failed)]
    (cond
      (str/blank? file)
      (r/err :file-not-found {:reason failure :address requested})

      (nil? source)
      (r/err failure {:reason failure
                      :address requested
                      :file file
                      :detail :unreadable-file})

      :else
      (let [result (case variant
                     :patch/delete-form
                     (form-address/delete-address file source requested)

                     :patch/replace-form
                     (form-address/replace-address
                      file source requested (:new-body op)))]
        (cond
          (:error result)
          (r/err failure {:reason failure
                          :address requested
                          :file file
                          :detail (:error result)})

          (r/rescue false (do (fg/atomic-write! file (:source result)) true))
          (r/ok (cond-> {:ok true
                         :file file
                         :address requested
                         :new-content (:source result)}
                  (= :patch/delete-form variant)
                  (assoc :deleted-source (:body-str result))

                  (= :patch/replace-form variant)
                  (assoc :old-body (:body-str result)
                         :new-body (:new-body op))))

          :else
          (r/err failure {:reason failure
                          :address requested
                          :file file
                          :detail :write-failed}))))))

(defn- comment-aware-delete!
  "Delete the form `form-name` (or the one at `target-line`) from
   `resolved-file` together with the comments delete-form op `op` opted into,
   and write the result. Returns the deletion map, or {:error msg}.

   The file is read as strict UTF-8, so a file holding other bytes is refused
   instead of rewritten with replacement characters, and a result that does
   not parse is refused before anything is written."
  [resolved-file form-name target-line op]
  (let [read-res  (r/try-effect* :comment-aware-delete-unreadable
                                 (reader-lines/read-utf8 resolved-file))
        source    (when (r/ok? read-res) (:ok read-res))
        preview   (when source
                    (name-guard/by-name!
                     "refactor-tx delete-form" file-ops/delete-form-file
                     (cond-> {:file resolved-file :qn form-name :preview? true}
                       target-line (assoc :target-line target-line))))
        candidate (when preview (leading-comments/prune-for source preview op))]
    (cond
      (nil? source)
      {:error (str "Could not read file before comment-aware delete"
                   (when-let [m (:message read-res)] (str ": " m)))}

      (:error candidate)
      candidate

      (not (string? (:new-content candidate)))
      {:error "Comment-aware delete produced no content; nothing was written"}

      (not (reader-lines/parses? (:new-content candidate)))
      {:error "Comment-aware delete would leave a file that does not parse; nothing was written"}

      (r/rescue false (do (fg/atomic-write! resolved-file (:new-content candidate)) true))
      (dissoc candidate :new-content :preview?)

      :else
      {:error "Could not write comment-aware delete"})))

(declare execute-op!)

(defn- delete-form-schemas-only!
  "Strip schema satellites without deleting the subject form itself.
   Returns {:ok ...} or {:err ...}."
  [qn form-name resolved-file scope]
  (let [src      (r/rescue nil (slurp resolved-file))
        stripped (when src (aschema/strip-schemas src #{form-name}))
        foreign  (strip-foreign-satellites! qn scope resolved-file)]
    (cond
      (nil? src)
      (r/err :delete-form-failed {:reason :delete-form :qn qn
                                   :detail :unreadable-file})

      (:error foreign)
      foreign

      (= src stripped)
      (r/ok (cond-> {:ok true :file resolved-file :qn qn
                     :stripped-schemas #{} :changed? false
                     :deregistered? (creg/deregister! qn)}
              (seq (:ok foreign)) (assoc :stripped-foreign-files (:ok foreign)
                                         :changed? true)))

      (r/rescue nil (do (fg/atomic-write! resolved-file stripped) true))
      (r/ok (cond-> {:ok true :file resolved-file :qn qn
                     :stripped-schemas #{form-name} :changed? true
                     :deregistered? (creg/deregister! qn)}
              (seq (:ok foreign)) (assoc :stripped-foreign-files (:ok foreign))))

      :else
      (r/err :delete-form-failed {:reason :delete-form :qn qn
                                   :detail :write-failed}))))

(defn- delete-form-plain!
  "Delete a form and optionally co-strip schema satellites.
   Returns {:ok ...} or {:err ...}."
  [op qn form-name resolved-file target-line scope]
  (let [attached? (or (:with-leading-comments? op) (:with-section-heading? op))
        res (if attached?
              (comment-aware-delete! resolved-file form-name target-line op)
              (name-guard/by-name!
               "refactor-tx delete-form" file-ops/delete-form-file
               (cond-> {:file resolved-file :qn form-name}
                 target-line (assoc :target-line target-line))))]
    (if (:error res)
      (r/err :delete-form-failed {:reason :delete-form :qn qn :detail (:error res)})
      (let [src      (when (:with-schemas? op) (r/rescue nil (slurp resolved-file)))
            stripped (when src (aschema/strip-schemas src #{form-name}))
            wrote?   (when (and stripped (not= src stripped))
                       (r/rescue nil (do (fg/atomic-write! resolved-file stripped) true)))
            foreign  (when (:with-schemas? op)
                       (strip-foreign-satellites! qn scope resolved-file))
            deregistered? (when (:with-schemas? op)
                            (creg/deregister! qn))]
        (if (and foreign (:error foreign))
          foreign
          (r/ok (cond-> res
                  wrote? (assoc :stripped-schemas #{form-name})
                  (seq (:ok foreign)) (assoc :stripped-foreign-files (:ok foreign))
                  (:with-schemas? op) (assoc :deregistered? deregistered?))))))))

(defn- execute-delete-form!
  "Execute :patch/delete-form. Resolves target, checks scope, dispatches to
   schemas-only or plain delete."
  [op scope]
  (let [qn            (or (target/target-full-qn op) (:qn op))
        form-name     (or (target/target-form-name op) (qn->name qn))
        named-file    (or (target/target-file op) (:file op))
        resolved-file (or named-file (qn->file qn scope))
        refusal       (qn-write-refusal named-file scope resolved-file "refactor-tx delete-form")
        target-line   (target/target-line op)]
    (log/debug "patch: delete-form" qn "in" resolved-file)
    (cond
      (and (str/blank? form-name) (nil? target-line))
      (r/err :missing-target {:reason :delete-form :detail "delete-form requires qn or target with qn"})

      (not resolved-file)
      (r/err :file-not-found {:reason :delete-form :qn qn})

      refusal
      (r/err :outside-scope {:reason :delete-form :qn qn :file resolved-file :detail refusal})

      (:schemas-only? op)
      (delete-form-schemas-only! qn form-name resolved-file scope)

      :else
      (delete-form-plain! op qn form-name resolved-file target-line scope))))

(defn- execute-insert-form!
  "Execute :patch/insert-form with anchor normalisation."
  [op]
  (let [{:keys [body after before]} op
        file         (or (target/target-file op) (:file op))
        after-short  (anchor-name after)
        before-short (anchor-name before)]
    (log/debug "patch: insert-form" file "after=" after "before=" before)
    (let [res (file-ops/insert-form-file
               (cond-> {:file file :new-body body :after after-short}
                 before-short (assoc :before before-short)))]
      (if (:error res)
        (r/err :insert-form-failed {:reason :insert-form :file file :detail (:error res)})
        (r/ok res)))))

(defn- execute-replace-form!
  "Execute :patch/replace-form. Resolves target, checks scope, writes."
  [op scope]
  (let [{:keys [new-body]} op
        qn            (or (target/target-full-qn op) (:qn op))
        named-file    (or (target/target-file op) (:file op))
        resolved-file (or named-file (qn->file qn scope))
        refusal       (qn-write-refusal named-file scope resolved-file "refactor-tx replace-form")
        target-line   (target/target-line op)
        target-col    (target/target-col op)]
    (log/debug "patch: replace-form" qn)
    (cond
      (and (str/blank? qn) (nil? target-line))
      (r/err :missing-target {:reason :replace-form :detail "replace-form requires qn or target with qn"})

      (not resolved-file)
      (r/err :file-not-found {:reason :replace-form :qn qn})

      refusal
      (r/err :outside-scope {:reason :replace-form :qn qn :file resolved-file :detail refusal})

      :else
      (let [res (name-guard/by-name!
                 "refactor-tx write-form" file-ops/write-form-file
                 (cond-> {:file resolved-file :qn qn :new-body new-body}
                   target-line (assoc :target-line target-line)
                   target-col  (assoc :target-col target-col)))]
        (if (:error res)
          (r/err :replace-form-failed {:reason :replace-form :qn qn :detail (:error res)})
          (r/ok res))))))

(defn- execute-remove-require!
  "Execute :patch/remove-require."
  [op]
  (let [{:keys [file ns]} op]
    (log/debug "patch: remove-require" file ns)
    (let [res (file-ops/ns-edit-file {:file file :op :remove-require :ns ns})]
      (if (:error res)
        (r/err :remove-require-failed {:reason :remove-require :file file :ns ns :detail (:error res)})
        (r/ok res)))))

(defn- execute-remove-import!
  "Execute :patch/remove-import."
  [op]
  (let [{:keys [file class]} op]
    (log/debug "patch: remove-import" file class)
    (let [res (file-ops/ns-edit-file {:file file :op :remove-import :class class})]
      (if (:error res)
        (r/err :remove-import-failed {:reason :remove-import :file file :class class :detail (:error res)})
        (r/ok res)))))

(defn create-file-diagnostic
  "Why `content` must not be created at `file`, or nil when it may.

   A file whose extension names Clojure syntax is read WHOLE by the canonical
   reader before anything is written. Indexing succeeding for some forms
   proves nothing about the rest: the tolerant scan reader stops quietly at
   the first unmatched delimiter and keeps the prefix, so a file with a stray
   `)` on its last line used to come back created and verified.

   Returns {:file :line :col :message :location \"file:line:col\"}. Files of
   other languages are not checked (nil)."
  [file content]
  (when-let [features (source-forms/reader-features file)]
    (when-let [{:keys [line col message]}
               (source-forms/read-diagnostic (or content "") features)]
      {:file     file
       :line     line
       :col      col
       :message  message
       :location (str file ":" line ":" col)})))

(m/=> create-file-diagnostic
      [:=> [:cat :any [:maybe :string]]
       [:maybe [:map [:file :any] [:line :int] [:col :int]
                [:message :string] [:location :string]]]])

(defn- execute-create-file!
  "Execute :patch/create-file. Malformed Clojure is refused BEFORE the write:
   nothing lands on disk, so the index never sees a partially-readable file."
  [op]
  (let [{:keys [file ns-form]} op]
    (log/debug "patch: create-file" file)
    (if-let [diag (create-file-diagnostic file ns-form)]
      (r/err :create-file-malformed
             (assoc diag :reason :create-file
                    :detail (str "Refusing to create " (:location diag)
                                 ": " (:message diag))))
      (r/try-effect*
       :create-file-failed
       (io/make-parents file)
       (fg/atomic-write! file ns-form)
       {:created true :file file}))))

(defn- execute-alias-def!
  "Execute :patch/alias-def."
  [op]
  (let [{:keys [file name target-qn visibility anchor-before]} op
        target-ns         (first (file-ops/parse-qn target-qn))
        target-sym        (qn->name target-qn)
        anchor-before-short (anchor-name anchor-before)
        private?   (not= visibility :public)
        def-body   (str "(def " (when private? "^:private ") name
                        " " target-ns "/" target-sym ")")]
    (log/debug "patch: alias-def" file name "->" target-qn
               "visibility=" visibility "anchor-before=" anchor-before
               "->" anchor-before-short)
    (let [res (file-ops/insert-form-file
               (cond-> {:file file :new-body def-body}
                 anchor-before-short (assoc :before anchor-before-short)))]
      (if (:error res)
        (r/err :alias-def-failed {:reason :alias-def :file file :name name :detail (:error res)})
        (r/ok res)))))

(defn- execute-edn-assoc-in!
  "Execute :patch/edn-assoc-in."
  [op]
  (let [{:keys [file key-path new-body]} op]
    (if-not (and (str/ends-with? file ".edn") (file-exists? file))
      (r/err :edn-assoc-in-failed {:reason :file-not-found-or-not-edn :file file})
      (let [original (slurp file)
            {:keys [text error]} (edn-file/assoc-in-edn original key-path new-body)]
        (if error
          (r/err :edn-assoc-in-failed {:reason :invalid-edn :file file :detail error})
          (do (when (not= original text) (fg/atomic-write! file text))
              (r/ok {:op :edn-assoc-in :file file :key-path key-path
                     :changed? (not= original text)})))))))

(defn- execute-edn-dissoc-in!
  "Execute :patch/edn-dissoc-in."
  [op]
  (let [{:keys [file key-path]} op]
    (if-not (and (str/ends-with? file ".edn") (file-exists? file))
      (r/err :edn-dissoc-in-failed {:reason :file-not-found-or-not-edn :file file})
      (let [original (slurp file)
            {:keys [text error]} (edn-file/dissoc-in-edn original key-path)]
        (if error
          (r/err :edn-dissoc-in-failed {:reason :invalid-edn :file file :detail error})
          (do (when (not= original text) (fg/atomic-write! file text))
              (r/ok {:op :edn-dissoc-in :file file :key-path key-path
                     :changed? (not= original text)})))))))

(defn- execute-concat!
  "Execute :patch/concat by recursing into sub-patches."
  [op scope]
  (let [{:keys [patches]} op]
    (log/debug "patch: concat" (count patches) "sub-patches")
    (loop [remaining patches
           acc       []]
      (if (empty? remaining)
        (r/ok acc)
        (let [res (execute-op! (first remaining) scope)]
          (if (r/err? res)
            res
            (recur (rest remaining) (conj acc (:ok res)))))))))

(defn execute-semantic-op!
  "Dispatch on CartoPatch variant via adt-case, call the corresponding
   file-ops primitive. Returns {:ok result} or {:err {:reason kw :detail map}}.

   scope is passed through for qn->file resolution.
   Handles :patch/concat by recursing and :patch/empty as a no-op.

   delete-form / replace-form accept a NAMELESS target: when qn is blank
   but the op carries a file-position target (:target-line), the form at
   that line is addressed positionally (schema-satellite support)."
  ([op] (execute-op! op nil))
  ([op scope]
   (adt-case patch/CartoPatch op

     :patch/delete-form
     (execute-delete-form! op scope)

     :patch/insert-form
     (execute-insert-form! op)

     :patch/replace-form
     (execute-replace-form! op scope)

     :patch/add-require
     (apply-add-require! op)

     :patch/remove-require
     (execute-remove-require! op)

     :patch/remove-import
     (execute-remove-import! op)

     :patch/create-file
     (execute-create-file! op)

     :patch/alias-def
     (execute-alias-def! op)

     :patch/edn-assoc-in
     (execute-edn-assoc-in! op)

     :patch/edn-dissoc-in
     (execute-edn-dissoc-in! op)

     :patch/insert-declare
     (apply-insert-declare! op)

     :patch/concat
     (execute-concat! op scope)

     :patch/empty
     (do
       (log/debug "patch: empty (no-op)")
       (r/ok {:noop true})))))

(defn- strip-foreign-satellites!
  "Remove the satellites bound to `qn` that live OUTSIDE `file`.

   A contract need not share a file with its subject, so deleting the subject
   while stripping only its own file leaves a sibling holding a satellite whose
   subject no longer exists — precisely what the orphaned-schema detector then
   reports. `satellite-sites/strip-plan` names every other file that changes.

   Refuse-loud, not half-apply: the WHOLE plan is checked for writability
   before any of it is written, so an unwritable sibling aborts the strip with
   nothing touched rather than after some files have already lost their
   contract. A write that still fails after that check returns an err for the
   caller's rollback — the check narrows the window, it does not pretend to
   close it.

   Returns {:ok #{stripped-files}} or an err. `[]` of work is success."
  [qn scope file]
  (let [plan-of (fn [] (dissoc (r/rescue {} (sites/strip-plan {:qn qn :scope scope :file file}))
                               file))
        probe   (plan-of)]
    (if (empty? probe)
      (r/ok #{})
      ;; The sibling files are not part of the transaction's own lock set, so
      ;; lock them here and recompute the plan UNDER the lock: text computed
      ;; before the lock could overwrite an edit another agent landed between
      ;; the plan read and this write.
      (fg/with-file-locks (keys probe)
        (let [;; Only files this lock covers are written; a sibling that gained a
              ;; satellite between the probe and the lock is left for the
              ;; orphaned-schema detector rather than written unlocked.
              plan       (select-keys (plan-of) (keys probe))
              unwritable (into [] (remove (fn [p] (.canWrite (java.io.File. ^String p))))
                               (keys plan))]
          (cond
            (empty? plan)
            (r/ok #{})

            (seq unwritable)
            (r/err :foreign-schema-strip-refused
                   {:reason :delete-form :qn qn :unwritable (vec unwritable)})

            (r/rescue nil (do (doseq [[p text] plan] (fg/atomic-write! p text)) true))
            (r/ok (set (keys plan)))

            :else
            (r/err :foreign-schema-strip-failed
                   {:reason :delete-form :qn qn :files (vec (keys plan))})))))))

(defn execute-op!
  "Interpret a CartoPatch. Address-bearing replace/delete ops use hive-shape's
   fingerprint-guarded syntax splice; every other op retains the semantic
   interpreter."
  ([op]
   (execute-op! op nil))
  ([op scope]
   (if (and (:address op)
            (contains? #{:patch/delete-form :patch/replace-form}
                       (:adt/variant op)))
     (execute-address-op! op)
     (execute-semantic-op! op scope))))

;; =============================================================================
;; Affected-file extraction
;; =============================================================================

(defn- collect-affected-files
  "Files a (flattened) patch will touch, seeding the rollback snapshot and
   verify's :changed-files. Resolves qn-ops identically to `execute-op!`
   -- `(or target-file :file (qn->file qn scope))` -- the two MUST NOT diverge."
  [ops scope]
  (->> ops
       (mapcat (fn [op]
                 (let [form-qn (or (target/target-full-qn op) (:qn op))]
                   (adt-case patch/CartoPatch op
                     :patch/delete-form   [(or (target/target-file op) (:file op) (qn->file form-qn scope))]
                     :patch/insert-form   [(or (target/target-file op) (:file op))]
                     :patch/replace-form  [(or (target/target-file op) (:file op) (qn->file form-qn scope))]
                     :patch/add-require   [(:file op)]
                     :patch/remove-require [(:file op)]
                     :patch/remove-import [(:file op)]
                     :patch/create-file   [(:file op)]
                     :patch/edn-assoc-in [(:file op)]
                     :patch/edn-dissoc-in [(:file op)]
                     :patch/alias-def    [(:file op)]
                     :patch/insert-declare [(:file op)]
                     :patch/concat       (collect-affected-files (:patches op) scope)
                     :patch/empty        []))))
       (filter some?)
       distinct
       vec))

;; =============================================================================
;; Flatten (recursive concat unwrap)
;; =============================================================================

(defn- flatten-patch
  "Recursively flatten :patch/concat into a flat vec of leaf ops.
   :patch/empty is dropped entirely."
  [patch]
  (adt-case patch/CartoPatch patch
    :patch/concat (vec (mapcat flatten-patch (:patches patch)))
    :patch/empty  []
    :patch/delete-form   [patch]
    :patch/insert-form   [patch]
    :patch/replace-form  [patch]
    :patch/add-require   [patch]
    :patch/remove-require [patch]
    :patch/remove-import [patch]
    :patch/edn-assoc-in   [patch]
    :patch/edn-dissoc-in  [patch]
    :patch/create-file   [patch]
    :patch/alias-def     [patch]
    :patch/insert-declare [patch]))

(def ^:private line-destabilizing-variants
  "Patch leaves that may change line/column coordinates for later edits in
   the same file. `:patch/create-file` is intentionally absent: coordinates
   after a create address the transaction's declared initial content."
  #{:patch/delete-form
    :patch/insert-form
    :patch/add-require
    :patch/remove-require
    :patch/remove-import
    :patch/alias-def
    :patch/insert-declare})

(defn- replacement-shifts-lines?
  "True when a whole-form replace is known to change its target's line span.
   Same-span qn replacements are common before positional schema satellites
   and leave later coordinates stable. Inline qn replacements stay
   conservative because their old sub-sexp span is not part of CartoPatch."
  [op file]
  (let [qn          (or (target/target-full-qn op) (:qn op))
        target-line (or (target/target-line op)
                        (when-not (str/blank? qn)
                          (:line (file-ops/read-form-file {:file file :qn qn}))))]
    (if (or (nil? target-line)
            (and (not (str/blank? qn)) (target/target-col op)))
      true
      (let [source (read-source-or-nil file)
            old    (when source (sform/extract-form-at-line source target-line))
            body   (some-> (:new-body op) str/trim)
            old-n  (when old (inc (- (:end-line old) (:start-line old))))
            new-n  (when-not (str/blank? body)
                     (count (str/split body #"\n" -1)))]
        (or (nil? old-n) (nil? new-n) (not= old-n new-n))))))

(defn- line-destabilizing-op?
  [op file]
  (or (contains? line-destabilizing-variants (:adt/variant op))
      (and (= :patch/replace-form (:adt/variant op))
           (replacement-shifts-lines? op file))))

(defn- stale-position-target
  "Reject a positional leaf when an earlier leaf may already have shifted its
   file. Transaction coordinates describe the pre-transaction image; silently
   applying them to a mutated image can edit a neighbouring form."
  [ops scope]
  (loop [remaining ops
         idx       0
         shifted   {}]
    (when-let [op (first remaining)]
      (let [file       (first (collect-affected-files [op] scope))
            prior      (get shifted file)
            target-line (target/target-line op)]
        (if (and file target-line prior)
          (r/err :stale-position-target
                 {:reason            :stale-position-target
                  :file              file
                  :op-index          idx
                  :previous-op-index (:op-index prior)
                  :previous-op       (:variant prior)
                  :target-line       target-line
                  :target-col        (target/target-col op)
                  :detail            (str "Positional target at op " idx
                                          " is stale: op " (:op-index prior)
                                          " (" (:variant prior) ") may shift " file
                                          ". Put positional edits first (bottom-up), "
                                          "or address the later form by qn/anchor.")})
          (recur (rest remaining)
                 (inc idx)
                 (if (and file (line-destabilizing-op? op file))
                   (assoc shifted file {:op-index idx
                                        :variant  (:adt/variant op)})
                   shifted)))))))

;; =============================================================================
;; Live-compile verification (opt-in :verify-load?)
;; =============================================================================

(def ^:dynamic *load-file!*
  "Live compiler port. Bind to a no-op to model a silently skipped reload."
  #'load-file)

(defn- reload-one!
  "Reload one file in the live JVM via load-file. Returns
   {:file f :status :ok|:error|:skipped [:error msg] [:cause msg]}."
  [file]
  (if-not (and (string? file) (file-exists? file))
    {:file file :status :skipped}
    (try
      (*load-file!* file)
      {:file file :status :ok}
      (catch Throwable t
        (cond-> {:file file :status :error :error (ex-message t)}
          (ex-cause t) (assoc :cause (ex-message (ex-cause t))))))))

(defn verify-load!
  "Reload files and return load status plus three-valued line evidence for targets.

   A target proven NOT redefined although its on-disk definition changed
   (`load-verify/line-evidence`, which needs the file's pre-image under
   :pre-images) is a confirmed silent no-op: its file reports
   `:status :line-drift` and fails :load-ok?. Ambiguous metadata abstains, and
   a matching line alone cannot establish that a reload actually ran.

   OPTS: :pre-images {file content-before-the-edit}; :repair-aliases? lets a
   load refused over a stale alias clear that alias and retry once."
  ([files] (verify-load! files [] nil))
  ([files qns] (verify-load! files qns nil))
  ([files qns {:keys [pre-images repair-aliases?]}]
   (let [qns     (load-verify/target-qns qns)
         results (mapv
                  (fn [file]
                    (let [before (load-verify/snapshot-vars qns)
                          loaded (load-verify/reload-with-alias-repair
                                  #(reload-one! file) file repair-aliases?)]
                      (if (and (= :ok (:status loaded)) (seq qns))
                        (merge loaded
                               (load-verify/line-evidence
                                file qns before (get pre-images file)))
                        loaded)))
                  (distinct (filter string? files)))]
     {:load-ok? (every? #(not (#{:error :line-drift} (:status %))) results)
      :load-results results})))


(defn- finalize-with-load-verify
  "When opts has :verify-load?, reload :files-changed and attach
   :load-verify to the ok result. With :rollback-on-load-fail?, restore
   the snapshot (and reload the restored files) and return an err on load
   failure, a confirmed :line-drift included. No-op — returns ok-result
   unchanged — when :verify-load? absent."
  [ok-result snapshot opts]
  (if-not (:verify-load? opts)
    ok-result
    (let [data (:ok ok-result)
          lv   (verify-load! (:files-changed data) (:load-qns opts)
                             {:pre-images      (into {} (filter (comp string? val)) snapshot)
                              :repair-aliases? (:repair-aliases? opts)})]
      (if (or (:load-ok? lv) (not (:rollback-on-load-fail? opts)))
        (r/ok (assoc data :load-verify lv))
        (let [rollback (rollback-fields snapshot)]
          (doseq [f (:files-changed data)] (reload-one! f))
          (r/err :load-verify-failed
                 (assoc rollback :load-verify lv)))))))

(defn- post-verify-result
  "Invoke an in-transaction post verifier and normalize its result.

   The verifier receives successful apply data and may return either a
   hive-dsl Result or plain evidence. Thrown exceptions and explicit Result
   errors are failures."
  [post-verify data]
  (let [invoked (r/try-effect* :post-verify-threw (post-verify data))]
    (if (r/err? invoked)
      invoked
      (let [out (:ok invoked)]
        (cond
          (r/err? out) out
          (r/ok? out)  (r/ok (:ok out))
          :else        (r/ok out))))))

(defn- finalize-with-post-verify
  "Run :post-verify while the file snapshot is still live.

   Success attaches returned evidence. Failure restores every touched file,
   reloads restored sources, and returns :post-verify-failed."
  [ok-result snapshot opts]
  (if-let [post-verify (:post-verify opts)]
    (let [data (:ok ok-result)
          res  (post-verify-result post-verify data)]
      (if (r/ok? res)
        (r/ok (assoc data :post-verify (:ok res)))
        (let [rollback (rollback-fields snapshot)]
          (doseq [f (:files-changed data)] (reload-one! f))
          (r/err :post-verify-failed
                 (assoc rollback :detail res)))))
    ok-result))

(defn- finalize-transaction
  "Run every opt-in acceptance check before releasing the snapshot. An ok
   result carries the snapshot as ::pre-images metadata, so `apply-patch!`
   can state the transaction's diff on its completed fact after the locks
   are released."
  [ok-result snapshot opts]
  (let [load-result (finalize-with-load-verify ok-result snapshot opts)
        final (if (r/ok? load-result)
                (finalize-with-post-verify load-result snapshot opts)
                load-result)]
    (if (r/ok? final)
      (vary-meta final assoc ::pre-images snapshot)
      final)))

(defn worktree-root
  "The explicit containment anchor carried by `opts` -- its `:root` string --
   or nil when that key is absent or blank.

   Non-nil means the transaction targets a tree the scoped KG index does not
   describe (a detached git worktree): containment re-anchors on this path and
   the post-apply isomorphism reconform abstains."
  [opts]
  (let [root (:root opts)]
    (when (and (string? root) (not (str/blank? root)))
      root)))

(defn- root-on-scope?
  "True when the explicit containment `root` canonicalizes to the SAME directory
   as `scope`'s own canonical project root. When they match, the scoped KG index
   DOES describe the tree the root names, so the isomorphism gate can still
   verify against it — a `:root` passed purely to be explicit about containment
   must not cost verification.

   A root the scope's index cannot describe (a real detached worktree), or a
   root/scope that will not resolve to a directory, is NOT on-scope."
  [root scope]
  (let [r (patch-scope/canonical-project-root root root)
        s (patch-scope/scope->canonical-root scope)]
    (boolean (and (:ok r) (:ok s)
                  (= (.getCanonicalPath ^java.io.File (:ok r))
                     (.getCanonicalPath ^java.io.File (:ok s)))))))

(defn off-scope-root?
  "True when `opts` carries an explicit `:root` the scope's KG index cannot
   describe — a real detached worktree, or a root/scope that will not resolve.
   Such a root DISARMS the isomorphism gate: verifying the scoped graph would
   check the wrong tree, so the apply abstains (`:verify-skipped :worktree-root`,
   never a `:verified?`).

   A `:root` equal to the scope's OWN canonical project root is NOT off-scope —
   the index describes it, so the gate stays armed. Absent/blank root is not
   off-scope either."
  [{:keys [scope] :as opts}]
  (boolean (when-let [root (worktree-root opts)]
             (not (root-on-scope? root scope)))))

(defn- contain-transaction
  "Normalize and contain every path `patch` carries, before any effect runs.
   Returns a Result, or nil when there is no anchor to contain against.

   With a `:root` that directory IS the anchor, replacing the scope's canonical
   project root. It must resolve to an existing directory
   (:patch/unresolvable-root otherwise) and every path-bearing op must name its
   file (:patch/file-missing otherwise) -- a qn-only op resolves through the
   SCOPED index and would land back in the canonical project. A path escaping
   the supplied root is still refused :patch/outside-scope.

   Without a `:root` this is the scope-anchored gate, unchanged."
  [opts patch]
  (let [root  (worktree-root opts)
        scope (:scope opts)]
    (cond
      root
      (let [resolved (patch-scope/canonical-project-root root root)]
        (if (r/err? resolved)
          (r/err :patch/unresolvable-root
                 (assoc (dissoc resolved :error) :root root))
          (patch-scope/normalize-patch (:ok resolved) patch true)))

      (not (str/blank? (str scope)))
      (patch-scope/contain-patch scope patch))))

(defn verify-gated?
  "True when a transaction must run the isomorphism gate.

   A gate needs a `:scope` -- the graph it verifies against -- and the caller's
   consent: `:skip-verify? true` or `:verify? false` opts out, everything else
   (including both keys absent) keeps the gate on.

   An OFF-SCOPE `:root` also disarms it (see `off-scope-root?`): the KG index is
   keyed to the scope's canonical project, so a root the index does not describe
   would verify the wrong tree. The result then carries NO `:verified?` key,
   only `:verify-skipped :worktree-root` -- an abstention must never read as a
   pass. A `:root` equal to the scope's OWN project root is on-scope and leaves
   the gate armed: the index describes that tree, so verification is not lost."
  [{:keys [scope verify? skip-verify?] :as opts}]
  (boolean (and scope
                (not (off-scope-root? opts))
                (not skip-verify?)
                (not (false? verify?)))))

(defn- cas-conflicts
  "Entries of `expected-hashes` ({path sha256}) whose pre-image in `snapshot`
   (or on disk, for a path the snapshot lacks) hashes differently. An absent
   file hashes to nil. Returns [{:file :expected-hash :actual-hash}]."
  [snapshot expected-hashes]
  (let [pre (into {}
                  (map (fn [[p c]]
                         [(fg/canonical-path p)
                          (when-not (= c absent-sentinel) (fg/content-hash c))]))
                  snapshot)]
    (vec (for [[p expected] expected-hashes
               :let [canon  (fg/canonical-path p)
                     actual (if (contains? pre canon) (get pre canon) (fg/file-hash p))]
               :when (not= (fg/normalize-hash expected) actual)]
           {:file p :expected-hash expected :actual-hash actual}))))

(defn- reap-removed!
  "Retract the index rows, and the edges incident on them, of files a rollback
   DELETED (files this transaction created). The isomorphism gate scanned them
   into the shared index; without this their forms stay searchable after the
   file is gone. The same reap sync uses for a deleted file. Best-effort."
  [files scope]
  (r/rescue nil
    (let [resolve-scan-scope (requiring-resolve 'hive-carto.cartography.config/resolve-scan-scope)
          sweep!             (requiring-resolve 'hive-carto.cartography.reconcile/sweep-deleted-files!)
          retract-edges!     (requiring-resolve 'hive-carto.cartography.reconcile.edges/retract-node-edges!)
          pid                (:project-id (resolve-scan-scope scope))
          swept              (sweep! pid (vec files))
          ids                (vec (:retracted-ids swept))
          edges              (when (seq ids) (retract-edges! pid ids))]
      (assoc swept :certified-files
             (if (and (not (:reason swept))
                      (or (empty? ids) (and (map? edges) (not (:reason edges)))))
               (set files) #{})))))

(def ^:dynamic *restore-index!*
  "Index recovery port. Reproject restored source AND its KG edges; the
   single-file snippet hook cannot undo edges written by verify's rescan."
  (fn [files scope]
    ((requiring-resolve 'hive-carto.cartography.scan/scan-files!)
     {:scope scope :files (vec files) :reconcile-snippets? true})))

(defn- reindex-restored!
  "Re-index each restored file that still exists through the single-file index
   hook create-file uses, so the index stops describing the rolled-back
   candidate the isomorphism gate scanned; a restored file that no longer
   exists (the transaction had created it) has its rows reaped instead.
   Best-effort, never throws. Returns {file index-result} or nil.

   Recovery also reprojects KG edges through verify's full file scan (rather
   than the snippet-only hook). Reports failure explicitly when scan did not
   refresh the index; a file rollback alone is not a clean transaction."
  [files scope]
  (let [files   (vec (distinct files))
        present (filterv file-exists? files)
        removed (remove file-exists? files)
        scanned (when (seq present)
                  (r/rescue {:errors [:restore-scan-threw]}
                    (*restore-index!* present scope)))
        reaped  (when (seq removed) (reap-removed! removed scope))
        ok?     (and (or (empty? present)
                         (and (map? scanned)
                              (empty? (:errors scanned))
                              (empty? (:collect-errors scanned))
                              (not (:needs-rescan scanned))
                              (not (:index-reconcile-failed? scanned))
                              (= (set present) (set (:certified-files scanned)))))
                     (or (empty? removed)
                         (and (map? reaped) (not (:reason reaped))
                              (= (set removed) (set (:certified-files reaped))))))]
    {:ok? (boolean ok?) :scan scanned :reap reaped}))

(defn- recover-index
  "Attach index recovery evidence to a rolled-back transaction. File rollback
   and index rollback are separate obligations: once the isomorphism gate has
   scanned the candidate into the index, a failed rescan is never clean.

   An op-failure rollback (`:rollback`) stopped before the gate scanned anything
   - its index was last written from the ORIGINAL bytes - so recovery there is
   best-effort and cannot turn a restored working tree into an incomplete
   rollback."
  [result restored scope]
  (if (and (seq restored) (not (str/blank? (str scope))))
    (let [recovery (reindex-restored! restored scope)]
      (if (or (:ok? recovery) (= :rollback (:error result)))
        result
        (assoc result :rollback-ok? false :index-recovery recovery)))
    result))

(defn- guarded-transaction
  "Call `(body-fn journal)` holding the file lock of every path in `files` and
   every path :expected-hashes names, with writes routed through
   `file-guard/with-guarded-writes`. A lock timeout is returned as
   r/err :carto/file-locked, nothing touched. An ok result carries the final
   disk hash of each file as ::post-images metadata (see `post-images`)."
  [files opts body-fn]
  (let [journal (fg/new-journal)]
    (try
      (fg/with-file-locks (concat files (keys (:expected-hashes opts)))
        (let [res (fg/with-guarded-writes journal (body-fn journal))]
          (if (r/ok? res)
            (vary-meta res assoc ::post-images
                       (into {}
                             (map (fn [f] [(fg/canonical-path f) (fg/file-hash f)]))
                             (distinct files)))
            res)))
      (catch clojure.lang.ExceptionInfo e
        (if (fg/locked-error? e)
          (do (log/warn "apply-patch! refused, file locked:" (ex-message e))
              (r/err :carto/file-locked (assoc (dissoc (ex-data e) :error)
                                               :message (ex-message e))))
          (throw e))))))

;; =============================================================================
;; Per-op content discipline (CARTO-TX-SPLICE-REVERT)
;; =============================================================================

(defn- disk-images
  "{path content-or-absent} of `files` as they are on disk now."
  [files]
  (into {} (map (fn [f] [f (if (file-exists? f) (slurp f) absent-sentinel)])) files))

(defn- image-drift
  "Files among `files` whose disk content is no longer the image this
   transaction last saw (`images`, {path content}). Each op must be built on
   the file as the previous op left it; a drift means something wrote the file
   between ops (or an op wrote an image older than the previous op's), and
   continuing would silently revert that write."
  [images files]
  (vec (for [f files
             :let [expected (get images f ::unknown)]
             :when (not= ::unknown expected)
             :let [actual (if (file-exists? f) (slurp f) absent-sentinel)]
             :when (not= expected actual)]
         {:file          f
          :expected-hash (when-not (= expected absent-sentinel) (fg/content-hash expected))
          :actual-hash   (when-not (= actual absent-sentinel) (fg/content-hash actual))})))

(defn- lines-of [s] (if (string? s) (str/split s #"\n" -1) []))

(defn- outside-span-violation
  "For a whole-form replace that reports its OLD span `[start end]` (1-based,
   inclusive), verify every line outside that span is byte-identical between
   `before` and `after`. Returns nil when intact, else {:reason kw}. A replace
   that also rewrote text elsewhere in the file is exactly the silent revert
   this guards against."
  [before after [start end]]
  (when (and (string? before) (string? after) (pos-int? start) (pos-int? end))
    (let [a    (lines-of before)
          b    (lines-of after)
          pre  (dec start)
          post (- (count a) end)]
      (cond
        (or (neg? post) (> (+ pre post) (count b)))
        {:reason :file-shrank-outside-span}

        (not= (subvec a 0 pre) (subvec b 0 pre))
        {:reason :changed-before-span}

        (not= (subvec a end) (subvec b (- (count b) post)))
        {:reason :changed-after-span}))))

(defn- op-scope-violation
  "Non-nil when op `op`, whose result is `res`, changed `file` outside the
   region it addressed."
  [op res before after]
  (when (and (= :patch/replace-form (:adt/variant op))
             (map? res)
             (vector? (:replaced-lines res))
             (not (:sub-form? res))
             (not (:unchanged? res)))
    (outside-span-violation before after (:replaced-lines res))))

(defn- files-hunks
  "{path hunk-count} for every file whose final content differs from `snapshot`."
  [snapshot]
  (into {}
        (keep (fn [[p pre]]
                (let [now (when (file-exists? p) (slurp p))
                      pre (when-not (= pre absent-sentinel) pre)]
                  (when (not= pre now)
                    [p (file-diff/hunk-count pre now)]))))
        snapshot))

(declare ^:dynamic *verify-index!*)

;; -----------------------------------------------------------------------------
;; Transaction stages. A transaction is one map (`plan-transaction`) threaded
;; through stage -> apply! -> verify -> commit-or-rollback; every stage answers
;; a Result, and every err after the snapshot has already rolled the files back.
;; -----------------------------------------------------------------------------

(defn- plan-transaction
  "Pure: the transaction map the stages thread. `tx` carries :flat-ops :files
   :opts :context :journal :restored; this adds :scope, :behavior-mode? (the
   caller supplied behaviour samples) and :anchor-qns (qns the patch names)."
  [{:keys [flat-ops opts] :as tx}]
  (assoc tx
         :scope          (:scope opts)
         :behavior-mode? (boolean (seq (:samples-by-qn opts)))
         :anchor-qns     (qns-in-patch flat-ops)))

(defn- conflict-refusal
  "The :patch/conflict err for CAS `conflicts` ([{:file :expected-hash :actual-hash}])."
  [conflicts]
  (r/err :patch/conflict
         {:file      (:file (first conflicts))
          :conflicts conflicts
          :message   (str "carto edit refused: " (:file (first conflicts))
                          " changed since the edit was planned. Re-read"
                          " the file and plan again.")}))

(defn- stage-snapshot!
  "Snapshot every file of `tx` (carrying the journal and restored log as
   metadata) and compare it against :expected-hashes. -> (r/ok tx+:snapshot),
   or :patch/conflict with nothing written."
  [{:keys [files opts journal restored] :as tx}]
  (let [snapshot  (with-meta (snapshot-files! files)
                    {::journal journal ::restored restored})
        expected  (:expected-hashes opts)
        conflicts (when (seq expected) (cas-conflicts snapshot expected))]
    (if (seq conflicts)
      (do (log/warn "apply-patch! refused, pre-image changed since planning:" conflicts)
          (conflict-refusal conflicts))
      (r/ok (assoc tx :snapshot snapshot)))))

(defn- behavior-pre-bindings
  "Behaviour-iso pre-bindings of the sampled anchors, captured before any op
   writes; nil outside behaviour mode or when behavior-iso cannot load."
  [{:keys [behavior-mode? opts]}]
  (when-let [snap-bind (when behavior-mode?
                         (r/rescue nil
                           (requiring-resolve
                            'hive-carto.carto-editing.behavior-iso/snapshot-bindings)))]
    (snap-bind (vec (keys (:samples-by-qn opts))))))

(defn- announce-start!
  "Emit the started fact, capture behaviour pre-bindings, and refresh the iso
   baseline of anchors that lack one while the bytes are still the original.
   -> (r/ok tx+:pre-bindings)."
  [{:keys [flat-ops files opts context snapshot scope behavior-mode? anchor-qns] :as tx}]
  (ops/emit!
   [(ops/started-fact
     context
     {:files (vec (distinct files))
      :paths (vec (distinct files))
      :ops-planned (count flat-ops)
      :snapshot-refs (ops/snapshot-refs snapshot)
      :snapshot/absent-paths (ops/absent-paths snapshot)})])
  (let [pre-bindings (behavior-pre-bindings tx)]
    (when (and (verify-gated? opts) (not behavior-mode?))
      (iso-baseline/refresh-baseline!
       {:anchor-qns anchor-qns :files (distinct files) :scope scope}))
    (log/debug "apply-patch!: executing" (count flat-ops) "ops across"
               (count files) "files"
               (when behavior-mode? (str " with behavior-iso "
                                        (count (:samples-by-qn opts)) " anchors")))
    (r/ok (assoc tx :pre-bindings pre-bindings))))

(defn- attempt-op!
  "Execute `op`, the (n+1)th of the transaction, unless disk drifted from
   `images` or the caller cancelled. -> {:op-files :before :res}, :res a
   Result wrapping execute-op!'s Result."
  [{:keys [scope flat-ops]} images op n]
  (let [op-files (collect-affected-files [op] scope)
        drift    (image-drift images op-files)]
    (cond
      (seq drift)
      {:op-files op-files
       :res (r/err :patch/image-drift
                   {:conflicts drift
                    :message (str "carto edit refused: " (:file (first drift))
                                  " changed on disk between ops of one"
                                  " transaction; continuing would revert that"
                                  " write. Nothing was kept.")})}

      (admission/cancelled?)
      {:op-files op-files
       :res (r/err :carto/cancelled
                   {:message (str "carto transaction cancelled before op "
                                  (inc n) " of " (count flat-ops)
                                  ": its caller's time budget ran out. Rolled"
                                  " back; its file locks are released.")})}

      :else
      {:op-files op-files
       :before   (select-keys images op-files)
       :res      (r/try-effect* :op-exception (execute-op! op scope))})))

(defn- span-checked
  "Read the post-images of an attempted op and refuse it as
   :patch/out-of-span-write when it rewrote a file outside the form it
   addressed. -> {:res :after}"
  [op {:keys [op-files before res]}]
  (let [after     (when (r/ok? res) (disk-images op-files))
        violation (when (and after (r/ok? (:ok res)))
                    (some (fn [f]
                            (when-let [v (op-scope-violation
                                          op (:ok (:ok res))
                                          (get before f) (get after f))]
                              (assoc v :file f)))
                          op-files))]
    {:after after
     :res   (if violation
              (r/err :patch/out-of-span-write
                     {:violation violation
                      :message (str "carto edit refused: the op rewrote " (:file violation)
                                    " outside the form it addressed ("
                                    (name (:reason violation)) ");"
                                    " that is a silent revert of other content."
                                    " Nothing was kept.")})
              res)}))

(defn- op-rollback
  "Roll `snapshot` back after `op` failed with err `failure`, `n` ops having
   succeeded, logging `label`. -> the :rollback err."
  [snapshot {:keys [label op failure n]}]
  (let [rollback (rollback-fields snapshot)]
    (log/warn label failure)
    (r/err :rollback
           (merge rollback
                  {:failed-op          op
                   :reason             (:error failure)
                   :detail             (dissoc failure :error)
                   :ops-before-failure n}))))

(defn- step-op!
  "Run one op against `images`. -> (r/ok {:result :after}) or the :rollback err."
  [{:keys [snapshot] :as tx} images op n]
  (let [{:keys [res after]} (span-checked op (attempt-op! tx images op n))]
    (cond
      (r/err? res)
      (op-rollback snapshot {:label "apply-patch! rolling back after op failure:"
                             :op op :failure res :n n})

      (r/err? (:ok res))
      (op-rollback snapshot {:label "apply-patch! rolling back after op error:"
                             :op op :failure (:ok res) :n n})

      :else
      (r/ok {:result (:ok (:ok res)) :after after}))))

(defn- apply-ops!
  "Execute every op in order, each on the image the previous one left.
   -> (r/ok [op-payload ...]) or the first failing op's :rollback err."
  [{:keys [flat-ops snapshot] :as tx}]
  (loop [remaining flat-ops
         results   []
         images    (into {} snapshot)]
    (if (empty? remaining)
      (r/ok results)
      (let [step (step-op! tx images (first remaining) (count results))]
        (if (r/err? step)
          step
          (recur (rest remaining)
                 (conj results (:result (:ok step)))
                 (merge images (:after (:ok step)))))))))

(defn- base-result
  "The applied payload before verification: op count, changed files, per-op
   results and per-file hunks, plus :verify-skipped for an off-scope root."
  [{:keys [flat-ops files snapshot opts]} results]
  (cond-> {:ops-executed  (count flat-ops)
           :files-changed (vec (distinct files))
           :results       results
           :hunks         (files-hunks snapshot)}
    (off-scope-root? opts)
    (assoc :verify-skipped :worktree-root)))

(defn- verify-args
  "Pure: the argument map of the verify gate for `tx`."
  [{:keys [scope files anchor-qns behavior-mode? pre-bindings opts]}]
  (let [{:keys [samples-by-qn epsilon skip-qns allowed-new-edges
                allowed-missing-requires allowed-orphaned-reexports]} opts]
    (cond-> {:scope scope :changed-files files}
      (seq anchor-qns)                 (assoc :anchor-qns anchor-qns)
      (seq allowed-new-edges)          (assoc :allowed-new-edges allowed-new-edges)
      (seq allowed-missing-requires)   (assoc :allowed-missing-requires
                                              allowed-missing-requires)
      (seq allowed-orphaned-reexports) (assoc :allowed-orphaned-reexports
                                              allowed-orphaned-reexports)
      behavior-mode?                   (merge {:samples-by-qn samples-by-qn
                                               :pre-bindings  pre-bindings
                                               :epsilon       epsilon
                                               :skip-qns      skip-qns}))))

(defn- verify-fn-for
  "The gate of `tx`: behaviour-iso in behaviour mode (nil when it cannot
   load), else `*verify-index!*`; nil when the transaction is not gated."
  [{:keys [opts behavior-mode?]}]
  (when (verify-gated? opts)
    (if behavior-mode?
      (r/rescue nil (requiring-resolve
                     'hive-carto.carto-editing.behavior-iso/verify-iso-and-behavior))
      *verify-index!*)))

(defn- verdict
  "Map the gate's answer `v-res` onto the transaction. -> (r/ok verified-base),
   or :verify-failed / :verify-inconclusive after rolling back."
  [{:keys [snapshot behavior-mode?]} base v-res]
  (let [inner (when (r/ok? v-res) (:ok v-res))]
    (cond
      (r/err? v-res)
      (do (log/warn "apply-patch! verify threw, rolling back" v-res)
          (r/err :verify-failed (assoc (rollback-fields snapshot) :detail v-res)))

      ;; budget exhaustion is INCONCLUSIVE, not a fault: still rolled back,
      ;; under a distinct reason so a caller can retry with a larger budget.
      (r/err? inner)
      (let [budget? (= :iso/budget-exhausted (:error inner))]
        (log/warn (if budget?
                    "apply-patch! verify inconclusive (budget), rolling back"
                    "apply-patch! verify reported faults, rolling back")
                  inner)
        (r/err (if budget? :verify-inconclusive :verify-failed)
               (assoc (rollback-fields snapshot) :detail inner)))

      :else
      (r/ok (assoc base :verified? true :behavior-mode? behavior-mode?)))))

(defn- verify-stage!
  "Run the gate over the applied transaction. -> (r/ok payload), unverified
   when no gate applies, or the rollback err `verdict` answers."
  [{:keys [context files flat-ops behavior-mode?] :as tx} base]
  (if-let [verify-fn (verify-fn-for tx)]
    (let [args (verify-args tx)]
      (ops/emit!
       [(ops/stage-fact
         context :verify
         {:files (vec (distinct files))
          :paths (vec (distinct files))
          :ops-executed (count flat-ops)
          :behavior-mode? behavior-mode?})])
      (verdict tx base (r/try-effect* :verify-failed (verify-fn args))))
    (r/ok base)))

(defn- run-transaction
  "The locked body of `apply-patch!*` over the transaction map `tx`
   ({:flat-ops :files :opts :context :journal :restored}): snapshot,
   compare-and-swap against :expected-hashes, execute ops, verify, finalize.
   Every err past the snapshot has rolled the files back."
  [tx]
  (r/let-ok [snapped (stage-snapshot! (plan-transaction tx))
             started (announce-start! snapped)
             results (apply-ops! started)
             payload (verify-stage! started (base-result started results))]
    (finalize-transaction (r/ok payload) (:snapshot started) (:opts started))))

(def ^:dynamic *verify-index!*
  "Structural verification port; tests substitute a deterministic edge census."
  (fn [args]
    ((requiring-resolve 'hive-carto.carto-editing.queries/verify-isomorphism) args)))

(defn- apply-patch!*
  "Transaction body of `apply-patch!`, instrumented with CONTEXT lifecycle facts.

   Everything from the snapshot to the finalize step runs holding the file
   lock of every touched file (`guarded-transaction`). Files a rollback
   restored are re-indexed while the locks remain held so another transaction
   cannot scan candidate bytes between file restore and index recovery. Only
   the isomorphism gate scans candidate bytes into the shared index, so a
   transaction the gate does not cover has no index state to recover."
  [patch opts context]
  (let [{:keys [preview? scope]} opts
        contained      (when-not preview?
                         (contain-transaction opts patch))]
    (cond
      preview?
      (r/ok {:preview? true
             :summary  (patch/patch-summary patch)})

      (and contained (r/err? contained))
      (do (log/warn "apply-patch! refused before effect:" contained)
          contained)

      :else
      (let [patch    (if contained (:ok contained) patch)
            flat-ops (flatten-patch patch)
            opts     (assoc opts :load-qns (qns-in-patch flat-ops))
            files    (collect-affected-files flat-ops scope)
            restored (atom [])]
        (guarded-transaction
         files opts
         (fn [journal]
           (let [result (run-transaction {:flat-ops flat-ops :files files :opts opts
                                          :context context :journal journal
                                          :restored restored})]
             (if (and (seq @restored) (verify-gated? opts))
               (recover-index result @restored scope)
               result))))))))

(defn- deregistered-subjects
  "Subject qns of every schema-aware delete-form leaf in `patch` — exactly
   the subjects applying it deregisters. [] when `patch` cannot be flattened."
  [patch]
  (r/rescue []
    (into []
          (comp (filter (fn [op] (and (= :patch/delete-form (:adt/variant op))
                                      (or (:schemas-only? op)
                                          (:with-schemas? op)))))
                (keep (fn [op] (or (target/target-full-qn op) (:qn op)))))
          (flatten-patch patch))))

(defn- fact-result
  "RESULT as the operation facts read it: an ok result gains the transaction's
   unified diff and per-file changes, computed from the ::pre-images
   `finalize-transaction` attached and the files as they are now. The result
   handed back to the caller is untouched: the diff is for the timeline, not
   the wire."
  [result]
  (if-let [pre (when (r/ok? result) (::pre-images (meta result)))]
    (r/rescue result
      (if-let [change (file-diff/transaction-diff pre)]
        (update result :ok merge change)
        result))
    result))

;; =============================================================================
;; Public API
;; =============================================================================

(defn apply-patch!
  "Execute a CartoPatch against the filesystem with snapshot-based rollback.

   When `opts` carries a non-blank :scope, every path the patch touches is
   first normalized under that scope's canonical project root: relative paths
   resolve beneath it, absolute paths are canonicalized, and a path landing
   outside it fails the transaction as :patch/outside-scope BEFORE any file is
   touched. A blank/absent :scope skips containment -- there is no root to
   contain against.

   A non-blank :root re-anchors that same containment on the SUPPLIED directory
   instead of the scope's project root -- the detached-worktree case. It is an
   anchor swap, never an escape hatch: the root must resolve to an existing
   directory (:patch/unresolvable-root otherwise), every path-bearing op must
   name its :file (:patch/file-missing otherwise, because a qn-only op resolves
   through the SCOPED index and would land back in the canonical project), and
   a path escaping the supplied root is still refused :patch/outside-scope.
   Because the KG index is keyed to the scope's project and not to the root,
   the isomorphism reconform abstains: the ok payload carries
   `:verify-skipped :worktree-root` and NO :verified? key. Snapshot/rollback
   is unaffected, so a worktree transaction is still atomic.

   The isomorphism gate runs exactly when `verify-gated?` holds: a :scope, no
   :root, and no caller opt-out. `:skip-verify? true` (or `:verify? false`)
   turns the gate off for an edit that cannot change the call graph;
   `:allowed-new-edges` / `:allowed-missing-requires` declare intended changes
   while keeping it on.

   The snapshot covers malli's live function-schema registry as well as the
   files: on an err result, every subject this patch's schema-aware deletes
   deregistered is registered again, so the registry matches the files the
   rollback restored.

   Emits neutral `:carto/operation-*` lifecycle facts under one correlation
   id; the completed fact carries the transaction's unified diff (see
   `fact-result`). Fact delivery is isolated: it can never fail the
   transaction."
  [patch opts]
  (let [context (ops/operation-context
                 {:operation (:operation opts)
                  :command (:command opts)
                  :scope (:scope opts)
                  :preview? (:preview? opts)
                  :correlation-id (:correlation-id opts)
                  :actor-id (:actor-id opts)})]
    (when (:preview? opts)
      (let [summary (r/rescue nil (patch/patch-summary patch))
            planned-files (when (map? summary)
                            (vec (sort (filter string? (:files-affected summary)))))]
        (ops/emit!
         [(ops/planned-fact
           context
           (cond-> {:summary (str (:op/command context) " planned")}
             (map? summary)
             (merge {:patch-summary summary
                     :ops-planned (:ops summary)
                     :files planned-files
                     :paths planned-files})))])))
    (let [registry-snapshot (creg/capture (deregistered-subjects patch))
          stale-target      (when-not (:preview? opts)
                              (stale-position-target (flatten-patch patch)
                                                     (:scope opts)))
          result            (or stale-target
                                (apply-patch!* patch opts context))]
      (when (r/err? result)
        (creg/restore! registry-snapshot))
      (ops/emit! (ops/terminal-facts context (fact-result result)))
      result)))

;; =============================================================================
;; Malli contracts
;; =============================================================================

(def Snapshot
  "Rollback snapshot: file path -> pre-transaction content string, or the
   absent sentinel when the file did not exist before the transaction."
  [:map-of :string [:or :string [:= absent-sentinel]]])

(def PostImages
  "Post-transaction content hashes: canonical path -> SHA-256 hex of what the
   transaction left on disk, or nil when it left the file absent."
  [:map-of :string [:maybe :string]])

(def ErrResult
  "hive-dsl.result error map: reason keyword under :error plus merged detail keys."
  [:map {:closed false} [:error :keyword]])

(def LoadResult
  "Per-file outcome of a live JVM reload. :line-drift is a load that reported
   success without redefining a patched Var whose on-disk definition changed."
  [:map {:closed false}
   [:file :string]
   [:status [:enum :ok :error :skipped :line-drift]]
   [:error {:optional true} [:maybe :string]]
   [:cause {:optional true} [:maybe :string]]])

(def LoadVerify
  "Aggregate live-reload verification report."
  [:map {:closed false}
   [:load-ok? :boolean]
   [:load-results [:vector LoadResult]]])

(def OpResult
  "execute-op! outcome: ok wrapping the op payload map (vector of payloads
   for :patch/concat), or ErrResult."
  [:or
   [:map [:ok [:or :map [:vector :any]]]]
   ErrResult])

(def AllowedNewEdge
  "Declared intentional new call edge: {:from qn :to qn} or {:caller qn :callee qn}."
  [:map {:closed false}
   [:from {:optional true} :string]
   [:to {:optional true} :string]
   [:caller {:optional true} :string]
   [:callee {:optional true} :string]])

(def ApplyPatchOpts
  "Options for apply-patch!: scope routing, an explicit containment root,
   preview, behavior-iso sampling, declared new edges, live-reload flags, an
   in-transaction post verifier, lifecycle-fact attribution, and the
   compare-and-swap pre-images (:expected-hashes, absolute path -> SHA-256 hex
   of the content the patch was planned against)."
  [:map {:closed false}
   [:preview? {:optional true} [:maybe :boolean]]
   [:scope {:optional true} [:maybe :string]]
   [:root {:optional true} [:maybe :string]]
   [:samples-by-qn {:optional true} [:maybe [:map-of :string :any]]]
   [:epsilon {:optional true} [:maybe number?]]
   [:skip-qns {:optional true} [:maybe [:every :string]]]
   [:allowed-new-edges {:optional true} [:maybe [:every AllowedNewEdge]]]
   [:verify-load? {:optional true} [:maybe :boolean]]
   [:rollback-on-load-fail? {:optional true} [:maybe :boolean]]
   [:repair-aliases? {:optional true} [:maybe :boolean]]
   [:post-verify {:optional true} ifn?]
   [:expected-hashes {:optional true} [:maybe [:map-of :string :string]]]
   [:operation {:optional true} [:maybe [:or :string :keyword]]]
   [:command {:optional true} [:maybe [:or :string :keyword]]]
   [:correlation-id {:optional true} [:maybe :string]]
   [:actor-id {:optional true} [:maybe [:or :string :keyword]]]])

(def ApplyPatchPreview
  "Preview payload: patch summary, nothing executed."
  [:map {:closed false}
   [:preview? [:= true]]
   [:summary :map]])

(def ApplyPatchApplied
  "Executed-patch payload: op counts, touched files, per-op results, and
   optional load/behavior/post-certificate evidence.

   :verified? is present ONLY when the isomorphism gate actually ran.
   :verify-skipped names the reason it abstained -- an abstention carries no
   :verified? key at all, so no reader can mistake it for a pass."
  [:map {:closed false}
   [:ops-executed :int]
   [:files-changed [:vector :string]]
   [:results [:vector :map]]
   [:verified? {:optional true} :boolean]
   [:verify-skipped {:optional true} :keyword]
   [:behavior-mode? {:optional true} :boolean]
   [:load-verify {:optional true} LoadVerify]
   [:post-verify {:optional true} :any]])

(def ApplyPatchResult
  "apply-patch! outcome: ok wrapping a preview or applied payload, or ErrResult."
  [:or
   [:map [:ok [:or ApplyPatchPreview ApplyPatchApplied]]]
   ErrResult])

(m/=> snapshot-files!
      [:=> [:cat [:maybe [:sequential [:maybe :string]]]] Snapshot])

(m/=> rollback!
      [:function
       [:=> [:cat [:maybe Snapshot]] :boolean]
       [:=> [:cat [:maybe Snapshot] [:maybe PostImages]] :boolean]])

(m/=> execute-op!
      [:function
       [:=> [:cat kpatch/CartoPatchSchema] OpResult]
       [:=> [:cat kpatch/CartoPatchSchema [:maybe :string]] OpResult]])

(m/=> verify-load!
      [:function
       [:=> [:cat [:maybe [:sequential [:maybe :string]]]] LoadVerify]
       [:=> [:cat [:maybe [:sequential [:maybe :string]]] [:maybe [:every :any]]] LoadVerify]
       [:=> [:cat [:maybe [:sequential [:maybe :string]]] [:maybe [:every :any]] [:maybe :map]]
        LoadVerify]])

(m/=> apply-patch!
      [:=> [:cat kpatch/CartoPatchSchema [:maybe ApplyPatchOpts]] ApplyPatchResult])
