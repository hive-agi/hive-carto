;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.comment-ops
  "Handler for `carto delete-comment`: remove a bounded block of comment lines
   that no form owns, addressed by file plus 1-based inclusive line range.

   The range must be guarded by `expected-text` or `expected-hash`; an
   `orphaned-comments` detector finding carries :file, :line, :end-line, :text
   and :expected-hash, so it can be passed straight in (`line` is accepted for
   `start-line`).

   PREVIEW BY DEFAULT. Only `apply? true` writes, and a preview spelling
   (`preview? true`, folded from `dry-run` at the dispatch boundary) wins over
   it. The write goes through the guarded :file/write dispatch with the hash of
   the content the plan was computed from, so a file that changed in between
   is refused and the index follows the edit.

   Planning is `hive-carto.carto-editing.comment-delete`; this namespace only
   resolves the file, checks it lies inside the scope root and performs the
   write."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.carto-editing.comment-delete :as comment-delete]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.patch-scope :as patch-scope]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result try-resolve coerce-int coerce-bool]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.reader-lines :as reader-lines]
            [hive-carto.carto-editing.write-seam :as write-seam]))

(def source-extensions
  "File extensions whose comments the Clojure reader defines. A `;` in any
   other language is not a comment this op can vouch for."
  #{"clj" "cljc" "cljs" "cljd" "cljel" "bb" "edn"})

(defn- scope-root
  "Canonical root directory of `scope` as a path string, or nil."
  [scope]
  (let [root (patch-scope/scope->canonical-root scope)]
    (when (r/ok? root)
      (.getPath ^java.io.File (:ok root)))))

(defn- landed?
  "True when `file` holds exactly `content` on disk."
  [file content]
  (= (fg/content-hash content) (r/rescue nil (fg/file-hash file))))

(defn- direct-write!
  "Replace `file` with `content` under the `pre-hash` guard, without the
   event bus. Returns {:write-mode :fallback} only once the file is seen to
   hold `content`, else {:error message}."
  [file pre-hash content]
  (try
    (fg/guarded-write! file content pre-hash)
    (if (landed? file content)
      {:write-mode :fallback}
      {:error (str "carto write failed: " file
                   " does not hold the planned content after the write.")})
    (catch Exception e
      {:error (if (fg/conflict-error? e)
                (ex-message e)
                (str "carto write failed: " file ": " (ex-message e)))})))

(defn- write-via
  "Replace `file` with `content` through `dispatch` (hive.events dispatch-sync,
   or nil when there is no event bus). Returns {:write-mode :indexed|:fallback}
   or {:error message}.

   A dispatch that neither threw nor reported a conflict is not yet a write:
   the :file/write handler answers nothing on an IO failure, and an
   unregistered event answers a bare ctx. :indexed is reported only when the
   file is seen to hold `content`; otherwise the direct guarded write runs
   and its outcome, or its failure, is the answer."
  [dispatch file scope pre-hash content]
  (if-not dispatch
    (direct-write! file pre-hash content)
    (let [res      (r/try-effect* :delete-comment-write-failed
                                  (dispatch [:file/write
                                             {:path          file
                                              :content       content
                                              :scope         scope
                                              :requester     "carto/delete-comment"
                                              :expected-hash pre-hash}]))
          ;; A dispatch that THREW comes back as an err Result; one that
          ;; returned comes back as its ctx, bare or wrapped in ok.
          threw?   (and (r/err? res) (not (contains? res :effects)))
          ctx      (if (and (map? res) (contains? res :ok)) (:ok res) res)
          conflict (get-in ctx [:effects :carto-conflict])]
      (cond
        threw?                 {:error (str "carto write failed: "
                                            (or (:message res) (:error res)))}
        conflict               {:error (or (:message conflict) (:hint conflict)
                                           (str "carto write refused: " file
                                                " changed since the delete was planned."))}
        (landed? file content) {:write-mode :indexed}
        :else                  (direct-write! file pre-hash content)))))

(defn- write-source!
  "Replace `file` with `content`, computed from content hashing to `pre-hash`.
   The write-wiring seam runs before the event core's dispatch is used.
   Returns {:write-mode :indexed|:fallback} or {:error message}."
  [file scope pre-hash content]
  (write-via (write-seam/ensured (try-resolve 'hive.events/dispatch-sync))
             file scope pre-hash content))

(def ^:dynamic *ports*
  "Boundary of the handler: scope-root resolution, the source read and the
   write. Bind a port map to exercise the handler without a store or a real
   scope. Defaults hold Vars so a hot reload reaches the current
   implementations. The default read is strict UTF-8: a file holding other
   bytes is refused, never rewritten with replacement characters."
  {:scope-root   #'scope-root
   :read-source  #'reader-lines/read-utf8
   :write-source #'write-source!})

(defn- inside
  "Canonical path of `file` when it lies inside `root` (relative paths are
   read against `root`), else nil."
  [root file]
  (r/rescue nil
    (let [root-file (.getCanonicalFile (io/file root))
          raw       (io/file file)
          target    (.getCanonicalFile (if (.isAbsolute raw) raw (io/file root-file file)))]
      (when (.startsWith (.toPath target) (.toPath root-file))
        (.getPath target)))))

(defn- extension
  [path]
  (let [name (.getName (io/file path))
        dot  (str/last-index-of name ".")]
    (when dot (str/lower-case (subs name (inc dot))))))

(defn handle-delete-comment
  "Delete a block of comment-only lines. Params:
     :file           path, absolute or relative to the scope root (required)
     :start-line     1-based first line (`:line` accepted, as a finding names it)
     :end-line       1-based last line, inclusive (default: start-line)
     :expected-text  exact text of the range, and/or
     :expected-hash  its SHA-256 (one of the two is required)
     :apply?         true writes; omitted or false returns the preview
     :scope          project scope; the file must lie inside its root

   Answers {:command \"delete-comment\" :file :start-line :end-line
            :removed-lines :text :hash :applied? ...}: a preview adds
   :preview? true and :new-content, an apply adds :write-mode."
  [{:keys [file start-line line end-line expected-text expected-hash
           apply? preview? scope]}]
  (let [{:keys [scope-root read-source write-source]} *ports*
        scope' (config/resolve-scope-or-pwd
                (when (string? scope) (not-empty (str/trim scope))))
        root   (when-not (str/blank? scope') (scope-root scope'))
        path   (when (and root (not (str/blank? file))) (inside root file))
        start  (coerce-int (or start-line line))
        end    (or (coerce-int end-line) start)
        apply? (and (true? (coerce-bool apply?))
                    (not (true? (coerce-bool preview?))))]
    (cond
      (str/blank? file)
      (error-result "Provide 'file' - the source file holding the comment lines.")

      (nil? root)
      (error-result (str "delete-comment: scope " (pr-str scope')
                         " names no project directory on this host.")
                    {:command "delete-comment" :reason :comment/unresolvable-scope})

      (nil? path)
      (error-result (str "delete-comment: " file " is outside the root of scope "
                         (pr-str scope') " (" root "). Pass the scope that owns the file.")
                    {:command "delete-comment" :reason :comment/outside-scope})

      (not (contains? source-extensions (extension path)))
      (error-result (str "delete-comment reads comments with the Clojure reader; "
                         path " is not a Clojure or EDN source file.")
                    {:command "delete-comment" :reason :comment/unsupported-file})

      :else
      (let [source  (r/rescue nil (read-source path))
            planned (when source
                      (comment-delete/plan source {:start-line    start
                                                   :end-line      end
                                                   :expected-text expected-text
                                                   :expected-hash expected-hash}))
            base    (merge {:command "delete-comment" :file path}
                           (select-keys planned [:start-line :end-line :removed-lines
                                                 :text :hash]))]
        (cond
          (nil? source)
          (error-result (str "Could not read " path)
                        {:command "delete-comment" :reason :comment/unreadable})

          (:error planned)
          (error-result (:error planned)
                        (merge {:command "delete-comment" :file path}
                               (dissoc planned :error)))

          (not apply?)
          (text-result (assoc base
                              :applied? false
                              :preview? true
                              :new-content (:new-content planned)
                              :hint "Preview only. Repeat with apply? true to delete these lines."))

          :else
          (let [result (write-source path scope' (fg/content-hash source)
                                     (:new-content planned))]
            (if-let [refusal (:error result)]
              (error-result refusal {:command "delete-comment" :file path
                                     :reason :comment/write-refused})
              (text-result (assoc base
                                  :applied? true
                                  :write-mode (:write-mode result))))))))))
