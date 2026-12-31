;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.transform
  "Handler for `carto transform` — apply a vendored clojure-lsp rewrite-clj
   micro-refactor at a cursor position.

   The pure transform + edit-splice live in
   `hive-carto.carto-editing.lsp-transforms`; this handler is the IO shell:
   read the file, run the transform, splice the edits, write (or preview), and
   fire the carto :file/write event so the KG re-indexes without a manual sync."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.lsp-transforms :as lt]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result]]
            [hive-carto.carto-editing.write-seam :as write-seam]))

(declare dispatch-write-event!)

(defn handle-carto-transform
  "Apply a rewrite-clj micro-refactor at a cursor position in `:file`.

   Params:
     :file        str  — absolute path (required)
     :line :col   int  — 1-indexed cursor position (aliases: :target-line
                         :target-col, already advertised on the code tool)
     :transform   str  — thread-first | thread-last | thread-first-all |
                         thread-last-all | unwind-thread |
                         unwind-all | cycle-if |
                         drag-forward | drag-backward | cycle-coll
     :preview?    bool — compute the edit but do not write (default false)

   Returns {:command \"carto_transform\" :file :transform :count
            (:preview | :applied?)} or an error."
  [{:keys [file transform preview?] :as params}]
  (let [line (or (:line params) (:target-line params))
        col  (or (:col params) (:target-col params))]
    (cond
      (str/blank? file)
      (error-result "carto transform: provide :file (absolute path)")

      (not (and (number? line) (number? col)))
      (error-result "carto transform: provide :line and :col (1-indexed cursor position)")

      (str/blank? (str transform))
      (error-result (str "carto transform: provide :transform — one of " (lt/transform-names)))

      (nil? (get lt/registry (keyword transform)))
      (error-result (str "carto transform: unknown :transform " (pr-str transform)
                         " — available: " (lt/transform-names)))

      :else
      (let [read (try {:source (slurp file)} (catch Exception e {:error (ex-message e)}))]
        (if-let [err (:error read)]
          (error-result (str "carto transform: cannot read " file " — " err))
          (let [source (:source read)
                edits  (lt/edits-at source (long line) (long col) transform)]
            (if (empty? edits)
              (error-result (str "carto transform: " transform " not applicable at "
                                 file ":" line ":" col
                                 " — point :line/:col at the form to transform"))
              (let [new-source (lt/apply-edits source edits)]
                (if preview?
                  (text-result {:command   "carto_transform"
                                :file      file
                                :transform transform
                                :count     (count edits)
                                :applied?  false
                                :preview   new-source})
                  ;; Written under the file's carto lock, and only while the file
                  ;; still holds the source the edits were computed from.
                  (if-let [refusal (try (fg/guarded-write! file new-source (fg/content-hash source))
                                        nil
                                        (catch clojure.lang.ExceptionInfo e
                                          (if (fg/conflict-error? e) (ex-message e) (throw e))))]
                    (error-result (str "carto transform: " refusal))
                    (do
                      (dispatch-write-event! file :carto-transform)
                      (text-result {:command   "carto_transform"
                                    :file      file
                                    :transform transform
                                    :count     (count edits)
                                    :applied?  true}))))))))))))

(defn- dispatch-write-event!
  "Fire-and-forget :file/write dispatch so the carto-propagate interceptor
   re-indexes the changed file. The dispatch fn passes through
   `write-seam/ensured` first, so a :file/write handler a hot reload dropped
   is re-registered before the event fires. Best-effort — any resolution
   failure is swallowed; the write already happened."
  [file requester]
  (when-let [dispatch (write-seam/ensured
                       (try (requiring-resolve 'hive.events/dispatch-sync)
                            (catch Throwable _no-event-core nil)))]
    (try (dispatch [:file/write {:path file :requester requester}])
         (catch Throwable _best-effort-reindex nil))))
