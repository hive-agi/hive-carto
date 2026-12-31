;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.read-file
  "Handler for `codebase-map read-file` — the file/region-level enriched read
   that makes carto the default way to read code. Thin MCP boundary over
   `hive-carto.carto-editing.read-file/read-file`."
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-int]]
            [hive-carto.carto-editing.read-file :as rf]
            [hive-carto.cartography.lang.tier :as lang-tier]
            [hive-carto.cartography.file-scope :as file-scope]))

(defn- absolute-file
  [scope file]
  (let [f (java.io.File. ^String file)]
    (if (.isAbsolute f)
      file
      (.getAbsolutePath (java.io.File. ^String (config/scope->project-dir scope) ^String file)))))

(defn- parse-region
  "Resolve a [start end] line region from explicit params, or nil.
   Accepts :start-line/:end-line ints (strings coerced) — region read enriches
   only the forms whose line falls in [start end]."
  [start-line end-line]
  (let [s (coerce-int start-line)
        e (coerce-int end-line)]
    (when (and s e (<= s e))
      [s e])))

(defn effective-scope
  "Select the file's project when an absolute file is supplied without :scope.
   Explicit scope always wins; relative paths remain rooted in the cwd scope.
   INFERRED is supplied by the filesystem boundary, not calculated here."
  [{:keys [scope file inferred]}]
  (if (and (str/blank? scope) (string? file)
           (.isAbsolute (java.io.File. ^String file)))
    inferred
    scope))

(defn attach-foreign-source
  "Include literal source in an enriched foreign-tier read without discarding
   its forms and relations. A missing or unreadable file cannot contribute
   stale source text. The source is already sliced to the requested region."
  [result source]
  (if (and (map? result) (not (:file-missing? result))
           (string? (:text source)))
    (assoc result :text (:text source) :line-count (:line-count source))
    result))

(def default-raw-max-lines
  "Lines a whole-file `mode=raw` read answers when the caller names no range
   and no `:max-lines`. A longer file answers its first page with
   :truncated? true and a :next range. Fleet ledger 2026-11-24: read-file was
   45% of tool-result chars and whole-file reads half of that."
  400)

(defn effective-max-lines
  "Line budget for a read: an explicit `max-lines` (strings coerced; 0 means
   unbounded), else `default-raw-max-lines` for a raw read with no region, else
   nil."
  [mode region max-lines]
  (let [explicit (coerce-int max-lines)]
    (cond
      (some? explicit)          explicit
      (and (= :raw mode)
           (nil? region))       default-raw-max-lines
      :else                     nil)))

(def default-ports
  "The production boundary collaborators of `handle-read-file`.
   :file-scope maps an absolute file to the scope that owns it (managed
   project, else git root, else its directory); it is the read side of the
   scope a write to that file is filed under.
   Each entry holds the VAR, not its fn value, so a reload of a collaborator
   takes effect through this map (the var-seam gate)."
  {:file-scope    #'file-scope/owning-scope
   :resolve-scope #'config/resolve-scope-or-pwd
   :read-file     #'rf/read-file
   :raw-source    #'rf/raw-source
   :tier-for-path #'lang-tier/tier-for-path})

(defn handle-read-file
  "File-level (and region-level) enriched read.

   Params:
     :file       absolute path to a Clojure source file (required)
     :scope      project scope (default: the scope that owns an absolute
                 :file, see `file-scope/owning-scope`; else cwd-derived)
     :mode       :auto (default) | :full | :minimal
     :start-line :end-line  optional — restrict enrichment to a line region
     :max-lines  optional — line budget of a whole-file raw read (default
                 `default-raw-max-lines`; 0 reads the whole file). A longer
                 file answers its first page, :truncated? true and :next
                 {:start-line :end-line}, the range to ask for next.

   Returns per-form summaries (callers/callees/implements/docstring/staleness),
   file-level relations (inbound/outbound grouped by ns, fan-in/out, impact
   radius), KG-neighbour memories (:full), and a 'how this file relates to the
   codebase' synthesis. Foreign source files also carry literal :text in
   enriched modes, so their original syntax and comments remain readable."
  ([params]
   (handle-read-file params default-ports))
  ([{:keys [file scope mode start-line end-line max-lines]}
    {:keys [file-scope resolve-scope read-file raw-source tier-for-path]}]
   (if (str/blank? file)
     (error-result "Provide 'file' — an absolute path to a Clojure source file")
     (let [inferred (when (.isAbsolute (java.io.File. ^String file))
                      (file-scope file))
           scope'   (resolve-scope
                     (effective-scope {:file file :scope scope :inferred inferred}))
           file'    (absolute-file scope' file)
           region   (parse-region start-line end-line)
           mode'    (rf/coerce-mode mode)
           result   (read-file {:file file' :scope scope'
                                :mode mode' :region region
                                :max-lines (effective-max-lines mode' region max-lines)})
           result   (if (and (not= mode' :raw)
                             (tier-for-path file'))
                      (attach-foreign-source result (raw-source file' region))
                      result)]
       (if (:error result)
         (error-result (:error result))
         (text-result result))))))
