;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.edn-ops
  "Handler for `codebase-map edn-edit` — comment/format-preserving read + edit
   of .edn config files (deps.edn, bb.edn, tests.edn). Thin MCP boundary over
   `hive-carto.carto-editing.edn-file`.

   Ops (`edn-op`):
     raw        — return literal file text (whole file, or :start-line/:end-line
                  region). The .edn read that carto otherwise lacks.
     get        — parsed value at :key-path (whole file when omitted).
     assoc-in   — set :key-path to the edn value in :new-body (creates
                  intermediate maps); preview? shows the new text without writing.
                  Multi-line :new-body is re-indented to the column it lands at.
                  The value at :key-path is replaced wholesale — formatting and
                  comments are preserved everywhere except inside it.
     dissoc-in  — remove the value at :key-path; preview? shows the new text.

   :key-path segments are edn-read (\":aliases\" -> :aliases, \"foo/bar\" ->
   symbol) so JSON callers can address keyword/symbol map keys."
  (:require [clojure.string :as str]
            [clojure.java.io :as io]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-int]]
            [hive-carto.carto-editing.edn-file :as edn-file]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-dsl.result :as r]))

(defn- write-edn!
  "Replace `path` with `new-text`, computed from `original`, holding the
   file's carto lock and only while the file still holds `original`. Returns
   nil when written, or the refusal message when another edit got there
   first."
  [path original new-text]
  (try
    (fg/guarded-write! path new-text (fg/content-hash original))
    nil
    (catch clojure.lang.ExceptionInfo e
      (if (fg/conflict-error? e) (ex-message e) (throw e)))))

(defn- absolute-file
  [scope file]
  (let [f (io/file file)]
    (if (.isAbsolute f)
      file
      (.getAbsolutePath (io/file (config/scope->project-dir scope) file)))))

(defn- parse-region
  [start-line end-line]
  (let [s (coerce-int start-line)
        e (coerce-int end-line)]
    (when (and s e (<= s e)) [s e])))

(defn- coerce-op
  "Normalise :edn-op (or legacy :op) to a keyword op; default :raw."
  [edn-op op]
  (let [v (some-> (or edn-op op) name str/lower-case)]
    (get {"raw" :raw "get" :get "assoc-in" :assoc-in "dissoc-in" :dissoc-in}
         v :raw)))

(defn handle-edn-edit
  "Read/edit an .edn config file. Params:
     :file       absolute (or scope-relative) path to a .edn file (required)
     :edn-op     :raw (default) | :get | :assoc-in | :dissoc-in
     :key-path   vector of raw path segments (edn-read)
     :new-body   edn source of the value (assoc-in)
     :preview?   true → return the new text without writing (assoc-in/dissoc-in)
     :scope      project scope (relative-path resolution)
     :start-line :end-line  region for :raw"
  [{:keys [file edn-op op key-path new-body preview? scope start-line end-line]}]
  (if (str/blank? file)
    (error-result "Provide 'file' — a path to a .edn file (deps.edn/bb.edn/tests.edn)")
    (let [scope' (config/resolve-scope-or-pwd scope)
          path   (absolute-file scope' file)
          op'    (coerce-op edn-op op)]
      (if-not (.exists (io/file path))
        (error-result (str "No file at " path))
        (let [text     (r/rescue nil (slurp path))
              original text]
          (if (nil? text)
            (error-result (str "Could not read " path))
            (case op'
              :raw
              (text-result {:command "edn-edit" :edn-op "raw" :file path
                            :text (edn-file/read-region text (parse-region start-line end-line))})

              :get
              (let [{:keys [value error]} (edn-file/get-in-edn text key-path)]
                (if error
                  (error-result error)
                  (text-result {:command "edn-edit" :edn-op "get" :file path
                                :key-path key-path :value value})))

              :assoc-in
              (let [{:keys [text error]} (edn-file/assoc-in-edn text key-path new-body)]
                (if error
                  (error-result error)
                  (if-let [refusal (when-not preview? (write-edn! path original text))]
                    (error-result refusal)
                    (text-result {:command "edn-edit" :edn-op "assoc-in" :file path
                                  :key-path key-path :preview? (boolean preview?)
                                  :written? (not (boolean preview?)) :text text}))))

              :dissoc-in
              (let [{:keys [text error]} (edn-file/dissoc-in-edn text key-path)]
                (if error
                  (error-result error)
                  (if-let [refusal (when-not preview? (write-edn! path original text))]
                    (error-result refusal)
                    (text-result {:command "edn-edit" :edn-op "dissoc-in" :file path
                                  :key-path key-path :preview? (boolean preview?)
                                  :written? (not (boolean preview?)) :text text})))))))))))
