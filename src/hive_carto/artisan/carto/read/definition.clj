;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.definition
  "carto-definition read tool: resolve qn -> file:line:col + content +
   docstring + staleness."
  (:require [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.carto-editing.protocols :as cp]
            [hive-shape.parse.meta :as pmeta]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-shape.parse.address :as form-address]
            [hive-shape.fs.ops :as fs-ops]))

(defn- count-callers-safe
  "Count incoming :depends-on edges for entry-ids. Returns int. No budget
   wrapper — this is already inside a gated thunk. Accepts a collection
   to tolerate duplicate-snippet fan-out from legacy dedup regressions."
  ([ids] (count-callers-safe ids nil))
  ([ids scope]
   (let [ids-vec (edges/normalize-ids ids)]
     (if (seq ids-vec)
       (let [by-id    (or (edges/batch-get-edges-to ids-vec scope) {})
             incoming (edges/union-edges by-id ids-vec)]
         (count (filter (edges/relation-pred :depends-on) incoming)))
       0))))

(defn- extract-docstring
  "Pull a docstring out of a top-level def-form snippet via AST traversal.

   Parses `content` with rewrite-clj, locates the leading `def*` symbol, and
   delegates to `pmeta/extract-docstring` for the position-2 string check.
   Returns nil when content is unparseable, not a def-form, or has no
   docstring slot.

   Replaces the prior regex implementation; behavior is pinned by
   `regex_characterization_test/extract-docstring-*`."
  [content]
  (when (and (string? content) (seq content))
    (rescue nil
      (let [zloc (z/of-string content)]
              (when (and zloc (= :list (z/tag zloc)))
                (let [op-zloc (z/down zloc)]
                  (when (and op-zloc
                             (symbol? (z/sexpr op-zloc))
                             (str/starts-with? (name (z/sexpr op-zloc)) "def"))
                    (pmeta/extract-docstring op-zloc))))))))

(def elision-marker
  "What the index snippet writes in place of a body it dropped.

   Emitted by hive-knowledge.basic-tools.compression: a form whose body spans
   more than one line keeps its signature and loses the body. Single-line
   forms survive whole, which is why an index-backed reader looks alive on
   `defmulti` and is stone dead on anything with a real body."
  "; ... implementation")

(defn body-elided?
  "True when `content` is a snippet whose body was dropped for the elision
   marker rather than kept verbatim."
  [content]
  (boolean (and (string? content) (str/includes? content elision-marker))))

(defn- compute-staleness
  "Beta-distribution staleness score. Mirrors interceptors/compute-staleness-score."
  [entry]
  (let [alpha (or (:staleness-alpha entry) 1)
        beta  (or (:staleness-beta entry) 1)]
    (double (/ alpha (+ alpha beta)))))

(defn- addressed-definition
  [requested file]
  (if (str/blank? file)
    (cerr/attach-result
     []
     (cerr/carto-err :carto/no-carto
                     {:address requested
                      :hint "A structural FormAddress requires :file."}))
    (try
      (let [source (slurp file)]
        (if-let [resolved (form-address/resolve-address file source requested)]
          (let [syntax (get-in resolved [:address :syntax])
                row {:qn nil
                     :address (form-address/primary-address-string
                               (:address resolved))
                     :addresses (form-address/address-strings
                                 (:address resolved))
                     :file file
                     :line (:line syntax)
                     :col (:col syntax)
                     :end-line (:end-line syntax)
                     :end-col (:end-col syntax)
                     :content (:body-str resolved)
                     :content-source :file
                     :docstring (extract-docstring (:body-str resolved))
                     :caller-count 0
                     :staleness 0.0
                     :mode :structural}]
            (cerr/attach-result
             [row]
             (cerr/carto-ok {:address requested :found? true})))
          (cerr/attach-result
           []
           (cerr/carto-err :carto/no-carto
                           {:address requested
                            :file file
                            :hint "Address not found or fingerprint is stale."}))))
      (catch Exception e
        (cerr/attach-result
         []
         (cerr/carto-err :carto/no-carto
                         {:address requested
                          :file file
                          :error (ex-message e)}))))))

(defn carto-definition
  "Resolve a semantic qn or any hive-shape FormAddress to definition data.

   Structural addresses require :file and return source-local content/position
   with zero graph callers. Semantic qns retain the indexed resolver path.

   :content is NOT uniformly source text. Every row carries :content-source
   saying which it is — :file (verbatim, slurped) or :index (a COMPRESSED
   snippet whose multi-line bodies are replaced by `; ... implementation`).
   Parsing a body, or measuring its size, off an :index row is a silent wrong
   answer; call `carto-source` for verbatim text instead.

   :end-line is the form's last line, or nil when the path that answered could
   not establish one. It is never inferred from :line."
  [{:keys [qn address file scope]}]
  (let [project-id scope
        requested (or address
                      (when (form-address/parse-structural-id qn)
                        qn))]
    (resolve/run-budgeted
     :carto-definition
     (fn []
       (if requested
         (addressed-definition requested file)
         (if-let [resolved (cp/resolve-qn resolve/default-resolver qn project-id)]
           (let [snippet   (:snippet resolved)
                 loc       (or (:location resolved) {})
                 entry-id  (:entry-id resolved)
                 entry-ids (or (:entry-ids resolved) [entry-id])
                 content   (or (:content snippet) (:form-text loc))
                 row       {:qn            qn
                            :entry-id      entry-id
                            :file          (:file loc)
                            :line          (:line loc)
                            :col           (:col loc)
                            :end-line      (:end-line loc)
                            :content       content
                            :content-source :index
                            :body-elided?  (body-elided? content)
                            :docstring     (extract-docstring content)
                            :caller-count  (count-callers-safe entry-ids project-id)
                            :staleness     (compute-staleness snippet)}]
             (cerr/attach-result
              [row]
              (cerr/carto-ok {:qn qn :found? true})))
           (cerr/attach-result
            []
            (cerr/carto-err :carto/no-carto
                            {:qn qn :project-id project-id})))))
     [])))

(defn carto-source
  "The VERBATIM source text of `qn`, read from the file on disk.

   The one definition of \"source of a qn\" for anything that parses a body or
   measures its size. `carto-definition`'s :content cannot serve: on the
   semantic-qn path it is a compressed snippet (see `body-elided?`), so a
   `case` ladder, a `:method/*` keyword or a line count taken from it is a
   silent wrong answer rather than an error.

   Resolves the file through the index when `file` is not supplied, then reads
   the form itself off disk. Returns the source string, or nil when the qn is
   unknown or the file cannot be read."
  [{:keys [qn scope file]}]
  (rescue nil
    (when-let [f (or (not-empty (str file))
                     (-> (carto-definition {:qn qn :scope scope}) first :file))]
      (let [r (fs-ops/read-form-file {:file f :qn qn})]
        (when-not (:error r)
          (:content r))))))

;; =============================================================================
;; 2. carto-callers
;; =============================================================================

