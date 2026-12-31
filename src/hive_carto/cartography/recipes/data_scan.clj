;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.data-scan
  "Pure interpreter for data-defined recipes (M1.3-followup of EPIC
   20260430013944-45c4acca). Translates a recipe entry's
   `{:match :rewrite :guard}` triple into hit-maps with the same shape
   as code-defined recipes' `:scan-fn` results.

   ## Shape

   Recipe entry (data-defined):

       {:name    \"port-direct-time-to-ttrack\"
        :match   '(java.lang.System/currentTimeMillis)
        :rewrite '(ttrack/now-ms)
        :guard   {:ns-not-in #{\"hive-ttrack.core\"}}}

   Interpreter input: the recipe entry + `{:file \"src/foo.clj\"}`.

   Interpreter output (one map per match site):

       [{:file         \"src/foo.clj\"
         :line         42
         :col          17
         :old-body-str \"(java.lang.System/currentTimeMillis)\"
         :suggestion   {:new-body \"(ttrack/now-ms)\"
                        :pattern  '(java.lang.System/currentTimeMillis)
                        :template '(ttrack/now-ms)}}]

   ## Pure core

   `scan-source` takes a source string + spec, walks the parse tree via
   `rewrite-clj.zip/postwalk`, and emits a hit per `match-pattern` hit.
   No IO, no fs reads, no globs. The IO wrapper `scan-file` is a thin
   `slurp + scan-source` shim used by `recipes.core/run-recipe`."
  (:require [hive-dsl.result :as r]
            [hive-carto.carto-editing.rewrite :as rewrite]
            [hive-carto.cartography.structural-search :as ss]
            [rewrite-clj.zip :as z]
            [hive-spi.log.ports :as log]))

;; ============================================================================
;; Pure — recipe entry → rewrite-engine spec
;; ============================================================================

(defn entry->spec
  "Translate a recipe entry's `{:match :rewrite :guard}` into the
   rewrite-engine spec shape `{:where {:pattern :guard} :to}`."
  [entry]
  {:where (cond-> {:pattern (:match entry)}
            (:guard entry) (assoc :guard (:guard entry)))
   :to    (:rewrite entry)})

;; ============================================================================
;; Pure — source-level scan (no IO)
;; ============================================================================

(defn- suggestion
  "The suggestion for one hit: the rendered :new-body, nil without a template,
   or nil plus :refused {:reason :message} when the template refused the site."
  [pattern to-form bindings]
  (let [base {:pattern pattern :template to-form}]
    (if (nil? to-form)
      (assoc base :new-body nil)
      (try
        (assoc base :new-body (rewrite/substitute-template to-form bindings))
        (catch Exception e
          (assoc base
                 :new-body nil
                 :refused {:reason  (or (:reason (ex-data e)) :rewrite/invalid-template)
                           :message (ex-message e)}))))))

(defn scan-source
  "Pure: walk `source-str`, return a vec of hit-maps for every site where
   the spec's `:where :pattern` matches a sub-tree.

   `spec` shape: `{:where {:pattern P :guard G} :to T}` — same as
   `carto-editing.rewrite/rewrite-source` consumes, and matched the same way:
   STRICT containers, so a list pattern never matches a vector or a `#()`.
   `P` and `T` are pattern DATA, as a recipe entry carries them; a string in
   them is a string literal. A fn literal is spelled `(?reader-fn …)` (what
   `pattern-source/parse-source-pattern` makes of `#(…)`), and the
   template decides the suggested container.

   When `:where :guard` is present and the source's namespace fails
   the guard, returns `[]` (whole-file skip).

   On parse failure: returns `[]` (matches `rewrite-source` resilience).
   A template the engine refuses for a site (a capture whose `#()`
   placeholder would escape its fn literal, a missing capture) leaves that
   hit's `:new-body` nil and names why under `:suggestion :refused`.

   Optional `:file` keyword arg threads a path through to each hit-map
   so callers can avoid post-processing.

   No IO. Safe to property-test against generated source strings."
  [source-str spec & {:keys [file]}]
  (let [{:keys [pattern guard]} (:where spec)
        to-form (:to spec)]
    (cond
      (nil? pattern)
      []

      (and guard (not (rewrite/file-passes-guard? source-str guard)))
      []

      :else
      (or
       (r/rescue
        []
        (let [hits   (atom [])
              root   (z/of-string* source-str {:track-position? true})
              strict {:strict-containers? true}]
          (z/postwalk
           root
           (fn [zloc] (some? (ss/match-pattern pattern zloc strict)))
           (fn [zloc]
             (let [m          (ss/match-pattern pattern zloc strict)
                   [line col] (z/position zloc)]
               (swap! hits conj
                      (cond-> {:line         line
                               :col          col
                               :old-body-str (z/string zloc)
                               :suggestion   (suggestion pattern to-form (:bindings m))}
                        file (assoc :file file))))
             ;; Visitor must return a zloc — we don't replace, just collect.
             zloc))
          @hits))
       []))))

;; ============================================================================
;; IO — file → hit-vec  (thin wrapper for run-recipe dispatch)
;; ============================================================================

(defn scan-file
  "Read `file`, run `scan-source` against the registered recipe `entry`.

   `params` must contain `:file`. Returns a vec of hit-maps, or
   `{:error str}` when the file is unreadable.

   Used by `cartography.recipes.core/run-recipe` to dispatch entries
   that carry `:match` rather than `:scan-fn`."
  [entry {:keys [file] :as _params}]
  (cond
    (nil? file)
    {:error "data-recipe scan-file: missing :file param"}

    (nil? (:match entry))
    {:error "data-recipe scan-file: entry has no :match pattern"}

    :else
    (let [spec (entry->spec entry)
          src  (r/rescue nil (slurp file))]
      (if (some? src)
        (scan-source src spec :file file)
        (do (log/debug "data-recipe scan-file: unreadable file" file)
            {:error (str "Unreadable file: " file)})))))
