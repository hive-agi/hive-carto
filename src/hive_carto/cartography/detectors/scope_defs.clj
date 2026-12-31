;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.scope-defs
  "One definition of \"the defs a scope DEFINES\".

   A detector that enumerates a project asks the index for every entry in the
   scope. The index holds more than the project's own code: the namespaces it
   merely depends on are indexed under the same project-id, arriving either
   with no :file at all or with a file under the dependency cache. They are
   not the project's code and cannot be reasoned about as if they were —
   nothing in the scope can make `clojure.core/binding` reachable, so a
   reachability pass reports it dead.

   The foreign set is roughly CONSTANT in size, so its share grows as the
   project shrinks: 8.8% of a large repo, 87% of a ten-file one. That is why
   this went unnoticed — on the repos it was tried against it looked like
   ordinary noise.

   Kept rows are those whose file lies under one of the scope's own source
   roots. The counts ride on the metadata: a filter that drops most of its
   input has to say so, or an enumeration that collapsed reads as a small
   codebase."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.search-paths :as sp]
            [hive-dsl.result :refer [rescue]]))

(def ^:private enumerate-limit
  "Row cap for a whole-scope enumeration. Matches the limit the detectors
   used before they shared this."
  5000)

(defn- under-roots?
  "True when `file` sits beneath one of `roots`."
  [file roots]
  (boolean
   (when file
     (let [f (str file)]
       (some #(str/starts-with? f (str %)) roots)))))

(def ^:private declaration-form-types
  "Form types that DECLARE something about a var rather than define a callable
   one, and so are never a call target. Closed set; `project-defs` drops every
   member."
  #{"ns" "=>"})

(defn project-defs
  "Every def `scope` DEFINES, as carto-search rows.

   Drops three classes the index holds but a reachability pass cannot reason
   about: entries belonging to depended-on namespaces (see ns docstring),
   entries whose form type is a DECLARATION rather than a definition
   (`declaration-form-types`), and entries no one wrote — vars a macro emitted
   (`:macro-generated?`), such as a defrecord's `->X`/`map->X` constructors or
   a defprotocol's method vars.

   `opts` merge into the carto-search params, with one exception:
   `:form-types` is a SET of form-type strings that restricts the result to
   those types (nil or empty = no restriction). It is consumed here rather
   than forwarded because carto-search filters on one exact `:form-type` tag
   while a detector declares a set — that mismatch is why detectors declared a
   footprint and then enumerated everything.

   Returns a vector carrying metadata {:scanned :kept :excluded-foreign
   :excluded-decls :excluded-generated :excluded-form-type :roots}; when the
   scope's roots cannot be resolved the filter degrades to \"has a file at
   all\" and :roots is empty."
  ([scope] (project-defs scope nil))
  ([scope opts]
   (let [form-types (:form-types opts)
         raw   (rescue [] (cq/carto-search (merge {:ns-pattern ""
                                                   :code-only? true
                                                   :scope      scope
                                                   :limit      enumerate-limit}
                                                  (dissoc opts :form-types))))
         roots (:paths (sp/resolve-search-paths {:scope scope}))
         own?  (if (seq roots)
                 #(under-roots? (:file %) roots)
                 #(some? (:file %)))
         owned (filterv own? raw)
         decl? #(contains? declaration-form-types (some-> (:type %) str))
         defined (filterv (complement decl?) owned)
         kept  (filterv (complement :macro-generated?) defined)
         typed (if (seq form-types)
                 (filterv #(contains? form-types (some-> (:type %) str)) kept)
                 kept)]
     (with-meta typed
       {:scanned            (count raw)
        :kept               (count typed)
        :excluded-foreign   (- (count raw) (count owned))
        :excluded-decls     (- (count owned) (count defined))
        :excluded-generated (- (count defined) (count kept))
        :excluded-form-type (- (count kept) (count typed))
        :roots              (vec roots)}))))
