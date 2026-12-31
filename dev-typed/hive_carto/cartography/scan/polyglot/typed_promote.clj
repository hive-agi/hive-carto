(ns ^:typed.clojure hive-carto.cartography.scan.polyglot.typed-promote
  "Typed tier for the polyglot promoters: aliases PROJECTED from the malli value
   objects in polyglot.schema + scan.tags, annotations over the pure promoters,
   and type-checked exemplars composing them.

   Check: clojure -M:typed -e \"(require 'typed.clojure)(typed.clojure/check-ns-clj 'hive-carto.cartography.scan.polyglot.typed-promote)\""
  (:require [typed.clojure :as t]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.scan.tags :as tags]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; Projections of polyglot.schema. `form-kinds` is a CLOSED set, so it projects
;; to a union of keyword singletons; `:lang` is an OPEN set and projects to
;; t/Kw — the same cardinality distinction the malli side makes.
(t/defalias LangKind
  (t/U ':function ':method ':class ':interface ':type ':variable
       ':constant ':module ':section ':route ':other))

(t/defalias LangRelation (t/U ':calls ':imports ':defines ':contains))

(t/defalias CartoRelation (t/U ':depends-on ':contains ':implements))

(t/defalias LangForm
  (t/HMap :mandatory {:name t/Str :qn t/Str :kind LangKind :file t/Str
                      :line (t/U nil t/AnyInteger) :private? t/Bool}
          :optional  {:provider-qn (t/U nil t/Str)
                      :end-line (t/U nil t/AnyInteger)
                      :test? t/Bool
                      :docstring (t/U nil t/Str)}))

(t/defalias LangOutline
  (t/HMap :mandatory {:file t/Str :module t/Str :lang t/Kw
                      :forms (t/Vec LangForm)}))

(t/defalias CartoEntry
  (t/HMap :mandatory {:type t/Str :content t/Str
                      :tags (t/Vec t/Str) :duration t/Str}))

(t/defalias EntryInput
  (t/HMap :mandatory {:module t/Str :lang t/Kw :form LangForm}))

;; Projection of scan.tags/EntryTagInput.
(t/defalias EntryTagInput
  (t/HMap :mandatory {:ns-name t/Str :qualified t/Str
                      :form-type t/Str :vis t/Str}
          :optional  {:lang (t/U nil t/Kw)
                      :file (t/U nil t/Str)
                      :line (t/U nil t/AnyInteger)
                      :end-line (t/U nil t/AnyInteger)}))

;; Annotations over the pure surface. Each mirrors the m/=> contract on the
;; same var — malli checks it at call time, this checks it at compile time.
(t/ann hive-carto.cartography.scan.polyglot.promote/parse-int
       [t/Any :-> (t/U nil t/AnyInteger)])
(t/ann hive-carto.cartography.scan.polyglot.promote/truthy? [t/Any :-> t/Bool])
(t/ann hive-carto.cartography.scan.polyglot.promote/relativize
       [(t/U nil t/Str) t/Str :-> t/Str])
(t/ann hive-carto.cartography.scan.polyglot.promote/path->module [t/Str :-> t/Str])
(t/ann hive-carto.cartography.scan.polyglot.promote/path->lang [t/Str :-> t/Kw])
(t/ann hive-carto.cartography.scan.polyglot.promote/form->content [LangForm :-> t/Str])
(t/ann hive-carto.cartography.scan.polyglot.promote/form-file-tag [LangForm :-> t/Str])
(t/ann hive-carto.cartography.scan.polyglot.promote/form->entry [EntryInput :-> CartoEntry])
(t/ann hive-carto.cartography.scan.polyglot.promote/outline->entries
       [LangOutline :-> (t/Map t/Str CartoEntry)])
(t/ann hive-carto.cartography.scan.tags/entry-tags [EntryTagInput :-> (t/Vec t/Str)])

(t/ann typed-module-address [t/Str t/Str :-> t/Str])
(defn typed-module-address
  "Type-checked exemplar: an absolute path relativized against a root and
   folded into a carto module address, Str Str -> Str."
  [root path]
  (promote/path->module (promote/relativize root path)))

(t/ann typed-entry-content [EntryInput :-> t/Str])
(defn typed-entry-content
  "Type-checked exemplar: the embeddable rendering carried by a form's entry.
   Reading :content off the result proves the entry is an HMap with that key."
  [input]
  (:content (promote/form->entry input)))

(t/ann typed-form-tags [t/Str t/Kw LangForm :-> (t/Vec t/Str)])
(defn typed-form-tags
  "Type-checked exemplar: a form's carto tags, taken from the ONE tag
   vocabulary rather than assembled here."
  [module lang form]
  (tags/entry-tags {:ns-name   module
                    :qualified (:qn form)
                    :form-type (name (:kind form))
                    :vis       (if (:private? form) "private" "public")
                    :lang      lang
                    :file      (promote/form-file-tag form)
                    :line      (:line form)
                    :end-line  (:end-line form)}))
