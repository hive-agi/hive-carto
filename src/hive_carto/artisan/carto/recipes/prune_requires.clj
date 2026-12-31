;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.prune-requires
  "Recipe: prune-requires — removes unused requires from a file by
   scanning form-bodies for actual alias + bare-symbol usage.

   Pure — reads via bridges, produces patch data only."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.plan.ns-refs :as ns-refs]
            [hive-dsl.result :refer [rescue]]
            [hive-spi.log.ports :as log]
            [hive-carto.structural :as structural]
            [hive-shape.validate :as validate]))

(defn- collect-used-aliases
  "Scan `content` for every namespace-alias usage (the `alias` in
   `alias/symbol` patterns) via AST traversal.

   AST migration: same primitive as
   `ns-refs/extract-ns-refs` minus the core/clj/cljs exclusion list. Walks the
   parsed forms and collects the `namespace` part of every qualified
   symbol token — keywords (`::kw/thing`, `:other/kw`) are not symbols
   and are excluded automatically. Behavior pinned by
   `regex_characterization_test/collect-used-aliases-*`."
  [content]
  (if (str/blank? content)
    #{}
    (rescue #{}
      (->> (ns-refs/ns-tokens content)
                 (keep (fn [v] (when (and (symbol? v) (namespace v)) (namespace v))))
                 (into #{})))))

(defn- collect-used-bare-symbols
  "Scan `content` for every bare symbol token via AST traversal.
   Used to detect `:refer` usage.

   AST migration: walks parsed forms
   and collects symbol names. For namespace-qualified symbols (`db/save!`)
   only the namespace part is kept (matching the regex-era contract:
   the alias before `/` was captured but the callee after was not).
   Keyword tokens (`:keyword`, `::namespaced`) are not symbols and are
   excluded. Behavior pinned by
   `regex_characterization_test/collect-used-bare-symbols-*`."
  [content]
  (if (str/blank? content)
    #{}
    (rescue #{}
      (->> (ns-refs/ns-tokens content)
                 (keep (fn [v]
                         (cond
                           (and (symbol? v) (namespace v)) (namespace v)
                           (symbol? v)                     (name v)
                           :else                           nil)))
                 (into #{})))))

(defn- require-used?
  "Check if a require entry {:ns :as :refer} is used in the file body.
   A require is considered used (kept) when:
   - it is bare (no :as, no :refer) — cannot be proven unused (side-effect load
     or fully-qualified usage), so never prune;
   - its :as alias appears as alias/symbol;
   - its namespace appears fully-qualified as ns/symbol (with or without alias);
   - any of its :refer symbols appears as a bare symbol.

   `used-bare-syms` MUST exclude the ns form: `:refer [foo]` puts foo in the
   token set, so scanning the whole file makes every refer self-justifying and
   no refer-only require is ever pruned."
  [req-entry used-aliases used-bare-syms]
  (let [alias  (:as req-entry)
        refers (:refer req-entry)
        ns-str (some-> (:ns req-entry) str)]
    (or
     (and (nil? alias) (empty? refers))
     (and alias (contains? used-aliases alias))
     (and ns-str (contains? used-aliases ns-str))
     (and (seq refers)
          (some #(contains? used-bare-syms (str %)) refers)))))

;; =============================================================================
;; Imports
;; =============================================================================

(defn import-classes
  "Fully-qualified class names declared by the `:import` clauses of one ns form.

   `ns-form-src` is the SOURCE TEXT of a single `(ns ...)` form. Every written
   shape is expanded by `hive-shape.validate/ns-form-specs`: a grouped vector
   `[java.time LocalDate Instant]`, a grouped list `(java.time LocalDate
   Instant)`, and a bare qualified class `java.io.File`.

   Returns a sorted vec of distinct FQ names as STRINGS (`ns-form-specs` yields
   symbols) — empty when `ns-form-src` is nil, is not a readable ns form, or
   declares no imports."
  [ns-form-src]
  (->> (:import (validate/ns-form-specs (str ns-form-src)))
       (map str)
       sort
       vec))

(defn- body-tokens
  "Symbol-name tokens in `content` with the ns form REMOVED.

   The ns form names every imported class, so scanning the whole file would
   report every import as used. Trailing-dot constructor forms (`Duration.`)
   are normalised to the bare class name."
  [content ns-form-str]
  (let [body (if (and ns-form-str (str/includes? content ns-form-str))
               (str/replace-first content ns-form-str "")
               content)]
    (into #{}
          (map (fn [t] (if (str/ends-with? t ".") (subs t 0 (dec (count t))) t)))
          (collect-used-bare-symbols body))))

(defn import-used?
  "True when `fq-class` is referenced by the file body.

   Kept when the SIMPLE name appears (bare, type-hinted, `Class/staticCall`
   or `Class.` construction) or when the fully-qualified name does. Both
   spellings count, and an unparseable entry counts as used: an import that
   is wrongly removed does not compile, so this errs toward keeping."
  [fq-class tokens]
  (let [simple (subs fq-class (inc (or (str/last-index-of fq-class ".") -1)))]
    (boolean (or (contains? tokens simple)
                 (contains? tokens fq-class)
                 (str/blank? simple)))))

;; =============================================================================
;; Composite: prune-requires
;; =============================================================================

(defn prune-requires
  "Build a CartoPatch that removes unused requires AND unused :import
   classes from a file.

   Pure analysis — reads the ns declaration through the hive-carto.structural
   seam, produces patch DATA.

   Params:
     :file  — absolute file path
     :scope — project scope (default \"hive-mcp\")

   Returns CartoPatch (may be empty-patch if nothing to prune)
   or {:error str}.

   Strategy:
   1. Read the ns declaration via hive-carto.structural, and expand the ns
      form's :import clauses to FQ class names via `import-classes`
   2. Collect the namespace-qualified and bare symbols used in the file body
   3. Keep a require whose alias, namespace or :refer symbol appears; keep an
      import whose simple or fully-qualified class name appears
   4. Emit :patch/remove-require / :patch/remove-import for the rest

   Bare-symbol scanning excludes the ns form, which names every :refer symbol
   and every imported class and would otherwise mark them all used. Alias
   scanning reads the whole file: the ns form contributes only bare symbols,
   never the qualified ones an alias match needs."
  [{:keys [file]}]
  (cond
    (str/blank? file)
    {:error "prune-requires: :file is required"}

    (not (str/ends-with? file ".clj"))
    {:error (str "prune-requires: expected .clj file, got: " file)}

    (not (.exists (java.io.File. ^String file)))
    {:error (str "prune-requires: file not found: " file)}

    :else
    (let [ns-decl (or (structural/ns-declaration {:file file})
                      {:error "no :IStructural provider registered"})]
      (if (:error ns-decl)
        {:error (str "prune-requires: " (:error ns-decl))}
        (let [requires (:requires ns-decl)
              imports  (:imports ns-decl)]
          (if (and (empty? requires) (empty? imports))
            (do (log/debug "prune-requires: no requires or imports in" file)
                patch/empty-patch)
            (let [content        (slurp file)
                  ns-form-str    (:form-str (structural/extract-form
                                             {:file file :name (str (:ns-name ns-decl))}))
                  used-aliases   (collect-used-aliases content)
                  body-syms      (body-tokens content ns-form-str)
                  unused-reqs    (remove #(require-used? % used-aliases body-syms)
                                         requires)
                  unused-imports (->> (import-classes ns-form-str)
                                      (remove #(import-used? % body-syms)))
                  ops (concat
                       (map (fn [req]
                              (patch/carto-patch :patch/remove-require
                                                 {:file file :ns (:ns req)}))
                            unused-reqs)
                       (map (fn [cls]
                              (patch/carto-patch :patch/remove-import
                                                 {:file file :class cls}))
                            unused-imports))]
              (if (empty? ops)
                (do (log/debug "prune-requires: all requires and imports used in" file)
                    patch/empty-patch)
                (do (log/info "prune-requires:" (count unused-reqs) "unused requires"
                              (mapv :ns unused-reqs) "and" (count unused-imports)
                              "unused imports" (vec unused-imports) "in" file)
                    (apply patch/concat-patch ops))))))))))
