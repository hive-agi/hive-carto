;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.attached-schema
  "Function-schema satellites attached to a defn, for schema-aware refactoring.

   A `(m/=> foo [:=> ...])` or `(s/fdef foo ...)` form is a satellite of
   `foo`, bound to it by its SUBJECT SYMBOL (the 2nd child) — never by
   textual adjacency — and that subject may name a var in ANOTHER namespace
   (`alias/f`, `other.ns/f`). Carto's outline gives these forms no name of
   their own, so move/rename/extract are otherwise blind to them.

   The satellite VOCABULARY itself lives in `hive-shape.parse.schema`: this ns
   is carto's projection of it, keeping the names its call sites already use
   and adding the require-reconciliation and name-census helpers that only
   carto needs.

   API (all pure, operate on source strings):
     schema-node-info — classify one zipper form as a schema satellite
     all-schemas      — every satellite, each carrying :subject-qn and :link
     attached-schemas — satellites in `source` bound to a subject
     schema-require   — libspec a target ns needs to compile a schema form
     strip-schemas    — remove satellites for given subjects from `source`
     ns-requires      — libspec maps of `source`'s ns form
     require-conflict — why a needed libspec cannot be added
     defined-names / declared-names / source-ns — the file's own name census"
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [rewrite-clj.zip :as z]
            [hive-shape.parse :as sparse]
            [hive-shape.parse.schema :as pschema]))

(defn schema-node-info
  "See hive-shape.parse.schema/satellite-info.

   `:subject` is the NAME part alone; a qualified spelling additionally carries
   its `:qualifier` and the verbatim `:written` form, so the two halves never
   have to be re-split downstream.

   A delegating defn, not a def-alias: the owner's reload must reach callers
   (the var-seam gate)."
  [& args]
  (apply pschema/satellite-info args))

(defn- top-level-locs
  "Seq of top-level form zippers in `source` (whitespace/comments skipped).
   Empty on nil, blank, or unparseable source."
  [source]
  (when (and (string? source) (not (str/blank? source)))
    (when-let [z0 (rescue nil (z/of-string source {:track-position? true}))]
      (->> z0 (iterate z/right) (take-while some?)))))

(defn attached-schemas
  "Function-schema satellites in `source` bound to `subject`, in source order.

   A bare `subject` matches satellites that resolve into the source's own
   namespace; a qualified `subject` matches the resolved `:subject-qn`, which
   is what finds a satellite written `alias/f` from the callers that know only
   `other.ns/f`. Association is by SUBJECT SYMBOL, never adjacency."
  [source subject]
  (pschema/attached-satellites source subject))

(defn schema-require
  "See hive-shape.parse.schema/satellite-require: the libspec a target ns needs
   in order to compile a satellite.

   A delegating defn, not a def-alias, so the owner's reload reaches callers."
  [& args]
  (apply pschema/satellite-require args))

(defn ns-requires
  "Libspec maps {:ns :as? :refer?} from EVERY :require clause of `source`'s ns
   form, prefix lists expanded, or [] on absence / parse failure.

   Keys whose value is nil are absent, so a bare require is {:ns n} alone.
   The libspec vocabulary is hive-shape.parse/extract-ns-declaration, which
   THROWS on unreadable source — the rescue is load-bearing, not decorative."
  [source]
  (rescue []
    (into []
          (map #(into {} (remove (comp nil? val)) %))
          (:requires (sparse/extract-ns-declaration source)))))

(defn require-conflict
  "Reason keyword when libspec `needed` ({:ns :as?/:refer?}) cannot be satisfied
   against `existing` (seq of libspec maps) without breaking compilation:
   :alias-mismatch  ns present but the needed alias/refer is absent;
   :alias-collision needed alias already bound to a different ns;
   nil              satisfiable (already present, or cleanly addable)."
  [existing needed]
  (let [{:keys [ns as refer]} needed
        same-ns (filter #(= ns (:ns %)) existing)]
    (cond
      (seq same-ns)
      (cond
        as    (when-not (some #(= as (:as %)) same-ns) :alias-mismatch)
        refer (when-not (some (fn [s] (every? (set (:refer s)) refer)) same-ns) :alias-mismatch)
        :else nil)
      (and as (some #(= as (:as %)) existing)) :alias-collision
      :else nil)))

(defn rewrite-schema-alias
  "Rewrite only qualified symbol tokens in a satellite, preserving strings,
   comments, keywords and layout. The caller must first establish that `old`
   names the same library as `new` in the destination namespace."
  [text old new]
  (loop [loc (z/of-string text)]
    (if (z/end? loc)
      (z/root-string loc)
      (let [token (when (= :token (z/tag loc)) (rescue nil (z/sexpr loc)))]
        (recur (z/next
                (if (and (symbol? token) (= old (namespace token)))
                  (z/replace loc (symbol new (name token)))
                  loc)))))))

(defn reconcile-schema
  "Choose a safe libspec and satellite text against the target's requires.
   Only a unique existing alias for the SAME library is rewritable. A missing
   :refer, competing aliases, or an alias owned by another library remains a
   conflict; no guessed require mutation is allowed."
  [existing schema]
  (let [needed (schema-require schema)
        reason (require-conflict existing needed)
        same (filter #(= (:ns needed) (:ns %)) existing)
        aliases (distinct (keep :as same))
        alias (first aliases)]
    (cond
      (nil? reason) {:schema schema :require needed}
      (and (= reason :alias-mismatch)
           (:as needed)
           (= 1 (count aliases))
           (not-any? #(and (= alias (:as %)) (not= (:ns needed) (:ns %))) existing))
      {:schema (-> schema
                   (update :text rewrite-schema-alias (:as needed) alias)
                   (assoc :head-alias alias))
       :require (assoc needed :as alias)}
      :else {:conflict {:require needed :reason reason}})))

(defn strip-schemas
  "Remove every function-schema satellite of `source` bound to a member of
   `subjects` (bare names or qualified names). Returns the updated source,
   unchanged when none match."
  [source subjects]
  (pschema/strip-satellites source subjects))

(defn all-schemas
  "Every function-schema satellite in `source`, in source order (all subjects).

   Each satellite is resolved against the source's OWN ns form, so it carries
   the `:subject-qn` it names and the `:link` that reached it — a satellite
   whose subject is written `alias/f` or `other.ns/f` therefore reports the qn
   of the var in that other namespace, not a fabricated same-file one.

   Same answer as `pschema/linked-satellites`, but cheaper on the common case.
   A satellite's head symbol is spelled `=>` or `fdef` in the text, so a source
   holding neither has none and is not parsed. The ns form is parsed only when
   at least one satellite was found."
  [source]
  (if (and (string? source)
           (or (str/includes? source "=>") (str/includes? source "fdef")))
    (let [sats (pschema/satellites source)]
      (if (empty? sats)
        []
        (let [ctx (pschema/ns-context source)]
          (mapv #(merge % (pschema/resolve-subject ctx %)) sats))))
    []))

(defn defined-names
  "Set of top-level def-like names in `source` — the NAME child of any
   `(defXxx NAME ...)` form. Lets a caller check whether a schema's subject
   is defined in its own file (guards against index-staleness false orphans)."
  [source]
  (into #{}
        (keep (fn [loc]
                (when (= :list (z/tag loc))
                  (let [h (rescue nil (z/sexpr (z/down loc)))]
                    (when (and (symbol? h) (str/starts-with? (name h) "def"))
                      (let [nm (rescue nil (z/sexpr (z/right (z/down loc))))]
                        (when (symbol? nm) (name nm))))))))
        (top-level-locs source)))

(defn declared-names
  "Set of names bound by a top-level `(declare a b c)` in `source`.

   Complements `defined-names`, which cannot see them: it gates on a `def`-
   prefixed head and `declare` fails that test. A declared name still interns
   a var, so it shadows a same-named :refer."
  [source]
  (into #{}
        (mapcat (fn [loc]
                  (when (= :list (z/tag loc))
                    (let [h (rescue nil (z/sexpr (z/down loc)))]
                      (when (= 'declare h)
                        (->> (rescue nil (z/sexpr loc))
                             rest
                             (filter symbol?)
                             (map name)))))))
        (top-level-locs source)))

(defn source-ns
  "The namespace name (string) from `source`'s `(ns ...)` form, or nil."
  [source]
  (sparse/source-ns source))