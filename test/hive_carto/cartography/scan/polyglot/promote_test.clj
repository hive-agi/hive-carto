;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.promote-test
  "Trifecta for the polyglot promoters — the pure half of non-Clojure scanning.

   The property + mutation facets are SYNTHESIZED from the malli schemas by
   hive-schemas.test: EntryInput -> CartoEntry for `form->entry` (which carries
   the mutation facet, CartoEntry being a closed enough shape to mutate), and
   LangOutline -> entry map for `outline->entries`. The schema is the single
   source — tighten EntryInput/CartoEntry/LangOutline and this tightens with
   it.

   Hand-written below only what a schema cannot state:
     - the LABEL ALLOWLIST: a provider emits File/Folder/Project/Branch rows
       that are not definitions, and they must not become carto entries
     - `is_exported` inversion: exported=false IS carto's `vis:private`
     - EDGE ENDPOINT RESOLUTION: a call into a language builtin has no indexed
       endpoint and must be DROPPED, not written with a dangling id
     - the relation mapping (:calls/:imports -> carto :depends-on) and the
       `<provider>-static` provenance tier, both contracts rather than shapes
     - self-edge rejection, which carto's own call-edge collector also enforces

   Regression anchor: a Python fixture indexes 24 provider nodes, of which only
   4 are definitions — Folder/File/Project/Branch rows plus 11 `builtins.*`
   rows addressed at the pseudo-path `<python-builtins>` make up the rest. An
   allowlist that defaulted unknown labels to :other, or a filter that trusted
   the path to exist, would have indexed all 24 as carto forms."
  (:require [clojure.string]
            [clojure.test :refer [deftest testing is]]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.scan.polyglot.schema :as schema]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]))

(def spec cbm/row-spec)

(defn- node-row
  [label nm qn file line & {:keys [exported end-line doc]
                            :or   {exported "true" end-line "0" doc ""}}]
  {"label" label "name" nm "qn" qn "file" file "line" line
   "end_line" end-line "exported" exported "test" "false" "doc" doc})

;; THEOREM: form->entry is total over EntryInput — every carto entry is a
;; well-formed snippet whose tags are carto's own vocabulary, carrying the
;; outline's module + language and the form's address, visibility and location.
;; This is the mutation surface: CartoEntry is a closed enough shape for
;; hive-schemas.test to synthesize mutants from.
(hst/deftrifecta-from-schema entry-derives-from-form
  hive-carto.cartography.scan.polyglot.promote/form->entry
  {:in       schema/EntryInput
   :out      schema/CartoEntry
   :rel      (fn [in out]
               (let [{:keys [module lang form]} in
                     tags (set (:tags out))]
                 (and
                  (= "snippet" (:type out))
                  (= "long" (:duration out))
                  (contains? tags "carto")
                  (contains? tags (str "ns:" module))
                  (contains? tags (str "qn:" (:qn form)))
                  (contains? tags (str "lang:" (name lang)))
                  (contains? tags (str "form:" (name (:kind form))))
                  ;; visibility is DERIVED from the form, never defaulted
                  (contains? tags (if (:private? form) "vis:private" "vis:public"))
                  ;; the location tag appears exactly when the line is known
                  (= (some? (:line form))
                     (contains? tags (str "line:" (:line form))))
                  ;; the content is addressable: it names the form and its file
                  (clojure.string/includes? (:content out) (:qn form))
                  (clojure.string/includes? (:content out) (:file form)))))
   :mutation true
   :num-tests 200})

;; THEOREM: outline->entries is total over LangOutline — exactly one entry per
;; DISTINCT form address, each equal to form->entry of the LAST form claiming
;; that address, matching scan.collect/forms->entries' last-write-wins.
;; :mutation is off here: a [:map-of ...] output yields no schema mutants —
;; the mutation facet lives on form->entry above.
(hst/deftrifecta-from-schema entries-derive-from-outline
  hive-carto.cartography.scan.polyglot.promote/outline->entries
  {:in       schema/LangOutline
   :out      [:map-of :string schema/CartoEntry]
   :rel      (fn [in out]
               (let [{:keys [module lang forms]} in
                     last-by-qn (reduce (fn [m f] (assoc m (:qn f) f)) {} forms)]
                 (and
                  (= (set (keys last-by-qn)) (set (keys out)))
                  (every? schema/valid-entry? (vals out))
                  (every? (fn [[qn f]]
                            (= (get out qn)
                               (promote/form->entry {:module module :lang lang :form f})))
                          last-by-qn))))
   :mutation false
   :num-tests 200})

(deftest label-allowlist-rejects-non-definitions
  (testing "only allowlisted provider labels become carto forms"
    (let [rows [(node-row "Function" "greet" "p.src.app.main.greet" "src/app/main.py" "3")
                (node-row "File" "main.py" "p.src.app.main.__file__" "src/app/main.py" "0")
                (node-row "Folder" "app" "p.src.app" "src/app" "0")
                (node-row "Project" "p" "p" "{}" "0")
                (node-row "Branch" "working-tree" "p.__branch__.working-tree" "{}" "0")]
          outlines (promote/rows->outlines spec "" promote/path->lang rows)]
      (is (= 1 (count outlines)))
      (is (= ["src.app.main/greet"] (mapv :qn (:forms (first outlines)))))))

  (testing "an unknown label is dropped, never defaulted to :other"
    (let [rows [(node-row "Wormhole" "x" "p.x" "src/a.py" "1")]]
      (is (empty? (promote/rows->outlines spec "" promote/path->lang rows))))))

(deftest exported-false-is-carto-private
  (let [rows [(node-row "Function" "_helper" "p.m._helper" "src/m.py" "7" :exported "false")
              (node-row "Function" "pub" "p.m.pub" "src/m.py" "9" :exported "true")]
        forms (:forms (first (promote/rows->outlines spec "" promote/path->lang rows)))
        by-name (into {} (map (juxt :name identity)) forms)]
    (is (true? (:private? (get by-name "_helper"))))
    (is (false? (:private? (get by-name "pub"))))))

(deftest module-and-language-come-from-the-path
  (is (= "src.app.main" (promote/path->module "src/app/main.py")))
  (is (= "src.app.main" (promote/path->module "src\\app\\main.py")))
  (is (= :py (promote/path->lang "src/app/main.py")))
  (is (= :ts (promote/path->lang "web/index.ts")))
  (is (= :unknown (promote/path->lang "Makefile")))
  (testing "an absolute root is stripped before the module is derived"
    (is (= "app.main" (promote/path->module (promote/relativize "/repo" "/repo/app/main.py"))))))

(deftest edges-resolve-or-are-dropped
  (let [rows     [(node-row "Function" "main" "p.m.main" "src/m.py" "10")
                  (node-row "Function" "greet" "p.m.greet" "src/m.py" "3")]
        outlines (promote/rows->outlines spec "" promote/path->lang rows)
        pqn      (promote/provider-qn->qn outlines)
        edge     (fn [from to line conf] {"a.qualified_name" from "b.qualified_name" to
                                          "c.line" line "c.confidence" conf :rel :calls})]
    (testing "both endpoints indexed -> one LangEdge"
      (let [es (promote/rows->edges spec pqn [(edge "p.m.main" "p.m.greet" "11" "0.95")])]
        (is (= [{:from "src.m/main" :to "src.m/greet" :rel :calls :line 11 :confidence 0.95}] es))
        (is (every? schema/valid-edge? es))))

    (testing "a call into a language builtin has no indexed endpoint -> dropped"
      (is (empty? (promote/rows->edges spec pqn [(edge "p.m.main" "builtins.print" "11" "0.92")]))))

    (testing "a self-edge is rejected, as in carto's own call-edge collector"
      (is (empty? (promote/rows->edges spec pqn [(edge "p.m.main" "p.m.main" "11" "0.95")]))))))

(deftest carto-edges-carry-relation-and-provenance
  (let [edges  [{:from "a/x" :to "b/y" :rel :calls :line 4 :confidence 0.95}
                {:from "a/x" :to "b/z" :rel :imports}]
        qn->id {"a/x" "id-1" "b/y" "id-2" "b/z" "id-3"}
        out    (promote/lang-edges->carto-edges :cbm qn->id edges)]
    (is (= [{:from "id-1" :to "id-2" :relation :depends-on
             :source-type :cbm-static :confidence 0.95 :line 4}
            {:from "id-1" :to "id-3" :relation :depends-on
             :source-type :cbm-static :confidence 0.8}]
           out))
    (testing "an endpoint carto never indexed is dropped, not written dangling"
      (is (empty? (promote/lang-edges->carto-edges :cbm {"a/x" "id-1"} edges))))))

(deftest provider-scalars-are-decoded-not-assumed
  (testing "the provider sends every scalar as a string"
    (is (= 42 (promote/parse-int "42")))
    (is (nil? (promote/parse-int "")))
    (is (nil? (promote/parse-int "not-a-number")))
    (is (= 0.9 (promote/parse-num "0.9")))
    (is (true? (promote/truthy? "true")))
    (is (false? (promote/truthy? "false")))
    (is (false? (promote/truthy? "")))))

(deftest the-file-tag-is-absolute-while-the-joinable-path-stays-relative
  (testing "a provider path relative to the root is absolutized for the file: tag"
    (let [rows     [(node-row "Function" "greet" "p.src.app.main.greet" "src/app/main.py" "3")]
          outline  (first (promote/rows->outlines spec "/repo" promote/path->lang rows))
          form     (first (:forms outline))
          entry    (promote/form->entry {:module (:module outline) :lang :py :form form})
          tags     (set (:tags entry))]
      (is (= "src/app/main.py" (:file form))
          "the joinable path stays relative — module derivation and alias-qns key on it")
      (is (= "/repo/src/app/main.py" (:abs-file form)))
      (is (contains? tags "file:/repo/src/app/main.py")
          "the file: tag must be openable without knowing the scope root")
      (is (contains? tags "ns:src.app.main"))
      (is (clojure.string/includes? (:content entry) "src/app/main.py")
          "content keeps the relative path — a machine-independent embedding")))

  (testing "an already-absolute provider path is not joined twice"
    (let [rows    [(node-row "Function" "greet" "p.greet" "/repo/app/main.py" "3")]
          outline (first (promote/rows->outlines spec "/repo" promote/path->lang rows))
          form    (first (:forms outline))]
      (is (= "app/main.py" (:file form)))
      (is (= "/repo/app/main.py" (:abs-file form)))))

  (testing "no root — nothing to absolutize against, and no path is invented"
    (let [rows    [(node-row "Function" "greet" "p.greet" "src/m.py" "3")]
          outline (first (promote/rows->outlines spec "" promote/path->lang rows))
          form    (first (:forms outline))
          tags    (set (:tags (promote/form->entry {:module (:module outline)
                                                    :lang :py :form form})))]
      (is (nil? (:abs-file form)))
      (is (contains? tags "file:src/m.py"))))

  (testing "a fileless kind gets no absolute path — __route__ is not a directory entry"
    (let [rows    [(node-row "Route" "GET /health" "p.route.health" "" "0")]
          outline (first (promote/rows->outlines spec "/repo" promote/path->lang rows))
          form    (first (:forms outline))
          tags    (set (:tags (promote/form->entry {:module (:module outline)
                                                    :lang :unknown :form form})))]
      (is (= "__route__" (:file form)))
      (is (nil? (:abs-file form)))
      (is (contains? tags "file:__route__")))))
