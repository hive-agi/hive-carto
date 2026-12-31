;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.contracts-test
  "Schema-derived coverage for the polyglot surface — the free half.

   Two mechanisms, one source. Every fn in the surface carries an `m/=>`
   function schema written from the value objects in `polyglot.schema` and
   `scan.tags`; this namespace turns those same schemas into tests twice over:

     INSTRUMENTATION  a :once fixture instruments the eight polyglot
                      namespaces, so every call made by every test in this ns
                      is checked against its declared contract. A contract that
                      lies fails here rather than reading as documentation.

     SYNTHESIS        hive-schemas.test derives the conformance, relation and
                      mutation facets from :in/:out. Nothing below states a
                      shape by hand — tighten a schema and these tighten with
                      it; loosen one and the mutation facet stops finding
                      mutants and says so.

   `:mutation` is on exactly where the output shape is closed enough to mutate:
   LangForm, CartoEdge and PolyglotReport. It is off for the string, tag-vector
   and map-of outputs, whose schemas yield no mutants — the guard facet would
   fail loud rather than quietly pass.

   Generators are constrained only where an unconstrained one would make the
   property VACUOUS: a random provider row carries no allowlisted label and a
   random id-map resolves no edge endpoint, so both would test that nil is nil."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is use-fixtures]]
            [malli.instrument :as mi]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.scan.polyglot.schema :as schema]
            [malli.core :as m]
            [hive-carto.cartography.scan.polyglot.index :as index]))

(def ^:private contract-nses
  '[hive-carto.cartography.scan.tags
    hive-carto.cartography.scan.polyglot.schema
    hive-carto.cartography.scan.polyglot.ports
    hive-carto.cartography.scan.polyglot.promote
    hive-carto.cartography.scan.polyglot.cbm
    hive-carto.cartography.scan.polyglot.pipeline
    hive-carto.cartography.scan.polyglot.index
    hive-carto.cartography.handlers.polyglot])

(defn- load-audited-namespaces!
  "LOAD every namespace this suite audits, failing loudly if one will not load.

   `malli.core/function-schemas` records a function schema only when the
   DECLARING namespace has been loaded. Sampling it therefore asserts ambient
   load state, not contract presence: `every-polyglot-ns-declares-contracts`
   passed or failed on whether something else had already required
   `handlers.polyglot`, which is deliberately NOT on this namespace's require
   list. A standalone run failed at that ns while the same suite inside the
   full run passed — one test, two verdicts, no code difference. Loading the
   audited set here turns the assertion back into one about contract presence,
   which is what the test name claims, and makes the verdict order-independent.

   Instrumentation needs this too, and for the same reason: `mi/instrument!`
   applies a function schema only to a namespace already loaded, so an
   unloaded audited ns was silently UN-instrumented while the fixture claimed
   the whole surface was enforced.

   Deliberately NOT wrapped in try/catch: a namespace that will not load is a
   broken contract surface, and swallowing that would turn the failure green —
   the exact dishonesty this suite exists to catch. `require` is idempotent, so
   calling this repeatedly costs a map lookup."
  []
  (doseq [n contract-nses]
    (require n))
  nil)

(defn- with-instrumented-contracts
  "Enforce every polyglot `m/=>` for the duration of this namespace, then put
   the vars back — instrumentation is global, so it is not left on."
  [run]
  (load-audited-namespaces!)
  (let [filters {:filters [(apply mi/-filter-ns contract-nses)]}]
    (mi/instrument! filters)
    (try (run) (finally (mi/unstrument! filters)))))

(use-fixtures :once with-instrumented-contracts)

;; =============================================================================
;; Generators — constrained ONLY to keep a property from being vacuous
;; =============================================================================

(def RealisticNodeRow
  "A provider node row that is actually a definition: an allowlisted label and
   a non-blank name/path. The unconstrained NodeRow (`[:map-of :string :any]`)
   would make `row->form` return nil for every generated case."
  [:map
   ["label"    (into [:enum] (keys (:label->kind cbm/row-spec)))]
   ["name"     [:re #"[a-zA-Z_][a-zA-Z0-9_]{0,12}"]]
   ["qn"       [:re #"[a-z]+(\.[a-z]+){0,3}"]]
   ["file"     [:re #"(src/)?[a-z]{1,8}\.(py|go|ts|rs)"]]
   ["line"     [:re #"[0-9]{1,4}"]]
   ["end_line" [:re #"[0-9]{1,4}"]]
   ["exported" [:enum "true" "false"]]
   ["test"     [:enum "true" "false"]]
   ["doc"      [:re #"[a-z ]{0,30}"]]])

(def ResolvableEdgeArgs
  "`lang-edge->carto-edge` args whose id-map actually resolves the edge. A
   generated `[:map-of :string :string]` shares no key with a generated
   LangEdge, so every case would resolve to nil and no mutant would be caught."
  [:cat {:gen/fmap (fn [[provider _ edge]]
                     (let [to   (if (= (:from edge) (:to edge))
                                  (str (:to edge) "~b")
                                  (:to edge))
                           edge (assoc edge :to to)]
                       [provider {(:from edge) "id-a" to "id-b"} edge]))}
   :keyword
   [:map-of :string :string]
   schema/LangEdge])

(def GeneratedDeps
  "IndexDeps whose seams are GENERATED functions rather than `ifn?`. malli
   generates a value for a `:=>` schema, so the boundary runs end to end
   without a store and without a hand-written stub."
  [:map
   [:embed-fn       [:=> [:cat :any] [:map-of :string :string]]]
   [:write-edges-fn [:=> [:cat :any] [:map
                                      [:committed [:int {:min 0}]]
                                      [:requested [:int {:min 0}]]]]]])

;; LangOutline nests a sequence of forms and PolyglotScan nests a sequence of
;; those plus an entry map, so an unbounded generator grows multiplicatively and
;; exhausts the heap before it finds anything. These bound the GENERATED SIZE
;; only: each is a subtype of the production schema, so a value conforming here
;; conforms there, and the property still runs against the real shape.
(def BoundedOutline
  [:map
   [:file :string]
   [:module :string]
   [:lang :keyword]
   [:forms [:sequential {:max 4} schema/LangForm]]])

(def BoundedOutlines [:sequential {:max 3} BoundedOutline])

(def BoundedScan
  [:map
   [:provider [:maybe :keyword]]
   [:outlines BoundedOutlines]
   [:entries [:map-of {:max 4} :string schema/CartoEntry]]
   [:edges [:sequential {:max 4} schema/LangEdge]]
   [:languages [:set {:max 3} :keyword]]
   [:warnings {:optional true} [:sequential {:max 2} :string]]])

;; =============================================================================
;; The tag vocabulary
;; =============================================================================

;; THEOREM: entry-tags is total over EntryTagInput and every tag it emits is
;; DERIVED — the mandatory five from the address and visibility, the optional
;; three present exactly when their context was supplied. A caller with no path
;; gets no `file:`/`line:` tag rather than a tag naming nil.
(hst/deftrifecta-from-schema tags-derive-from-input
  hive-carto.cartography.scan.tags/entry-tags
  {:in  tags/EntryTagInput
   :out tags/Tags
   :rel (fn [in out]
          (let [t (set out)]
            (and
             (contains? t "carto")
             (contains? t (str "ns:" (:ns-name in)))
             (contains? t (str "form:" (:form-type in)))
             (contains? t (str "vis:" (:vis in)))
             (contains? t (str "qn:" (:qualified in)))
             (contains? t (str "name:" (last (str/split (:qualified in) #"/"))))
             (= (some? (:lang in)) (contains? t (str "lang:" (some-> (:lang in) name))))
             (= (string? (:file in)) (contains? t (str "file:" (:file in))))
             (= (integer? (:line in)) (contains? t (str "line:" (:line in)))))))
   :mutation false
   :num-tests 200})

;; =============================================================================
;; Provider rows -> forms
;; =============================================================================

;; THEOREM: row->form is total over an allowlisted provider row, and the carto
;; address it produces is DERIVED from the path and name rather than taken from
;; the provider — `<module>/<name>`, where the module is the relativized path
;; with separators folded to dots. This is a mutation surface: LangForm is
;; closed, so a dropped or mistyped key is caught.
(hst/deftrifecta-from-schema form-derives-from-node-row
  hive-carto.cartography.scan.polyglot.promote/row->form
  {:in  [:cat [:any {:gen/elements [cbm/row-spec]}] [:= ""] RealisticNodeRow]
   :out [:maybe schema/LangForm]
   :rel (fn [[spec root row] out]
          (let [nm   (str/trim (get row "name"))
                file (str/trim (get row "file"))
                kind (get (:label->kind spec) (get row "label"))]
            (and
             (some? out)
             (= nm (:name out))
             (= kind (:kind out))
             (= (promote/relativize root file) (:file out))
             (= (str (promote/path->module (:file out)) "/" nm) (:qn out))
             ;; exported=false IS carto's private — never defaulted
             (= (not= "true" (get row "exported")) (:private? out))
             (= (get row "qn") (:provider-qn out))
             (= (promote/parse-int (get row "line")) (:line out)))))
   :mutation true
   :num-tests 200})

;; =============================================================================
;; Forms -> carto entries
;; =============================================================================

;; THEOREM: form->content renders a form ADDRESSABLY — the rendering names the
;; kind, the carto address and the source location, and carries the docstring
;; only when there is one.
(hst/deftrifecta-from-schema content-renders-the-form
  hive-carto.cartography.scan.polyglot.promote/form->content
  {:in  schema/LangForm
   :out :string
   :rel (fn [{:keys [kind qn file line end-line docstring]} out]
          (and
           (str/includes? out (str "(" (name kind) " " qn ")"))
           (str/includes? out file)
           (or (not (integer? line))
               (str/includes? out (str file ":" line)))
           (or (not (and (integer? line) (integer? end-line) (> end-line line)))
               (str/includes? out (str file ":" line "-" end-line)))
           (or (empty? (str docstring))
               (str/includes? out (subs docstring 0 (min 200 (count docstring)))))))
   :mutation false
   :num-tests 200})

;; THEOREM: outlines->entries is total over a SEQUENCE of outlines and collapses
;; exactly like the single-outline case — one entry per distinct carto address,
;; equal to form->entry of the last outline+form to claim it. Two files whose
;; modules collide must not silently produce two entries at one address.
(hst/deftrifecta-from-schema entries-derive-from-outlines
  hive-carto.cartography.scan.polyglot.promote/outlines->entries
  {:in  BoundedOutlines
   :out [:map-of :string schema/CartoEntry]
   :rel (fn [in out]
          (let [last-claim (reduce
                            (fn [m {:keys [module lang forms]}]
                              (reduce (fn [m f]
                                        (assoc m (:qn f) {:module module :lang lang :form f}))
                                      m forms))
                            {} in)]
            (and
             (= (set (keys last-claim)) (set (keys out)))
             (every? (fn [[qn input]] (= (get out qn) (promote/form->entry input)))
                     last-claim))))
   :mutation false
   :num-tests 100})

;; THEOREM: provider-qn->qn indexes EVERY form that carries a provider address
;; and nothing else. A form the provider never named cannot appear, so an edge
;; endpoint can never resolve to an address carto did not derive.
(hst/deftrifecta-from-schema provider-index-is-total
  hive-carto.cartography.scan.polyglot.promote/provider-qn->qn
  {:in  BoundedOutlines
   :out [:map-of :string :string]
   :rel (fn [in out]
          (let [named (filter :provider-qn (mapcat :forms in))
                last-claim (reduce (fn [m f] (assoc m (:provider-qn f) f)) {} named)]
            (and
             (= (set (map :provider-qn named)) (set (keys out)))
             (every? (fn [[p f]] (= (:qn f) (get out p))) last-claim))))
   :mutation false
   :num-tests 100})

;; =============================================================================
;; LangEdges -> carto KG edges
;; =============================================================================

;; THEOREM: a resolvable LangEdge becomes a carto EdgeMap addressed by ENTRY
;; IDS, carrying the mapped relation, the provider's provenance tier and a
;; confidence that defaults rather than going absent. Mutation surface: CartoEdge
;; is closed, so a dropped id or a missing tier is caught.
(hst/deftrifecta-from-schema carto-edge-derives-from-lang-edge
  hive-carto.cartography.scan.polyglot.promote/lang-edge->carto-edge
  {:in  ResolvableEdgeArgs
   :out [:maybe schema/CartoEdge]
   :rel (fn [[provider qn->id edge] out]
          (and
           (some? out)
           (= (get qn->id (:from edge)) (:from out))
           (= (get qn->id (:to edge)) (:to out))
           (= (get promote/rel->carto-relation (:rel edge)) (:relation out))
           (= (keyword (str (name provider) "-static")) (:source-type out))
           ;; Read through the same tables the implementation reads. Restating
           ;; the number here would make the test a SECOND definition of the
           ;; confidence policy, and the two would drift the first time a
           ;; relation earned its own default.
           (= (or (:confidence edge)
                  (get promote/default-confidence (:rel edge))
                  promote/fallback-confidence)
              (:confidence out))
           (= (some? (:line edge)) (contains? out :line))))
   :mutation true
   :num-tests 200})

;; THEOREM: the plural promoter is exactly `keep` over the singular one — an
;; edge survives IFF both its endpoints were indexed and do not collapse onto
;; each other. This is the no-dangling-endpoint law: carto never writes an edge
;; to an id it did not create.
(hst/deftrifecta-from-schema carto-edges-keep-only-resolvable
  hive-carto.cartography.scan.polyglot.promote/lang-edges->carto-edges
  {:in  [:cat :keyword [:map-of :string :string] [:sequential {:max 6} schema/LangEdge]]
   :out [:sequential schema/CartoEdge]
   :rel (fn [[provider qn->id edges] out]
          (let [ids (set (vals qn->id))]
            (and
             (= (vec (keep #(promote/lang-edge->carto-edge provider qn->id %) edges))
                (vec out))
             (every? (fn [{:keys [from to]}]
                       (and (contains? ids from) (contains? ids to) (not= from to)))
                     out))))
   :mutation false
   :num-tests 200})

;; =============================================================================
;; The index boundary
;; =============================================================================

;; THEOREM: the report's arithmetic is HONEST regardless of what the injected
;; store seams do. `:files`/`:forms` count what the provider found;
;; `:edges-dropped` is exactly the edges that did not survive endpoint
;; resolution; and `:provider`/`:languages`/`:warnings` pass through unchanged,
;; so a degraded scan cannot report itself as a clean one. Mutation surface:
;; PolyglotReport is closed.
(hst/deftrifecta-from-schema report-arithmetic-is-honest
  hive-carto.cartography.scan.polyglot.index/index-scan!
  {:in  [:cat GeneratedDeps BoundedScan]
   :out schema/PolyglotReport
   :rel (fn [[_deps scan] out]
          (and
           (= (:provider scan) (:provider out))
           (= (count (:outlines scan)) (:files out))
           (= (reduce + 0 (map (comp count :forms) (:outlines scan))) (:forms out))
           (= (:languages scan) (:languages out))
           (= (vec (:warnings scan)) (:warnings out))
           ;; the honesty pair: collected + dropped accounts for every edge
           (= (count (:edges scan))
              (+ (:edges-collected out) (:edges-dropped out)))))
   :mutation true
   :num-tests 50})

;; =============================================================================
;; Path derivation + scalar decoding
;; =============================================================================

;; THEOREM: path->module yields a DOTTED address — no separator survives, no
;; blank segment is emitted, and the extension is gone.
(hst/deftrifecta-from-schema module-derives-from-path
  hive-carto.cartography.scan.polyglot.promote/path->module
  {:in  [:re #"(/?[a-z_]{1,8}){1,4}(\.(py|go|ts|rs))?"]
   :out :string
   :rel (fn [_in out]
          (and (not (str/includes? out "/"))
               (not (str/includes? out "\\"))
               (not-any? str/blank? (remove #{""} (str/split out #"\.")))))
   :mutation false
   :num-tests 200})

;; THEOREM: parse-int is TOTAL over strings — never throws, and answers non-nil
;; exactly for a trimmed decimal integer.
(hst/deftrifecta-from-schema int-decoding-is-total
  hive-carto.cartography.scan.polyglot.promote/parse-int
  {:in  :string
   :out [:maybe :int]
   :rel (fn [in out]
          (if (re-matches #"-?\d+" (str/trim in))
            (= out (parse-long (str/trim in)))
            (nil? out)))
   :mutation false
   :num-tests 200})

;; =============================================================================
;; What a schema cannot state
;; =============================================================================

(deftest every-polyglot-ns-declares-contracts
  (testing "each namespace in the surface registers malli function schemas"
    (let [registered (set (map str (keys (malli.core/function-schemas))))]
      (doseq [n contract-nses]
        (is (contains? registered (str n))
            (str n " registers no m/=> contract"))))))

(deftest instrumentation-is-live-in-this-namespace
  (testing "the fixture actually enforces contracts, so a green run means something"
    (is (thrown? Exception (promote/path->module 42))
        "an instrumented contract must reject a non-string path")))
