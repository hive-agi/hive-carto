;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.read-file-trifecta-test
  "Trifecta tests for the file/region-level enriched read core
   (`hive-carto.carto-editing.read-file`).

   Targets the PURE pipeline (`build-read-file` + helpers) with literal,
   pre-fetched inputs — no Milvus/KG/file IO. The effectful boundary
   (`collect-inputs`, `read-file`) is exercised live in the REPL during
   development; here we lock the deterministic core.

   Coverage:
   - Unit: dedup-forms-by-qn, classify-neighbor, enrich-form,
     collect-file-relations, synthesize, forms-in-region, build-read-file
   - Property (defspec): rel-scope totality, count non-negativity,
     public+private = form-count, dedup invariant, idempotence
   - Mutations: drop an inbound edge → caller-count drops; duplicate qn →
     form-count unchanged; flip visibility → public/private shifts; region
     narrows the form set
   - Golden: a fixed 3-form file locks the full payload shape"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :refer [deftest-golden]]
            [clojure.string :as str]
            [hive-carto.carto-editing.bridges :as b]
            [hive-carto.carto-editing.read-file :as rf]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.cartography.identity :as cid]))

;; =============================================================================
;; Fixtures — snippet entries + KG edge maps (the shape collect-inputs yields)
;; =============================================================================

(defn- entry
  [id qn form-type vis line]
  {:id         id
   :project-id "demo"
   :tags       ["carto" "ns:demo.core" (str "form:" form-type)
                (str "vis:" vis) (str "qn:" qn) (str "line:" line)]})

(def ^:private f-alpha (entry "f1" "demo.core/alpha" "defn"  "public"  10))
(def ^:private f-beta  (entry "f2" "demo.core/beta"  "defn-" "private" 20))
(def ^:private f-gamma (entry "f3" "demo.core/gamma" "defn"  "public"  30))

(def ^:private forms [f-alpha f-beta f-gamma])

(defn- edge [from to rel conf]
  {:kg-edge/from from :kg-edge/to to :kg-edge/relation rel :kg-edge/confidence conf})

;; c1 (other project) -> alpha           ; external inbound
;; alpha -> beta (in-file)               ; intra-file
;; beta  -> demo.util/ext (in-project)   ; outbound in-project
;; gamma implements demo.proto/IProto    ; implements
(def ^:private incoming
  {"f1" [(edge "c1" "f1" :depends-on 0.9)]
   "f2" [(edge "f1" "f2" :depends-on 0.9)]})

(def ^:private outgoing
  {"f1" [(edge "f1" "f2" :depends-on 0.9)]
   "f2" [(edge "f2" "e1" :depends-on 0.8)]
   "f3" [(edge "f3" "p1" :implements 1.0)]})

(def ^:private id->info
  {"c1" {:qn "external.caller/foo" :scope "other-proj"}
   "e1" {:qn "demo.util/ext"       :scope "demo"}
   "p1" {:qn "demo.proto/IProto"   :scope "demo"}
   "f1" {:qn "demo.core/alpha"     :scope "demo"}
   "f2" {:qn "demo.core/beta"      :scope "demo"}
   "f3" {:qn "demo.core/gamma"     :scope "demo"}})

(def ^:private docstrings
  {"alpha" "Alpha docs." "gamma" "Gamma docs."})

(defn- build
  ([] (build {}))
  ([overrides]
   (rf/build-read-file
    (merge {:file "/x/demo/core.clj" :ns "demo.core" :scope "demo" :mode :auto
            :forms forms :incoming incoming :outgoing outgoing
            :id->info id->info :docstrings docstrings}
           overrides))))

;; =============================================================================
;; Unit — dedup-forms-by-qn
;; =============================================================================

(deftest dedup-forms-by-qn-test
  (testing "dedups by qn (latest wins), drops qn-less, sorts by line"
    (let [dup    (assoc f-alpha :id "f1-dup")
          noqn   {:id "x" :tags ["carto" "ns:demo.core"]}
          result (rf/dedup-forms-by-qn [f-gamma f-alpha dup f-beta noqn])]
      (is (= ["demo.core/alpha" "demo.core/beta" "demo.core/gamma"]
             (mapv #(rf/extract-tag "qn:" (:tags %)) result))
          "sorted by line, one entry per qn")
      (is (= "f1-dup" (:id (first result)))
          "latest entry for a qn wins"))))

(deftest dedup-prefers-the-canonically-identified-row
  ;; Identity is UUID v5 over (qn, project-id), so the SAME form indexed under an
  ;; absolute-path scope mints a different id than under the canonical short
  ;; name, and both rows survive. query-memory returns both, concatenated in
  ;; scroll order, so last-wins alone made this and `carto search` disagree
  ;; about one form's line. Measured: 90 raw entries -> 66 after dedup on
  ;; formulas/emit.clj, with safe-target resolving to 309 (disk) not 262.
  (let [qn    "acme.core/f"
        canon (str (cid/canonical-id qn "acme"))
        row   (fn [id line] {:id id
                             :project-id "acme"
                             :tags [(str "qn:" qn) (str "line:" line)]})
        line-of (fn [ds] (some-> (first ds) :tags
                                 (->> (some #(when (clojure.string/starts-with? % "line:")
                                               (subs % 5))))))]

    (testing "the canonical row wins however the rows arrive"
      (is (= "309" (line-of (rf/dedup-forms-by-qn [(row "fossil-id" 262)
                                                   (row canon 309)]))))
      (is (= "309" (line-of (rf/dedup-forms-by-qn [(row canon 309)
                                                   (row "fossil-id" 262)])))
          "a canonical incumbent is not displaced by a later fossil"))

    (testing "with NO canonical row the previous last-wins behaviour stands,
              so a qn can never vanish"
      (is (= "262" (line-of (rf/dedup-forms-by-qn [(row "fossil-a" 999)
                                                   (row "fossil-b" 262)])))))

    (testing "canonical-entry? judges against the CANONICALIZED project-id -
              a path-keyed row must not be able to vouch for itself"
      (is (true? (rf/canonical-entry? (row canon 309) qn)))
      (is (false? (rf/canonical-entry? (row "fossil-id" 262) qn)))
      (is (false? (rf/canonical-entry? {:id canon :tags []} qn))
          "no :project-id means no verdict, never a true one"))))

;; =============================================================================
;; Unit — classify-neighbor
;; =============================================================================

(deftest classify-neighbor-test
  (let [ctx {:file-qns #{"demo.core/alpha" "demo.core/beta"}
             :id->info id->info :this-scope "demo"}]
    (testing "in-file when neighbour qn is one of the file's forms"
      (is (= :in-file (:rel-scope (rf/classify-neighbor "f1" ctx)))))
    (testing "in-project when same scope but not in file"
      (is (= :in-project (:rel-scope (rf/classify-neighbor "e1" ctx)))))
    (testing "external when different scope"
      (is (= :external (:rel-scope (rf/classify-neighbor "c1" ctx)))))
    (testing "external + nil qn when unresolved"
      (let [r (rf/classify-neighbor "unknown" ctx)]
        (is (= :external (:rel-scope r)))
        (is (nil? (:qn r)))))))

;; =============================================================================
;; Unit — enrich-form
;; =============================================================================

(deftest enrich-form-test
  (testing "alpha: 1 external caller, 1 in-file callee, docstring backfilled"
    (let [m  (assoc (rf/entry->form-meta f-alpha) :docstring "Alpha docs.")
          ef (rf/enrich-form m {:incoming incoming :outgoing outgoing}
                             {:file-qns #{"demo.core/alpha" "demo.core/beta" "demo.core/gamma"}
                              :id->info id->info :this-scope "demo"}
                             :auto)]
      (is (= 1 (:caller-count ef)))
      (is (= 1 (:callee-count ef)))
      (is (= :external (-> ef :callers first :rel-scope)))
      (is (= :in-file  (-> ef :callees first :rel-scope)))
      (is (= "Alpha docs." (:docstring ef)))))
  (testing "minimal mode omits docstring"
    (let [m  (assoc (rf/entry->form-meta f-alpha) :docstring "Alpha docs.")
          ef (rf/enrich-form m {:incoming incoming :outgoing outgoing}
                             {:file-qns #{} :id->info id->info :this-scope "demo"}
                             :minimal)]
      (is (not (contains? ef :docstring))))))

;; =============================================================================
;; Unit — collect-file-relations (in-file edges excluded from file relations)
;; =============================================================================

(deftest collect-file-relations-test
  (let [out  (build)
        rel  (:relations out)]
    (testing "inbound = external caller only (in-file alpha->beta excluded)"
      (is (= 1 (:fan-in rel)))
      (is (= ["external.caller/foo"] (:impacted-callers rel))))
    (testing "outbound = in-project callee only"
      (is (= 1 (:fan-out rel)))
      (is (= [{:ns "demo.util" :count 1 :qns ["demo.util/ext"]}]
             (:outbound-callees rel))))
    (testing "implements surfaced"
      (is (= ["demo.proto/IProto"] (:implements rel))))
    (testing "impact-radius = distinct external inbound count"
      (is (= 1 (:impact-radius rel))))))

;; =============================================================================
;; Unit — synthesize + build-read-file integration
;; =============================================================================

(deftest build-read-file-test
  (let [out (build)]
    (testing "form-count + qns"
      (is (= 3 (:form-count out)))
      (is (= ["demo.core/alpha" "demo.core/beta" "demo.core/gamma"]
             (mapv :qn (:forms out)))))
    (testing "synthesis public/private split = form-count"
      (let [s (:synthesis out)]
        (is (= 2 (:public s)))
        (is (= 1 (:private s)))
        (is (= (:form-count out) (+ (:public s) (:private s))))))
    (testing "type histogram"
      (is (= {"defn" 2 "defn-" 1} (get-in out [:synthesis :type-histogram]))))
    (testing "command + scope echoed"
      (is (= "read-file" (:command out)))
      (is (= "demo" (:scope out))))))

;; =============================================================================
;; Unit — forms-in-region / region read
;; =============================================================================

(deftest region-read-test
  (testing "region narrows the form set to lines in [start end]"
    (let [out (build {:region [15 25]})]
      (is (= 1 (:form-count out)))
      (is (= ["demo.core/beta"] (mapv :qn (:forms out))))
      (is (= [15 25] (:region out))))))

;; =============================================================================
;; Property — generators
;; =============================================================================

(def ^:private gen-name (gen/elements ["a" "b" "c" "d" "e" "f"]))

(def ^:private gen-vis (gen/elements ["public" "private"]))
(def ^:private gen-ftype (gen/elements ["defn" "defn-" "def" "defmacro"]))

(def ^:private gen-entries
  "1-6 distinct-qn snippet entries in demo.core."
  (gen/let [names (gen/not-empty (gen/set gen-name {:min-elements 1 :max-elements 6}))
            vises (gen/vector gen-vis (count names))
            types (gen/vector gen-ftype (count names))]
    (vec (map-indexed
          (fn [i nm]
            (entry (str "g" i) (str "demo.core/" nm) (nth types i) (nth vises i) (* 10 (inc i))))
          (vec names)))))

(defn- gen-build [entries]
  (rf/build-read-file {:file "/x/demo/core.clj" :ns "demo.core" :scope "demo" :mode :auto
                       :forms entries :incoming {} :outgoing {}
                       :id->info {} :docstrings {}}))

;; ---------------------------------------------------------------------------
;; Invariant: form-count = distinct-qn count (dedup totality)
;; ---------------------------------------------------------------------------

(tc/defspec form-count-equals-distinct-qns 80
  (prop/for-all [entries gen-entries]
    (let [out  (gen-build entries)
          qset (set (keep #(rf/extract-tag "qn:" (:tags %)) entries))]
      (= (count qset) (:form-count out)))))

;; ---------------------------------------------------------------------------
;; Invariant: public + private = form-count
;; ---------------------------------------------------------------------------

(tc/defspec public-private-partition 80
  (prop/for-all [entries gen-entries]
    (let [out (gen-build entries)
          s   (:synthesis out)]
      (= (:form-count out) (+ (:public s) (:private s))))))

;; ---------------------------------------------------------------------------
;; Invariant: every neighbour row carries a valid rel-scope (totality)
;; ---------------------------------------------------------------------------

(def ^:private rel-scopes #{:in-file :in-project :external})

(tc/defspec rel-scope-totality 80
  (prop/for-all [entries gen-entries
                 extra   (gen/vector (gen/elements ["x1" "x2" "g0"]) 0 4)]
    (let [ids   (mapv :id entries)
          ;; random depends-on edges among form ids + external ids
          mkmap (fn [_k] (into {} (map (fn [id] [id [(edge id (rand-nth (concat ids extra ["x1"]))
                                                                 :depends-on 0.9)]])) ids))
          out   (rf/build-read-file {:file "/x/demo/core.clj" :ns "demo.core" :scope "demo" :mode :auto
                                     :forms entries :incoming (mkmap :in) :outgoing (mkmap :out)
                                     :id->info {} :docstrings {}})
          rows  (mapcat (fn [f] (concat (:callers f) (:callees f) (:implements f))) (:forms out))]
      (every? #(contains? rel-scopes (:rel-scope %)) rows))))

;; ---------------------------------------------------------------------------
;; Invariant: counts non-negative; impact-radius = count of inbound qns
;; ---------------------------------------------------------------------------

(tc/defspec relations-non-negative 80
  (prop/for-all [entries gen-entries]
    (let [out (gen-build entries)
          r   (:relations out)]
      (and (nat-int? (:fan-in r))
           (nat-int? (:fan-out r))
           (nat-int? (:impact-radius r))
           (= (:impact-radius r) (count (:impacted-callers r)))))))

;; ---------------------------------------------------------------------------
;; Invariant: build-read-file is idempotent (pure / deterministic)
;; ---------------------------------------------------------------------------

(tc/defspec build-read-file-idempotent 50
  (prop/for-all [entries gen-entries]
    (= (gen-build entries) (gen-build entries))))

;; =============================================================================
;; Mutation tests
;; =============================================================================

(deftest mutation-drop-inbound-edge
  (testing "removing alpha's inbound edge drops its caller-count + file fan-in"
    (let [base   (build)
          base-a (first (filter #(= "demo.core/alpha" (:qn %)) (:forms base)))
          muted  (build {:incoming (dissoc incoming "f1")})
          mut-a  (first (filter #(= "demo.core/alpha" (:qn %)) (:forms muted)))]
      (is (= 1 (:caller-count base-a)))
      (is (= 0 (:caller-count mut-a)))
      (is (= 0 (-> muted :relations :fan-in))
          "external caller gone -> fan-in 0"))))

(deftest mutation-duplicate-qn-no-inflation
  (testing "adding a duplicate-qn entry does NOT increase form-count"
    (let [dup   (assoc f-alpha :id "f1-dup")
          out   (build {:forms (conj forms dup)})]
      (is (= 3 (:form-count out))))))

(deftest mutation-flip-visibility
  (testing "flipping beta public->private boundary shifts public/private counts"
    (let [beta-pub (entry "f2" "demo.core/beta" "defn" "public" 20)
          out      (build {:forms [f-alpha beta-pub f-gamma]})
          s        (:synthesis out)]
      (is (= 3 (:public s)))
      (is (= 0 (:private s))))))

(deftest mutation-region-narrows
  (testing "region [25 35] keeps only gamma"
    (let [out (build {:region [25 35]})]
      (is (= ["demo.core/gamma"] (mapv :qn (:forms out)))))))

;; =============================================================================
;; collect-inputs — extra-path / :carto :source-roots recovery (effectful boundary)
;; =============================================================================

(deftest collect-inputs-recovers-extra-path-forms
  (testing "a file under an extra source-root (schemas/) whose path->ns derivation
            misses is recovered via the file: tag, adopting the indexed ns"
    (let [file    "/proj/schemas/demo/engine/schema.clj"
          indexed [{:id "s1" :project-id "demo"
                    :tags ["carto" "ns:demo.engine.schema" "form:def" "vis:public"
                           "qn:demo.engine.schema/Foo" "name:Foo"
                           (str "file:" file) "line:5"]}]]
      ;; Sanity: the pure path derivation genuinely misses this root (nil) —
      ;; the whole reason the ns: query returns nothing.
      (is (nil? (b/file-path->ns-name file)))
      (with-redefs [b/query-memory
                    (fn [tags _scope & _]
                      (if (some #(= % (str "file:" file)) tags) indexed []))
                    hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-to
                    (fn [_ _] {})
                    hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-from
                    (fn [_ _] {})]
        (let [{:keys [ns forms]} (rf/collect-inputs file "demo" :minimal)]
          (is (= "demo.engine.schema" ns)
              "ns adopted from the recovered form's ns: tag")
          (is (= ["demo.engine.schema/Foo"]
                 (mapv #(b/extract-tag "qn:" (:tags %)) forms))
              "file: tag fallback recovers the snippet-indexed forms"))))))

;; =============================================================================
;; Neighbour naming reads the neighbours, not the scope ([CARTO-SCALE-T3])
;; =============================================================================

(deftest neighbor-ids-are-the-other-ends-of-the-edges
  (let [incoming {"f1" [{:kg-edge/from "n1" :kg-edge/to "f1"}
                        {:kg-edge/from "f2" :kg-edge/to "f1"}]}
        outgoing {"f2" [{:kg-edge/from "f2" :kg-edge/to "n2"}]}]
    (is (= #{"n1" "n2"} (rf/neighbor-ids ["f1" "f2"] incoming outgoing))
        "a neighbour that is itself one of the file's forms is not a neighbour to name")))

(deftest neighbours-are-named-by-id-without-scrolling-the-scope
  (let [entries {"n1" {:id "n1" :project-id "demo" :tags ["carto" "qn:demo.a/x"]}
                 "n2" {:id "n2" :project-id "other" :tags ["carto" "qn:other.b/y"]}
                 "m1" {:id "m1" :project-id "demo" :tags ["note"]}}
        asked    (atom [])]
    (with-redefs [b/try-resolve (fn [sym]
                                  (when (= sym 'hive-carto.cartography.vectordb-facade/get-entries-by-ids)
                                    (fn [ids] (swap! asked conj ids) (keep entries ids))))
                  b/scope-bucket (fn [scope] [scope])
                  b/query-memory (fn [& _] (throw (ex-info "scope scroll must not run" {})))]
      (testing "scoped modes name only neighbours stored under the scope"
        (is (= {"n1" {:qn "demo.a/x" :scope "demo"}}
               (rf/collect-neighbor-info #{"n1" "n2" "m1"} "demo" :compact))))
      (testing ":full names cross-project neighbours too"
        (is (= {"n1" {:qn "demo.a/x" :scope "demo"}
                "n2" {:qn "other.b/y" :scope "other"}}
               (rf/collect-neighbor-info #{"n1" "n2" "m1"} "demo" :full))))
      (testing "no neighbours, no read"
        (reset! asked [])
        (is (= {} (rf/collect-neighbor-info #{} "demo" :full)))
        (is (empty? @asked)))
      (testing "only the named ids are read"
        (reset! asked [])
        (rf/collect-neighbor-info #{"n1"} "demo" :full)
        (is (= [["n1"]] @asked))))))

;; =============================================================================
;; raw-source — literal read mode (standalone comments + exact bytes visible)
;; =============================================================================

(deftest raw-source-returns-literal-text
  (let [tmp     (java.io.File/createTempFile "carto-raw" ".clj")
        content ";; a banner comment\n(ns demo.core)\n\n;; standalone comment\n(defn f [x] x)\n"]
    (spit tmp content)
    (try
      (testing "whole-file raw mode returns exact bytes incl. standalone comments"
        (let [{:keys [mode text line-count]} (rf/raw-source (.getAbsolutePath tmp) nil)]
          (is (= :raw mode))
          (is (= content text))
          (is (str/includes? text ";; standalone comment"))
          (is (= 5 line-count))))
      (testing "region slices 1-based inclusive"
        (is (= ";; standalone comment\n(defn f [x] x)"
               (:text (rf/raw-source (.getAbsolutePath tmp) [4 5])))))
      (testing "read failure yields :error, never throws"
        (is (:error (rf/raw-source "/no/such/file/xyz-carto.clj" nil))))
      (finally (.delete tmp)))))

;; =============================================================================
;; Ghost read — an indexed file deleted from disk must never read as live code
;; =============================================================================

(deftest read-file-on-a-file-deleted-from-disk
  (testing "index rows for a file absent from disk are served as a TOMBSTONE:
            ghost-flagged, :carto/file-deleted, and never fresh"
    (let [file "/proj/src/demo/gone.clj"
          rows [{:id         "gh1"
                 :project-id "demo"
                 :tags       ["carto" "ns:demo.gone" "form:defn" "vis:public"
                              "qn:demo.gone/vanished" "name:vanished"
                              (str "file:" file) "line:7"]}]]
      (is (not (.exists (java.io.File. file)))
          "fixture precondition: the indexed file is absent from disk")
      (with-redefs [b/query-memory
                    (fn [_tags _scope & _] rows)
                    hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-to
                    (fn [_ _] {})
                    hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-from
                    (fn [_ _] {})]
        (let [out (rf/read-file {:file file :scope "demo" :mode :minimal})
              res (cerr/result-of out)]
          (is (= 1 (:form-count out))
              "the index rows are still returned — the caller sees what the index holds")
          (is (true? (:index-ghost? out))
              "rows served for an absent file are flagged as ghosts")
          (is (true? (:file-missing? out))
              "the payload states the file is gone from disk")
          (is (not (false? (get-in out [:synthesis :stale?])))
              "a tombstone is NEVER reported as fresh")
          (is (true? (get-in out [:synthesis :stale?]))
              "disk-vs-index divergence is reported positively")
          (is (cerr/err? res)
              "the attached Result is an error, not ok")
          (is (= :carto/file-deleted (:error res))
              "tagged as a deleted file, not as a generic query failure")
          (is (= file (:file res))))))))

(deftest synthesis-separates-decay-from-disk-staleness
  (let [enriched [{:qn "demo.core/alpha" :visibility "public" :form-type "defn"
                   :caller-count 0 :staleness 0.9}]
        rels     {:fan-in 0 :fan-out 0 :inbound-callers [] :outbound-callees []}
        base     {:ns "demo.core" :enriched enriched :relations rels}]
    (testing "a high access-decay score sets :decay? and nothing else"
      (let [s (rf/synthesize base)]
        (is (true? (:decay? s))
            "score > 0.5 is decay, and it is reported under :decay?")
        (is (not (contains? s :stale?))
            "an existing file reports disk-vs-index as UNKNOWN, never as fresh")))
    (testing "file-missing? is the sole source of :stale?"
      (let [fresh (rf/synthesize base)
            ghost (rf/synthesize (assoc base :file-missing? true))]
        (is (true? (:stale? ghost)))
        (is (= (:decay? fresh) (:decay? ghost))
            "the decay signal is independent of disk state")
        (is (not= (:summary fresh) (:summary ghost))
            "the ghost summary reports the file's absence, the fresh one does not")
        (is (str/includes? (:summary ghost) "ABSENT FROM DISK"))
        (is (not (str/includes? (:summary fresh) "ABSENT FROM DISK")))))
    (testing "build-read-file stamps the ghost flags from :file-missing?"
      (let [live  (build)
            ghost (build {:file-missing? true})]
        (is (not (contains? live :index-ghost?)))
        (is (not (contains? live :file-missing?)))
        (is (true? (:index-ghost? ghost))
            "3 index rows for an absent file are a ghost")
        (is (true? (:file-missing? ghost)))
        (is (true? (get-in ghost [:synthesis :stale?])))
        (is (false? (get-in live [:synthesis :decay?]))
            "the renamed access-decay key survives the pure assembler")))))

;; =============================================================================
;; Golden — fixed 3-form file locks the full payload shape
;; =============================================================================

(deftest-golden read-file-3-form
  "test/golden/carto-editing/read-file-3-form.edn"
  (let [out (build)]
    {:command    (:command out)
     :ns         (:ns out)
     :form-count (:form-count out)
     :forms      (mapv #(select-keys % [:qn :line :form-type :visibility
                                        :caller-count :callee-count
                                        :callers :callees :implements
                                        :staleness :docstring])
                       (:forms out))
     :relations  (:relations out)
     :synthesis  (:synthesis out)}))
