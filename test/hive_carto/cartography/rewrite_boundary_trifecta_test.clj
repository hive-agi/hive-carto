;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.rewrite-boundary-trifecta-test
  "Trifectas over the rewrite boundaries this branch changed: the MCP handler
   (self-reference and site refusals merged into one refusal, parse errors),
   the per-file planner (refusals carry :qn, :skip-qns exempts a form), the
   plan (a refused-only file stays in :file-results) and structural-search's
   parse refusal. Fixtures live at fixed paths under the tmp dir so goldens
   name the same files on every run; every case is a preview or a refusal,
   so nothing is written."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.rewrite :as rewrite]
            [hive-carto.cartography.handlers.common :refer [error-result text-result]]
            [hive-carto.cartography.handlers.rewrite :as handler]
            [hive-carto.cartography.handlers.structural :as structural]
            [hive-carto.cartography.pattern-source :as ps]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.walk :as walk]
            [hive-carto.test-support.law-property :as law]
            [hive-test.mutation :as mut]
            [hive-carto.carto-editing.read-back :as read-back]
            [hive-dsl.result :as r]
            [hive-carto.cartography.structural-search :as ss]
            [rewrite-clj.zip :as z]))

(def ^:private fixture-dir
  "Fixed fixture root, so file paths in goldens are stable."
  (str (io/file (System/getProperty "java.io.tmpdir") "carto-rewrite-boundary")))

(defn- fixture!
  "Write `source` to `<fixture-dir>/<dir>/<name>.clj`; return its path."
  [dir file-name source]
  (let [f (io/file fixture-dir dir (str file-name ".clj"))]
    (io/make-parents f)
    (spit f source)
    (.getPath f)))

(defn- relative
  "`text` with the fixture root replaced by `<fixtures>`."
  [text]
  (str/replace (str text) fixture-dir "<fixtures>"))

(defn- reply
  "An MCP text reply as data, fixture paths relativised in every string."
  [{:keys [text]}]
  (walk/postwalk #(if (string? %) (relative %) %)
                 (json/read-str text :key-fn keyword)))

(def ^:private mixed-file
  "A self-referencing target and, for the same spec, a refused site: the
   quoted template's `%` capture would escape outside any #()."
  (fixture! "mixed" "mixed"
            (str "(ns fixture.mixed)\n\n"
                 "(def ^:dynamic *eval-fn* (fn [code] (old-eval code)))\n\n"
                 "(def template '(old-eval %))\n")))

(def ^:private refused-only-file
  (fixture! "plan" "refused_only"
            "(ns fixture.refused-only)\n\n(defn bad [c] (filter #(= (:a %) (:id %)) c))\n"))

(def ^:private hit-file
  (fixture! "plan" "hit"
            "(ns fixture.hit)\n\n(defn good [c] (filter #(= 7 (:id %)) c))\n"))

(def ^:private quiet-file
  (fixture! "plan" "quiet" "(ns fixture.quiet)\n\n(defn quiet [] 1)\n"))

(def ^:private dup-file
  "A map whose :b -> :a rewrite yields a duplicate key: read-back refuses it."
  (fixture! "dup" "dup" "(ns fixture.dup)\n\n(def m {:a 1 :b 2})\n"))

(def ^:private skip-file
  (fixture! "skip" "skip"
            (str "(ns fixture.skip)\n\n"
                 "(defn bad [] (filter #(= (:a %) (:id %)) c1))\n\n"
                 "(defn good [] (filter #(= 7 (:id %)) c2))\n")))

(def ^:private get-by-spec
  {:where {:pattern (ps/parse-source-pattern "(filter #(= ?k (:id %)) ?coll)")}
   :to    '(get-by ?coll ?k)})

;; =============================================================================
;; handlers.rewrite/handle-rewrite
;; =============================================================================

(def ^:private gen-handler-params
  "[params]: a preview rewrite of `(f ?x)` over a fresh file of generated `(f N)`
   sites, to a template that is readable for every N (`(g ?x)`) or one that
   makes a duplicate set element exactly when N is 1 (`#{?x 1}`)."
  (gen/fmap (fn [[ns-n xs to]]
              (let [file (fixture! "law" (str "h" ns-n)
                                   (apply str "(ns h" ns-n ")\n"
                                          (map-indexed #(str "(defn d" %1 " [] (f " %2 "))\n") xs)))]
                [{:pattern "(f ?x)" :to to :paths [file] :preview? true}]))
            (gen/tuple (gen/choose 0 1000000)
                       (gen/vector (gen/choose 0 3) 1 4)
                       (gen/elements ["(g ?x)" "#{?x 1}"]))))

(def ^:private production-handle-rewrite
  "The production handler's value, so a mutant can run its body."
  @#'handler/handle-rewrite)

(defn- handler-law
  "A preview never changes the file; the rewrite is refused exactly when a site
   would become unreadable (a `#{1 1}`), and otherwise counts every site."
  [[{:keys [to] [file] :paths}] result]
  (let [source  (slurp file)
        sites   (count (filter #(str/starts-with? % "(defn d") (str/split-lines source)))
        breaks? (and (= "#{?x 1}" to) (str/includes? source "(f 1)"))
        {:keys [error total-replacements]} (json/read-str (:text result) :key-fn keyword)]
    (and (= source (slurp file))
         (if breaks?
           (and (string? error) (str/includes? error "rewrite/unreadable"))
           (= sites total-replacements)))))

(deftrifecta rewrite-handler-boundary handler/handle-rewrite
  {:golden-path "test/golden/hive-carto/rewrite-handler-boundary.edn"
   :xf reply
   :cases {:self-ref-and-site {:pattern "(old-eval ?code)" :to "(*eval-fn* ?code)"
                               :paths [mixed-file] :preview? true}
           :site-only         {:pattern "(filter #(= ?k (:id %)) ?coll)" :to "(get-by ?coll ?k)"
                               :paths [refused-only-file] :preview? true}
           :parse-error       {:pattern "(foo ?x" :to "(bar ?x)" :paths [quiet-file] :preview? true}
           :missing-to        {:pattern "(foo ?x)" :paths [quiet-file] :preview? true}
           :preview-ok        {:pattern "(filter #(= ?k (:id %)) ?coll)" :to "(get-by ?coll ?k)"
                               :paths [hit-file] :preview? true}}
   :property-type :law
   :gen gen-handler-params
   :pred handler-law
   :num-tests 40
   :mutations [["planned-form-without-read-back"
                (fn [params]
                  (mut/with-mutation [read-back/gate-rewrite (fn [_ rewritten] (r/ok rewritten))]
                    (production-handle-rewrite params)))]]
   :assert (fn [] (is (law/law-holds? 40 gen-handler-params
                                      #(handler/handle-rewrite %) handler-law)))})

;; =============================================================================
;; rewrite/rewrite-file->patch
;; =============================================================================

(defn- planned
  "A per-file plan without its patch payload, path or free-text messages."
  [result]
  (cond-> (dissoc result :patch :file)
    (:refused result) (update :refused (partial mapv #(dissoc % :message)))))

(def ^:private production-rewrite-file->patch
  "The production planner's value, so a mutant can run its body."
  @#'rewrite/rewrite-file->patch)

(def ^:private gen-file-patch-args
  "[file spec]: a fresh file of generated maps `{:a A :b B}` and the spec
   rewriting :b to :a. A form whose map would hold :a twice must be refused."
  (gen/fmap (fn [[n vals]]
              [(fixture! "gen-patch" (str "p" n)
                         (apply str "(ns gen.p" n ")\n"
                                (map-indexed #(str "(def m" %1 " " (if %2 "{:a 1 :b 2}" "{:c 1 :b 2}") ")\n")
                                             vals)))
               {:where {:pattern :b} :to :a}])
            (gen/tuple (gen/choose 0 1000000) (gen/vector gen/boolean 1 4))))

(defn- file-patch-law
  "Every form either plans a hit whose new body reads, or is refused with its
   :qn and :rewrite/unreadable; together they cover every rewritten form."
  [[file _] {:keys [hits refused patch]}]
  (let [forms (count (filter #(str/starts-with? % "(def m") (str/split-lines (slurp file))))
        dups  (count (filter #(str/includes? % ":a 1 :b") (str/split-lines (slurp file))))]
    (and (= dups (count refused))
         (every? #(and (:qn %) (= :rewrite/unreadable (:reason %))) refused)
         (= (- forms dups) (count hits))
         (some? patch))))

(deftrifecta file-patch-refusals rewrite/rewrite-file->patch
  {:golden-path "test/golden/hive-carto/file-patch-refusals.edn"
   :apply? true
   :xf planned
   :cases {:refused-only [refused-only-file get-by-spec]
           :skip-exempts [skip-file (assoc get-by-spec :skip-qns ["fixture.skip/bad"])]
           :skip-refused [skip-file (assoc get-by-spec :skip-qns ["fixture.skip/good"])]
           :self-ref     [mixed-file {:where {:pattern '(old-eval ?code)} :to '(*eval-fn* ?code)}]
           :unreadable   [dup-file {:where {:pattern :b} :to :a}]}
   :property-type :law
   :gen gen-file-patch-args
   :pred file-patch-law
   :num-tests 60
   :mutations [["planned-form-without-read-back"
                (fn [file spec]
                  (mut/with-mutation [read-back/gate-rewrite (fn [_ rewritten] (r/ok rewritten))]
                    (production-rewrite-file->patch file spec)))]]
   :assert (fn [] (is (law/law-holds? 60 gen-file-patch-args
                                      #(rewrite/rewrite-file->patch %1 %2) file-patch-law)))})

;; =============================================================================
;; rewrite/plan-edit-script
;; =============================================================================

(defn- plan-view
  "A plan's file results (path relativised) and counts, without the patch."
  [plan]
  (-> plan
      (dissoc :patch)
      (update :file-results
              (partial mapv (fn [fr]
                              (cond-> (update fr :file relative)
                                (:refused fr) (update :refused (partial mapv #(dissoc % :message)))))))
      (update :file-results (partial sort-by :file))
      (update :file-results vec)))

(def ^:private plan-file-kinds
  "Source per generated file kind: a hit, a refused site only, or nothing."
  {:hit     "(defn good [c] (filter #(= 7 (:id %)) c))\n"
   :refused "(defn bad [c] (filter #(= (:a %) (:id %)) c))\n"
   :quiet   "(defn quiet [] 1)\n"})

(def ^:private gen-plan-root
  "This JVM's root for generated plan directories, removed after the namespace."
  (str "gen-plan-" (random-uuid)))

(def ^:private gen-plan-args
  "[spec opts]: get-by-spec over a fresh directory of 1-5 generated files, each
   a hit, a refused-only or a quiet file. Every generated plan gets a directory
   of its own, so no plan sees files another one wrote."
  (gen/fmap (fn [kinds]
              (let [dir (str (io/file gen-plan-root (str (random-uuid))))]
                (doseq [[i kind] (map-indexed vector kinds)]
                  (fixture! dir (str "f" i) (str "(ns gen.f" i ")\n\n" (plan-file-kinds kind))))
                [(assoc-in get-by-spec [:where :paths] [(str (io/file fixture-dir dir))])
                 {:root fixture-dir ::kinds kinds}]))
            (gen/vector (gen/elements (keys plan-file-kinds)) 1 5)))

(defn- delete-tree!
  "Delete `f` and everything under it."
  [^java.io.File f]
  (when (.isDirectory f)
    (run! delete-tree! (.listFiles f)))
  (.delete f))

(use-fixtures :once
  (fn [run-tests]
    (try (run-tests)
         (finally (delete-tree! (io/file fixture-dir gen-plan-root))))))

(defn- plan-law
  "(set (map :file file-results)) = files with hits ∪ files with refusals."
  [[_ {::keys [kinds]}] plan]
  (= (count (remove #{:quiet} kinds))
     (count (into #{} (map :file) (:file-results plan)))
     (count (filter #(or (seq (:hits %)) (seq (:refused %))) (:file-results plan)))))

(deftrifecta plan-keeps-refused-files rewrite/plan-edit-script
  {:golden-path "test/golden/hive-carto/plan-keeps-refused-files.edn"
   :apply? true
   :xf plan-view
   :cases {:mixed-dir [(assoc-in get-by-spec [:where :paths] [(str (io/file fixture-dir "plan"))])
                       {:root fixture-dir}]
           :quiet     [(assoc-in get-by-spec [:where :paths] [quiet-file]) {:root fixture-dir}]}
   :property-type :law
   :gen gen-plan-args
   :pred plan-law
   :num-tests 40
   :mutations [["planner-drops-refusals"
                (fn [spec opts]
                  (mut/with-mutation [rewrite/rewrite-file->patch
                                      (fn [file spec] (dissoc (production-rewrite-file->patch file spec)
                                                              :refused))]
                    (rewrite/plan-edit-script spec opts)))]]
   :assert (fn [] (is (law/law-holds? 40 gen-plan-args
                                      #(rewrite/plan-edit-script %1 %2) plan-law)))})

;; =============================================================================
;; handlers.structural/handle-structural-search
;; =============================================================================

(def ^:private gen-search-params
  "[params]: a fresh file of generated maps, plain `{:a/b N}` or namespaced
   `#:a{:b N}`, searched with `{:a/b ?x}`, or with that pattern truncated
   (an unparseable source text)."
  (gen/fmap (fn [[n maps broken?]]
              [{:pattern (if broken? "{:a/b ?x" "{:a/b ?x}")
                :file    (fixture! "gen-search" (str "s" n)
                                   (apply str "(ns gen.s" n ")\n"
                                          (map-indexed #(str "(def m" %1 " " (if %2 "#:a{:b 1}" "{:a/b 1}") ")\n")
                                                       maps)))}])
            (gen/tuple (gen/choose 0 1000000) (gen/vector gen/boolean 0 4) gen/boolean)))

(defn- search-law
  "An unparseable pattern is refused naming Clojure source text; a parseable
   one matches every map exactly once, namespaced or not."
  [[{:keys [pattern file]}] result]
  (let [{:keys [error count]} (reply result)
        maps (clojure.core/count (filter #(str/starts-with? % "(def m") (str/split-lines (slurp file))))]
    (if (str/ends-with? pattern "}")
      (= maps count)
      (and (string? error) (str/includes? error "Clojure source")))))

(def ^:private production-match-pattern
  "The production matcher's value, so a mutant can run its body."
  @#'ss/match-pattern)

(defn- inner-map-matches-too
  "LOGIC mutant: map-entry-locs without the namespaced-map parent check. The
   inner `{:b 1}` of a `#:a{:b 1}` matches again, so the map counts twice."
  [params]
  (mut/with-mutation [ss/match-pattern
                      (fn [pattern zloc & opts]
                        (or (apply production-match-pattern pattern zloc opts)
                            (when (and (map? pattern) (= :map (z/tag zloc))
                                       (= :namespaced-map (some-> zloc z/up z/tag)))
                              (apply production-match-pattern pattern (z/up zloc) opts))))]
    (structural/handle-structural-search params)))

(deftrifecta structural-search-parse-refusal structural/handle-structural-search
  {:golden-path "test/golden/hive-carto/structural-search-parse-refusal.edn"
   :xf #(let [{:keys [error count]} (reply %)] (or error count))
   :cases {:reader-conditional {:pattern "#?(:clj 1)" :file quiet-file}
           :auto-keyword       {:pattern "(f ::k)" :file quiet-file}
           :eof                {:pattern "(f" :file quiet-file}
           :several            {:pattern "(f) (g)" :file quiet-file}
           :parses             {:pattern "(defn ?n [] 1)" :file quiet-file}}
   :property-type :law
   :gen gen-search-params
   :pred search-law
   :num-tests 60
   :mutations [["inner-map-matches-too" inner-map-matches-too]]
   :assert (fn [] (is (law/law-holds? 60 gen-search-params
                                      #(structural/handle-structural-search %) search-law)))})

(deftest refusal-merge-witness
  (testing "self-reference and a refused site are named together in one refusal"
    (let [{:keys [error]} (reply (handler/handle-rewrite
                                  {:pattern "(old-eval ?code)" :to "(*eval-fn* ?code)"
                                   :paths [mixed-file] :preview? true}))]
      (is (str/includes? error "fixture.mixed/*eval-fn*") error)
      (is (str/includes? error "Refused site(s): fixture.mixed/template") error)
      (is (str/includes? error "REFUSED and wrote nothing") error))))

(deftest source-text-wording-witness
  (testing "missing :pattern / :to errors name Clojure source text, never EDN"
    (doseq [params [{:to "(bar ?x)" :paths [quiet-file]}
                    {:pattern "(foo ?x)" :paths [quiet-file]}]]
      (let [{:keys [error]} (reply (handler/handle-rewrite params))]
        (is (str/includes? error "Clojure source text") error)
        (is (not (str/includes? error "EDN")) error)))))

(deftest template-normalisation-documented-witness
  (testing "emit-source-pattern's contract names how template literals normalise"
    (let [doc (:doc (meta #'ps/emit-source-pattern))]
      (doseq [fact ["0x1F" "namespaced map" "hash order" "comments" "multi-line string"]]
        (is (str/includes? doc fact) fact))))
  (testing "and it is what emission does"
    (is (= "(f 31 {:a/b 1} \"a\\nb\")"
           (ps/emit-source-pattern (ps/parse-source-pattern "(f 0x1F #:a{:b 1} \"a\nb\" ; c\n)"))))))

(deftest structural-search-echoes-pattern-source-witness
  (testing "D8: the reply's :pattern is the caller's source text, not the parsed map re-printed"
    (is (= "{:a/b ?x}"
           (:pattern (json/read-str (:text (structural/handle-structural-search
                                            {:pattern "{:a/b ?x}" :file quiet-file}))
                                    :key-fn keyword))))))
