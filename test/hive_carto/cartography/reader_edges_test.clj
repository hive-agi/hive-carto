;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.reader-edges-test
  "Reader syntax across structural search, rewrite and data recipes: strict
   containers, an explicit #() pattern, a template that decides the emitted
   container, and refusals reported per site (review reader-edges-1)."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.move-namespace :as move]
            [hive-carto.carto-editing.rewrite :as rewrite]
            [hive-carto.cartography.handlers.rewrite :as handler]
            [hive-carto.cartography.handlers.structural :as structural]
            [hive-carto.cartography.pattern-source :as ps]
            [hive-carto.cartography.recipes.data-scan :as data-scan]
            [hive-carto.cartography.structural-search :as search]
            [hive-test.trifecta :refer [deftrifecta]]
            [rewrite-clj.node :as node]
            [rewrite-clj.parser :as parser]
            [rewrite-clj.zip :as z]
            [hive-carto.carto-editing.ns-form :as ns-form]
            [hive-shape.validate :as validate]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.carto-editing.read-back :as read-back]
            [hive-dsl.result :as r]
            [clojure.data.json :as json]
            [hive-carto.test-support.law-property :as law]
            [hive-test.mutation :as mut]
            [hive-test.golden :as golden]))

(def ^:private strict {:strict-containers? true})

(defn- temp-source!
  "Write `source` to a fresh temp directory as fixture.clj; return its path."
  [source]
  (let [dir (java.nio.file.Files/createTempDirectory
             "reader-edges-" (into-array java.nio.file.attribute.FileAttribute []))
        f   (java.io.File. (str dir) "fixture.clj")]
    (spit f source)
    (.getPath f)))

(defn- without-messages
  "A rewrite-source result with each refusal's free-text :message dropped."
  [result]
  (cond-> result
    (:refused result) (update :refused (partial mapv #(dissoc % :message)))))

;; =============================================================================
;; Matching
;; =============================================================================

(deftrifecta structural-source-pattern structural/coerce-pattern
  {:golden-path "test/golden/hive-carto/structural-reader-pattern.edn"
   :apply? true
   :cases {:fn ["#(str %)"] :list ["(str %)"] :scalar ["foo"]}
   :gen (gen/elements [["foo"] ["#(str %)"] ["(inc x)"]])
   :pred some?
   :mutations [["edn-only" edn/read-string] ["nil" (fn [_] nil)]]})

(deftrifecta unordered-map-match search/match-pattern
  {:golden-path "test/golden/hive-carto/map-match.edn"
   :apply? true
   :cases {:reordered          ['{:b 2 ?key ?v} (z/of-string "{:a 1 :b 2}")]
           :capture-key        ['{?key ?v :b 2} (z/of-string "{:b 2 :a 1}")]
           :namespaced         ['{:a/b 1} (z/of-string "#:a{:b 1}")]
           :namespaced-inner   ['{:a/b ?x} (-> (z/of-string "#:a{:b 2}") z/down z/right)]
           :namespaced-capture ['{:a/b ?x} (z/of-string "#:a{:b 2}")]
           :mismatch           ['{:a 2} (z/of-string "{:a 1}")]
           :odd                ['{:a ?x} (z/of-string "{:a 1 :b}")]
           :discarded          ['{:a ?x} (z/of-string "{:a 1 #_:b #_2}")]
           :inconsistent       ['{:a ?x :b ?x} (z/of-string "{:a 1 :b 2}")]}
   :gen (gen/tuple (gen/elements ['{:a ?x} '{?key 2}])
                   (gen/elements [(z/of-string "{:a 1}") (z/of-string "{:a 2}")]))
   :mutations [["never-match" (fn [& _] nil)] ["always-match" (fn [& _] {:bindings {}})]]})

(deftrifecta reader-node-match search/match-pattern
  {:golden-path "test/golden/hive-carto/reader-node-match.edn"
   :apply? true
   :cases {:fn-explicit        ['(?reader-fn foo %) (z/of-string "#(foo %)") strict]
           :fn-explicit-list   ['(?reader-fn foo %) (z/of-string "(foo %)") strict]
           :list-vs-fn         ['(foo ?x) (z/of-string "#(foo %)") strict]
           :list-vs-fn-lenient ['(foo ?x) (z/of-string "#(foo %)") nil]
           :fn*-compat         ['(fn* ?&body) (z/of-string "#(fn* x)") strict]
           :quote-node         ['(?reader-quote up) (z/of-string "'up") strict]
           :quote-vs-list      ['(?reader-quote up) (z/of-string "(quote up)") strict]
           :data-quote-node    ['(quote ?u) (z/of-string "'1") strict]
           :data-quote-list    ['(quote ?u) (z/of-string "(quote 1)") strict]
           :data-deref-list    ['(deref ?u) (z/of-string "(deref a)") strict]
           :data-deref-node    ['(clojure.core/deref ?u) (z/of-string "@a") strict]
           :quoted-map-key     ['{(quote up) ?u} (z/of-string "{'up 1}") strict]
           :meta               ['(?reader-meta :k [?x]) (z/of-string "^:k [1]") strict]
           :meta-stacked       ['(?reader-meta :a (?reader-meta :b ?x))
                                (z/of-string "^:a ^:b (ns x)") strict]
           :regex              ['(?reader-regex "a+b") (z/of-string "#\"a+b\"") strict]
           :regex-other        ['(?reader-regex "a+b") (z/of-string "#\"a+c\"") strict]}
   :gen (gen/tuple (gen/elements ['(?reader-fn inc %) '(quote ?x) '(inc ?x)])
                   (gen/elements [(z/of-string "#(inc %)") (z/of-string "'x") (z/of-string "(inc 1)")])
                   (gen/elements [nil strict]))
   :mutations [["never-match" (fn [& _] nil)] ["always-match" (fn [& _] {:bindings {}})]]})

;; =============================================================================
;; Rewriting
;; =============================================================================

(deftrifecta reader-fn-emission rewrite/replacement-node
  {:golden-path "test/golden/hive-carto/reader-fn-emission.edn"
   :apply? true
   :xf node/string
   :cases {:fn [(z/of-string "#(= 768 %)") "#(= 2560 %)"]
           :symbol [(z/of-string "#(inc %)") "identity"]
           :list [(z/of-string "#(inc %)") "(partial + 1)"]}
   :gen (gen/tuple (gen/elements [(z/of-string "#(inc %)") (z/of-string "(inc x)")]) (gen/return "(dec x)"))
   :pred some?
   :mutations [["wraps-reader-dispatch" (fn [_ text] (parser/parse-string (str "#" text)))]
               ["nil" (fn [& _] nil)]]})

(def ^:private unmutated-rewrite-source
  "rewrite-source's fn value, captured before any mutation rebinds the var."
  rewrite/rewrite-source)

(deftrifecta source-rewrite rewrite/rewrite-source
  {:golden-path "test/golden/hive-carto/source-rewrite.edn"
   :apply? true
   :xf without-messages
   :cases {:fn              ["(def x #(= 768 (count %)))"
                             {:where {:pattern '(= 768 (count ?x))} :to '(= 2560 (count ?x))}]
           :explicit-fn     ["(def x #(= 768 (count %)))"
                             {:where {:pattern (ps/parse-source-pattern "#(= 768 (count %))")}
                              :to    (ps/parse-source-pattern "#(= 2560 (count %))")}]
           :contract        ["(m/=> old.ns/f [:cat :any])" {:where {:pattern 'old.ns/f} :to 'new.ns/f}]
           :none            ["(def x 1)" {:where {:pattern 'old.ns/f} :to 'new.ns/f}]
           :segment         ["(defn f [] (do (a) (b) (c)))" {:where {:pattern '(do ?&body)} :to '(let [] ?body)}]
           :bare-segment    ["(do (a) (b))" {:where {:pattern '(do ?&body)} :to '?body}]
           :own-fn          ["(map #(inc %) xs)" {:where {:pattern '(map ?f ?xs)} :to '(mapv ?f ?xs)}]
           :escape-explicit ["(map #(foo %) xs)" {:where {:pattern '(?reader-fn foo ?x)} :to '?x}]
           :sibling-refusal ["(do (filter #(= (:a %) (:id %)) c1) (filter #(= 7 (:id %)) c2))"
                             {:where {:pattern (ps/parse-source-pattern "(filter #(= ?k (:id %)) ?coll)")}
                              :to    '(get-by ?coll ?k)}]
           :nested-fn-site  ["(def f #(foo (bar %)))"
                             {:where {:pattern '(bar ?x)} :to (ps/parse-source-pattern "#(baz ?x)")}]
           :nested-fn-capture ["(map #(inc %) xs)"
                               {:where {:pattern '(map ?f ?xs)}
                                :to    (ps/parse-source-pattern "(map #(?f %) ?xs)")}]
           :nested-fn-control ["(map inc xs)"
                               {:where {:pattern '(map ?f ?xs)}
                                :to    (ps/parse-source-pattern "(map #(?f %) ?xs)")}]
           :ns-map-once     ["(def p #:a{:b 1})" {:where {:pattern '{:a/b ?x}} :to '{:a/b (inc ?x)}}]
           :ns-map-swap     ["(def p #:a{:b 1 :c 2})"
                             {:where {:pattern '{:a/b ?y :a/c ?x}} :to '{:a/b ?x :a/c ?y}}]
           :string-to-refused ["(g 1)" {:where {:pattern '(g ?x)} :to "(h ?x)"}]}
   :gen (gen/tuple (gen/elements ["(def x 1)" "(def x 2)" "(map #(inc %) xs)"])
                   (gen/elements [{:where {:pattern 'old.ns/f} :to 'new.ns/f}
                                  {:where {:pattern '(?reader-fn inc ?x)} :to '?x}]))
   :pred map?
   :mutations [["unchanged" (fn [source _] {:source source :replacements 0})]
               ["nil" (fn [& _] nil)]
               ["refusals-dropped" (fn [source spec]
                                     (dissoc (unmutated-rewrite-source source spec) :refused))]]})

(def ^:private gen-read-back-args
  "[text]: the printed text of a generated EDN value (reads), or that text
   nested as `#(f #(g %) X)` (a nested fn literal, never reads)."
  (gen/fmap (fn [[v nested?]]
              [(if nested? (str "#(f #(g %) " (pr-str v) ")") (pr-str v))])
            (gen/tuple (gen/one-of [gen/keyword gen/large-integer gen/string-alphanumeric
                                    (gen/vector gen/keyword 0 3) (gen/map gen/keyword gen/boolean {:max-elements 3})])
                       gen/boolean)))

(defn- read-back-law
  "Printed EDN always reads back to the value; a #() nested in a #() never does."
  [[text] result]
  (if (str/starts-with? text "#(f #(")
    (= :rewrite/unreadable (:error result))
    (= [(clojure.edn/read-string text)] (:ok result))))

(def ^:private production-read-source
  "The production gate's value, so a mutant can run its body."
  @#'read-back/read-source)

(deftrifecta read-back-gate read-back/read-source
  {:golden-path "test/golden/hive-carto/read-back.edn"
   :xf #(if (r/ok? %) [:ok (count (:ok %))] [(:error %) (:message %)])
   :cases {:reads        "(def f #(inc %)) (def g 1)"
           :nested-fn    "(def f #(foo #(baz %)))"
           :duplicate    "{:a 1 :a 2}"
           :read-eval    "#=(+ 1 2)"
           :eof          "(def f"
           :alias        "(def k ::str/x) #::str{:a 1}"
           :tagged       "#js {:a 1} #inst \"2020\""
           :cljc         "#?(:clj 1 :cljs 2)"
           :not-a-string nil}
   :property-type :law
   :gen gen-read-back-args
   :pred read-back-law
   :mutations [["lenient-parse"
                ;; LOGIC mutant: rewrite-clj's parser in place of the reader
                ;; (the very gap the gate closes): it accepts a nested #().
                (fn [source]
                  (if (string? source)
                    (r/try-effect* :rewrite/unreadable
                      (mapv z/sexpr (take-while some? (iterate z/right (z/of-string source)))))
                    (r/err :rewrite/unreadable {:message "not text"})))]
               ["drops-last-form"
                ;; LOGIC mutant: the read loop stops one form early.
                (fn [source]
                  (let [read (production-read-source source)]
                    (if (r/ok? read) (r/ok (vec (butlast (:ok read)))) read)))]]
   :assert (fn [] (is (law/law-holds? 100 gen-read-back-args
                                      #(read-back/read-source %) read-back-law)))})

(deftest nested-reader-fn-witness
  (testing "a #() template rendered inside a surviving #() is refused, source kept"
    (let [result (rewrite/rewrite-source "(def f #(foo (bar %)))"
                                         {:where {:pattern '(bar ?x)}
                                          :to    (ps/parse-source-pattern "#(baz ?x)")})]
      (is (= "(def f #(foo (bar %)))" (:source result)))
      (is (= [:rewrite/nested-reader-fn] (mapv :reason (:refused result))))))
  (testing "a capture holding #() emitted inside the template's #() is refused"
    (let [result (rewrite/rewrite-source "(map #(inc %) xs)"
                                         {:where {:pattern '(map ?f ?xs)}
                                          :to    (ps/parse-source-pattern "(map #(?f %) ?xs)")})]
      (is (= "(map #(inc %) xs)" (:source result)))
      (is (= [:rewrite/nested-reader-fn] (mapv :reason (:refused result))))))
  (testing "nothing is written through the handler apply path"
    (let [source "(ns fixture.nested)\n\n(def f #(foo (bar %)))\n"
          file   (temp-source! source)
          out    (handler/handle-rewrite {:pattern "(bar ?x)" :to "#(baz ?x)" :paths [file]})]
      (is (= source (slurp file)) (pr-str out))
      (is (str/includes? (pr-str out) "nested-reader-fn") (pr-str out))))
  (testing "a rewritten form that does not read is refused by the read-back gate"
    (let [file   (temp-source! "(ns fixture.dup)\n\n(def m {:a 1 :b 2})\n")
          result (rewrite/rewrite-file->patch file {:where {:pattern :b} :to :a})]
      (is (empty? (:hits result)))
      (is (= [:rewrite/unreadable] (mapv :reason (:refused result))))
      (is (str/includes? (:message (first (:refused result))) "Duplicate key")))))

(defn- ns-map-search
  "structural-search over a temp file holding `source` with the source pattern
   `pattern`: the [line col match-str] of each reported site."
  [source pattern]
  (let [file (temp-source! source)
        out  (structural/handle-structural-search {:file file :pattern pattern})]
    (mapv (juxt :line :col :match-str)
          (:matches (clojure.data.json/read-str (:text out) :key-fn keyword)))))

(def ^:private gen-ns-map-search
  "[params]: a temp file of generated maps, plain `{:a/b N}` or namespaced
   `#:a{:b N}` (optionally nested in an outer `#:c{:d …}`), searched with
   `{:a/b ?x}`."
  (gen/fmap (fn [kinds]
              [{:pattern "{:a/b ?x}"
                :file    (temp-source! (apply str "(ns t.gen)\n"
                                              (map-indexed #(str "(def m" %1 " "
                                                                 (case %2 :plain "{:a/b 1}" :ns "#:a{:b 1}"
                                                                       :nested "[#:a{:b 1}]")
                                                                 ")\n")
                                                           kinds)))}])
            (gen/vector (gen/elements [:plain :ns :nested]) 0 4)))

(defn- ns-map-law
  "Each generated map is matched exactly once, namespaced or not."
  [[{:keys [file]}] result]
  (= (count (filter #(str/starts-with? % "(def m") (str/split-lines (slurp file))))
     (count (:matches (clojure.data.json/read-str (:text result) :key-fn keyword)))))

(def ^:private production-match-pattern
  "The production matcher's value, so a mutant can run its body."
  @#'search/match-pattern)

(defn- inner-map-matches-too
  "LOGIC mutant: map-entry-locs without the namespaced-map parent check, so
   the inner map of `#:a{:b 1}` matches as well as the namespaced node."
  [params]
  (mut/with-mutation [search/match-pattern
                      (fn [pattern zloc & opts]
                        (or (apply production-match-pattern pattern zloc opts)
                            (when (and (map? pattern) (= :map (z/tag zloc))
                                       (= :namespaced-map (some-> zloc z/up z/tag)))
                              (apply production-match-pattern pattern (z/up zloc) opts))))]
    (structural/handle-structural-search params)))

(deftrifecta ns-map-structural-search structural/handle-structural-search
  {:golden-path "test/golden/hive-carto/ns-map-structural-search.edn"
   :apply? true
   :xf #(mapv (juxt :line :col :match-str)
              (:matches (clojure.data.json/read-str (:text %) :key-fn keyword)))
   :cases {:ns-map    [{:file (temp-source! "(ns t.nsm)\n(def p #:a{:b 1})\n") :pattern "{:a/b ?x}"}]
           :plain-map [{:file (temp-source! "(ns t.pm)\n(def p {:a/b 1})\n") :pattern "{:a/b ?x}"}]}
   :property-type :law
   :gen gen-ns-map-search
   :pred ns-map-law
   :num-tests 60
   :mutations [["inner-map-matches-too" inner-map-matches-too]]
   :assert (fn [] (is (law/law-holds? 60 gen-ns-map-search
                                      #(structural/handle-structural-search %) ns-map-law)))})

(deftest namespaced-map-once-witness
  (testing "a rewrite of a namespaced map replaces it ONCE"
    (let [result (rewrite/rewrite-source "(def p #:a{:b 1})"
                                         {:where {:pattern '{:a/b ?x}} :to '{:a/b (inc ?x)}})]
      (is (= 1 (:replacements result)))
      (is (= "(def p {:a/b (inc 1)})" (:source result)))))
  (testing "swapping two values of a namespaced map swaps them"
    (is (= "(def p {:a/b 2, :a/c 1})"
           (:source (rewrite/rewrite-source "(def p #:a{:b 1 :c 2})"
                                            {:where {:pattern '{:a/b ?y :a/c ?x}}
                                             :to    '{:a/b ?x :a/c ?y}})))))
  (testing "structural-search reports the namespaced map site once"
    (is (= [[2 8 "#:a{:b 1}"]] (ns-map-search "(ns t.w)\n(def p #:a{:b 1})\n" "{:a/b ?x}")))))

(deftest string-to-refused-witness
  (testing "a string :to reaching rewrite-source is refused, the source kept"
    (let [result (rewrite/rewrite-source "(g 1)" {:where {:pattern '(g ?x)} :to "(h ?x)"})]
      (is (= "(g 1)" (:source result)))
      (is (zero? (:replacements result)))
      (is (= [:rewrite/string-template] (mapv :reason (:refused result)))))))

(deftest multi-line-to-template-witness
  (testing "a two-line :to template keeps its newline, re-indented to the site column"
    (let [spec (#'handler/build-spec {:pattern "(old ?a ?b)" :to "(new ?a\n     ?b)"})]
      (is (= "(new ?a\n     ?b)" (:to-text spec)))
      (is (= "(defn g []\n  (new 1\n       2))"
             (:source (rewrite/rewrite-source "(defn g []\n  (old 1 2))" spec))))
      (is (= "(def x (new (h\n            1)\n            2))"
             (:source (rewrite/rewrite-source "(def x (old (h\n            1) 2))" spec)))
          "captured text keeps its own layout; only the template's lines shift")))
  (testing "template literals come through as written, not normalised"
    (let [spec (#'handler/build-spec {:pattern "(old ?a)" :to "(new ?a 0x1F\n  \"a\nb\")"})]
      (is (= "(do (new 1 0x1F\n      \"a\nb\"))"
             (:source (rewrite/rewrite-source "(do (old 1))" spec))))))
  (testing "a data :to with no source text still renders on one line"
    (is (= "(defn g []\n  (new 1 2))"
           (:source (rewrite/rewrite-source "(defn g []\n  (old 1 2))"
                                            {:where {:pattern '(old ?a ?b)}
                                             :to    '(new ?a ?b)}))))))

(deftrifecta reader-template-emission rewrite/substitute-template
  {:golden-path "test/golden/hive-carto/reader-template.edn"
   :apply? true
   :cases {:fn                ['(map (?reader-fn str %) ?xs) {:xs "items"}]
           :ordinary          ['(f ?x) {:x "a"}]
           :overlap           ['(f ?ab ?a) {:ab "b" :a "a"}]
           :quoted            [(ps/parse-source-pattern "(g 'k @state #'v ?x)") {:x "a"}]
           :metadata          [(ps/parse-source-pattern "(g ^:k [?x])") {:x "a"}]
           :regex             [(ps/parse-source-pattern "(g #\"a+b\" ?x)") {:x "a"}]
           :literal-string    [(ps/parse-source-pattern "(g \"(?reader-fn x)\" ?x)") {:x "a"}]
           :string-template   ["(h ?x)" {:x "a"}]
           :segment           ['(let [] ?&body) {:body "(a) (b)"}]
           :capture-in-string ['(str "?x" ?x) {:x "a"}]
           :own-fn            ['(mapv ?f ?xs) {:f "#(inc %)" :xs "xs"}]}
   :gen (gen/tuple (gen/return '(f ?x)) (gen/elements [{:x "a"} {:x "b"}]))
   :pred string?
   :mutations [["never-reader-fn" (fn [template _bindings]
                                    (str/replace (pr-str template) "(?reader-fn " "(fn "))]
               ["nil" (fn [& _] nil)]]})

(deftest reader-fn-pattern-diagnostic
  (let [pat (ps/parse-source-pattern "(map #(str %) ?xs)")
        src (z/of-string "(map #(str %) items)")]
    (is (= '(map (?reader-fn str %) ?xs) pat))
    (is (= {:bindings {:xs "items"}} (search/match-pattern pat src strict)) (pr-str pat))))

(deftest reader-edges-regression
  (testing "reader-fn pattern and template match and emit a nested form"
    (let [spec   (#'handler/build-spec {:pattern "(map #(str %) ?xs)" :to "(map #(name %) ?xs)"})
          result (rewrite/rewrite-source "(def result (map #(str %) items))" spec)]
      (is (= 1 (:replacements result)))
      (is (str/includes? (:source result) "(map #(name %) items)"))))
  (testing "explicit #() decides the emitted container"
    (let [spec {:where {:pattern (ps/parse-source-pattern "#(+ 1 %)")}}
          run  #(:source (rewrite/rewrite-source "(map #(+ 1 %) xs)"
                                                 (assoc spec :to (ps/parse-source-pattern %))))]
      (is (= "(map #(inc %) xs)" (run "#(inc %)")))
      (is (= "(map identity xs)" (run "identity")))
      (is (= "(map (partial + 1) xs)" (run "(partial + 1)")))))
  (testing "one refused site does not abort its sibling"
    (let [result (rewrite/rewrite-source
                  "(do (filter #(= (:a %) (:id %)) c1) (filter #(= 7 (:id %)) c2))"
                  {:where {:pattern (ps/parse-source-pattern "(filter #(= ?k (:id %)) ?coll)")}
                   :to    '(get-by ?coll ?k)})]
      (is (= 1 (:replacements result)))
      (is (str/includes? (:source result) "(get-by c2 7)"))
      (is (str/includes? (:source result) "(filter #(= (:a %) (:id %)) c1)"))
      (is (= [:rewrite/escaped-placeholder] (mapv :reason (:refused result))))))
  (testing "unordered map entries, including captured keys"
    (is (= {:bindings {:key ":a" :v "1"}}
           (search/match-pattern '{?key ?v :b 2} (z/of-string "{:b 2 :a 1}")))))
  (testing "contract macro target is visited (fixed on staging by e84d5e5: a regression guard)"
    (doseq [head '[m/=> s/fdef t/ann]]
      (let [{:keys [source replacements]} (rewrite/rewrite-source
                                           (str "(" head " old.ns/f [:cat :any])")
                                           {:where {:pattern 'old.ns/f} :to 'new.ns/f})]
        (is (= 1 replacements) (str head))
        (is (str/includes? source "new.ns/f") (str head)))))
  (testing "metadata and discard before namespace"
    (let [source "; heading\n#_(ns discarded)\n^:a ^:b (ns app.old)\n"
          result (move/rewrite-ns-declaration source "app.old" "app.new")]
      (is (:changed? result))
      (is (str/includes? (:source result) "(ns app.new)")))))

(deftest first-pass-regressions-witness
  (testing "a segment capture keeps every form of its span"
    (is (= "(defn f [] (let [] (a) (b) (c)))"
           (:source (rewrite/rewrite-source "(defn f [] (do (a) (b) (c)))"
                                            {:where {:pattern '(do ?&body)} :to '(let [] ?body)})))))
  (testing "a capture holding its own #() moves freely"
    (is (= "(mapv #(inc %) xs)"
           (:source (rewrite/rewrite-source "(map #(inc %) xs)"
                                            {:where {:pattern '(map ?f ?xs)} :to '(mapv ?f ?xs)})))))
  (testing "replacing a matched #() by its bare capture refuses the escaping %"
    (let [result (rewrite/rewrite-source "(map #(foo %) xs)"
                                         {:where {:pattern '(?reader-fn foo ?x)} :to '?x})]
      (is (= "(map #(foo %) xs)" (:source result)))
      (is (= [:rewrite/escaped-placeholder] (mapv :reason (:refused result))))))
  (testing "(quote x) and (deref x) data patterns still match the explicit list"
    (is (= {:bindings {:u "a"}} (search/match-pattern '(deref ?u) (z/of-string "(deref a)") strict)))
    (is (= {:bindings {:u "1"}} (search/match-pattern '(quote ?u) (z/of-string "(quote 1)") strict))))
  (testing "a form named in :skip-qns is exempt from its refused sites"
    (let [file   (temp-source! (str "(ns fixture.skip)\n\n"
                                    "(defn bad [] (filter #(= (:a %) (:id %)) c1))\n\n"
                                    "(defn good [] (filter #(= 7 (:id %)) c2))\n"))
          spec   {:where    {:pattern (ps/parse-source-pattern "(filter #(= ?k (:id %)) ?coll)")}
                  :to       '(get-by ?coll ?k)
                  :skip-qns ["fixture.skip/bad"]}
          result (rewrite/rewrite-file->patch file spec)]
      (is (empty? (:refused result)))
      (is (= ["fixture.skip/good"] (mapv :qn (:hits result)))))))

(deftest rewrite-handler-boundary-witness
  (let [text #(or (:text %) (pr-str %))]
    (testing "a :to naming its own target is refused through MCP source strings"
      (let [file (temp-source! (str "(ns fixture.emacs)\n\n"
                                    "(def ^:dynamic *eval-fn* (fn ([code] (old-eval code))))\n"))
            out  (text (handler/handle-rewrite {:pattern "(old-eval ?code)" :to "(*eval-fn* ?code)"
                                                :paths [file] :preview? true}))]
        (is (str/includes? out "REFUSED") out)
        (is (str/includes? out "self-recursion") out)
        (is (str/includes? out "*eval-fn* in") out)))
    (testing "an explicit #() pattern previews its hit"
      (let [file (temp-source! "(ns fixture.fnlit)\n\n(defn pred [xs] (filter #(some-> % z/string) xs))\n")
            out  (text (handler/handle-rewrite {:pattern "#(some-> % z/string)" :to "#(some-> % z/sexpr)"
                                                :paths [file] :preview? true}))]
        (is (str/includes? out "\"total-replacements\":1") out)))
    (testing "reader conditionals, ::kw and syntax-quote in :to are refused with the reason"
      (let [file (temp-source! "(ns fixture.rc)\n\n(defn g [x] (foo x))\n")]
        (doseq [[to why] [["#?(:clj (bar ?x) :cljs (baz ?x))" "reader conditional"]
                          ["(bar ::k ?x)" "auto-resolved keyword"]
                          ["`(bar ~?x)" "syntax-quote"]
                          ["(bar ?x" "EOF"]]]
          (let [out (text (handler/handle-rewrite {:pattern "(foo ?x)" :to to
                                                   :paths [file] :preview? true}))]
            (is (str/includes? out "Failed to parse 'pattern' or 'to' as Clojure source") out)
            (is (str/includes? out why) out)))))))

(deftest reader-safety-and-refusal-witness
  (is (= {:bindings {:u "1"}}
         (search/match-pattern (ps/parse-source-pattern "{'up ?u}") (z/of-string "{'up 1}"))))
  (is (= {:bindings {:u "1"}}
         (search/match-pattern '(quote ?u) (z/of-string "'1"))))
  (let [result (rewrite/rewrite-source "(def f (filter #(= (:a %) (:id %)) coll))"
                                       {:where {:pattern '(filter (?reader-fn = ?k (:id %)) ?coll)}
                                        :to '(get-by ?coll ?k)})]
    (is (zero? (:replacements result)))
    (is (= [:rewrite/escaped-placeholder] (mapv :reason (:refused result))))))

;; =============================================================================
;; ns forms beneath reader metadata
;; =============================================================================

(def ^:private clerk-source
  "^{:nextjournal.clerk/visibility {:code :hide}} (ns notebooks.demo (:require [clojure.string :as str]))")

(def ^:private stacked-source
  "^:a ^:b (ns app.old (:require [clojure.string :as str]))")

(def ^:private add-set {:op :add-require :ns "clojure.set" :as "set"})

(deftrifecta ns-locator ns-form/locate-ns-form
  {:golden-path "test/golden/hive-carto/ns-locator.edn"
   :apply? true
   :xf #(some-> % z/string)
   :cases {:metadata        ["^{:nextjournal.clerk/visibility :hide} (ns app.old)"]
           :stacked         ["^:a ^:b (ns app.old)"]
           :legacy-meta     ["#^:a (ns app.old)"]
           :discard-in-meta ["^:a #_x (ns app.old)"]
           :discard         ["#_(ns ignored) (ns app.old)"]
           :comment         ["; header\n(ns app.old)"]
           :missing         ["(def x 1)"]
           :empty           [""]}
   :gen (gen/elements [["(ns app.old)"] ["(def x 1)"] ["#_(ns ignored) (ns app.old)"] ["^:a (ns b)"]])
   :mutations [["always-nil" (fn [_] nil)] ["always-ns" (fn [_] (z/of-string "(ns app.old)"))]]})

(deftrifecta ns-rewrite move/rewrite-ns-declaration
  {:golden-path "test/golden/hive-carto/ns-rewrite-reader.edn"
   :apply? true
   :cases {:metadata ["^:private (ns app.old)" "app.old" "app.new"]
           :discard ["#_(ns ignored) (ns app.old)" "app.old" "app.new"]
           :wrong ["(ns other)" "app.old" "app.new"]}
   :gen (gen/tuple (gen/elements ["(ns app.old)" "(ns other)"]) (gen/return "app.old") (gen/return "app.new"))
   :pred map?
   :mutations [["unchanged" (fn [source & _] {:source source :changed? false})] ["nil" (fn [& _] nil)]]})

(defn- located
  "edit-ns-form arguments: `source`, its located ns form, `request`."
  [source request]
  [source (ns-form/locate-ns-form source) request])

(def ^:private crlf-clerk-source
  "A Clerk notebook with CRLF line endings and its ns beneath metadata."
  (str "^{:nextjournal.clerk/visibility {:code :hide}}\r\n"
       "(ns notebooks.demo\r\n  (:require [clojure.string :as str]))\r\n\r\n(def x 1)\r\n"))

(deftrifecta ns-form-edit ns-form/edit-ns-form
  {:golden-path "test/golden/hive-carto/ns-form-edit.edn"
   :apply? true
   :cases {:clerk   (located clerk-source add-set)
           :stacked (located stacked-source add-set)
           :top     (located "(ns app.top\n  (:require [clojure.string :as str]))\n" add-set)
           :noop    (located clerk-source {:op :add-require :ns "clojure.string" :as "str"})
           :remove  (located stacked-source {:op :remove-require :ns "clojure.string"})
           :unknown (located clerk-source {:op :frobnicate})
           :crlf    (located crlf-clerk-source add-set)
           :crlf-noop (located crlf-clerk-source {:op :add-require :ns "clojure.string" :as "str"})}
   :gen (gen/fmap (fn [[source request]] (located source request))
                  (gen/tuple (gen/elements [clerk-source stacked-source "(ns a)" crlf-clerk-source])
                             (gen/elements [add-set {:op :remove-require :ns "clojure.string"}])))
   :pred map?
   :mutations [["unchanged" (fn [source _ _] {:new-content source :changed? false})]
               ["whole-source" (fn [source _ request] (validate/ns-edit (assoc request :source source)))]]})

(deftest ns-edit-crlf-witness
  (testing "an applied ns-edit keeps a CRLF Clerk file's line endings"
    (let [path (temp-source! crlf-clerk-source)
          {:keys [text]} (structural/handle-ns-edit
                          {:file path :op "add-require" :ns "clojure.set" :as "set"})
          written (slurp path)
          bare-lf (->> (map vector (cons nil written) written)
                       (filter (fn [[prev c]] (and (= \newline c) (not= \return prev))))
                       count)]
      (is (str/includes? text "\"changed?\":true") text)
      (is (str/includes? written "[clojure.set :as set]") written)
      (is (zero? bare-lf) (pr-str written)))))

(deftrifecta ns-edit-file-route ns-form/edit-ns-file!
  ;; hive-shape >= 0.5.216 locates an ns beneath reader metadata on its own,
  ;; so the :clerk/:stacked cases no longer tell this route from bare
  ;; `file-ops/ns-edit-file`. What carto's route still owns is the byte
  ;; splice: :crlf keeps a CRLF file's line endings, where hive-shape
  ;; normalizes the whole file to LF — that case is what kills the
  ;; "hive-shape-only" mutant.
  {:golden-path "test/golden/hive-carto/ns-edit-file-route.edn"
   :xf #(dissoc % :file)
   :cases {:clerk   (assoc add-set :file (temp-source! clerk-source) :preview? true)
           :stacked (assoc add-set :file (temp-source! stacked-source) :preview? true)
           :top     (assoc add-set :preview? true
                           :file (temp-source! "(ns app.top\n  (:require [clojure.string :as str]))\n"))
           :crlf    (assoc add-set :file (temp-source! crlf-clerk-source) :preview? true)
           :missing (assoc add-set :file (temp-source! "(def x 1)\n") :preview? true)
           :absent  (assoc add-set :file "/nonexistent/carto-reader-edges/fixture.clj" :preview? true)}
   :gen (gen/return (assoc add-set :file (temp-source! clerk-source) :preview? true))
   :pred map?
   :mutations [["hive-shape-only" file-ops/ns-edit-file]
               ["always-missing" (fn [_] {:error "No ns form found"})]]})

(def ^:private this-test-file
  "This test file, resolved against the project root (not the JVM cwd)."
  (str (golden/anchor 'hive-carto.cartography.reader-edges-test
                      "test/hive_carto/cartography/reader_edges_test.clj")))

(deftrifecta ns-edit-route structural/handle-ns-edit
  {:golden-path "test/golden/hive-carto/ns-edit-route.edn"
   :apply? true
   :xf #(boolean (str/includes? (pr-str %) "clojure.set"))
   :cases {:preview [{:file this-test-file
                      :op "add-require" :ns "clojure.set" :as "set" :preview? true}]}
   :gen (gen/return [{:file this-test-file
                      :op "add-require" :ns "clojure.set" :as "set" :preview? true}])
   :pred some?
   :mutations [["empty-result" (fn [_] {})] ["no-ns" (fn [_] {:error "No ns form found"})]]})

(deftest ns-edit-file-level-reader-metadata-witness
  (doseq [source [clerk-source stacked-source]]
    (let [path    (temp-source! source)
          request {:file path :op "add-require" :ns "clojure.set" :as "set"}]
      (testing "preview answers the edit and writes nothing"
        (let [{:keys [text]} (structural/handle-ns-edit (assoc request :preview? true))]
          (is (str/includes? text "[clojure.set :as set]") text)
          (is (= source (slurp path)))))
      (testing "apply edits the ns form in place and keeps its reader metadata"
        (let [{:keys [text]} (structural/handle-ns-edit request)
              written        (slurp path)]
          (is (str/includes? text "\"changed?\":true") text)
          (is (str/starts-with? written (subs source 0 (str/index-of source "(ns"))) written)
          (is (= '[[clojure.string :as str] [clojure.set :as set]]
                 (-> written ns-form/locate-ns-form z/sexpr (nth 2) rest vec))
              written))))))

(defn ns-edit-handler-outcome
  "Runs `structural/handle-ns-edit` with `request` against a fresh file
   holding `source`. -> {:error-prefix s :unchanged? b}: the first 16 chars of
   the answered :error (nil when none), and whether the file is byte-identical."
  [source request]
  (let [path   (temp-source! source)
        result (structural/handle-ns-edit (assoc request :file path))
        error  (:error (r/rescue nil (json/read-str (:text result) :key-fn keyword)))]
    {:error-prefix (some-> error (subs 0 (min 16 (count error))))
     :unchanged?   (= source (slurp path))}))

(def ^:private unparseable-cases
  {:unclosed-ns    ["(ns app.broken (:require [clojure.string :as str])\n"
                    {:op "add-require" :ns "clojure.set" :as "set"}]
   :unclosed-later ["(ns app.broken)\n(defn f [x]\n"
                    {:op "add-require" :ns "clojure.set" :as "set"}]
   :meta-unclosed  ["^:a (ns app.broken)\n(def x [1 2\n"
                    {:op "remove-require" :ns "clojure.string"}]})

(deftrifecta ns-edit-unparseable ns-edit-handler-outcome
  {:golden-path "test/golden/hive-carto/ns-edit-unparseable.edn"
   :apply?      true
   :cases       unparseable-cases
   :gen         (gen/elements (vals unparseable-cases))
   :pred        #(and (contains? % :error-prefix) (boolean? (:unchanged? %)))
   :num-tests   5
   :mutations   [["no-error" (fn [source _] {:error-prefix nil :unchanged? true})]
                 ["wrote" (fn [_ _] {:error-prefix "ns-edit failed: " :unchanged? false})]]})

;; =============================================================================
;; Data recipes
;; =============================================================================

(def ^:private unmutated-scan-source
  "scan-source's fn value, captured before any mutation rebinds the var."
  data-scan/scan-source)

(deftrifecta data-scan-reader-seam data-scan/scan-source
  {:golden-path "test/golden/hive-carto/data-scan-reader-seam.edn"
   :apply? true
   :xf #(mapv (fn [hit] [(:old-body-str hit)
                         (get-in hit [:suggestion :new-body])
                         (get-in hit [:suggestion :refused :reason])])
              %)
   :cases {:reader-fn      ["(def f #(inc %))"
                            {:where {:pattern '(?reader-fn inc %)} :to '(?reader-fn dec %)}]
           :strict-list    ["(def f #(inc %))" {:where {:pattern '(inc ?x)} :to '(dec ?x)}]
           :strict-vector  ["(let [inc 1] (inc 2))" {:where {:pattern '(inc ?x)} :to '(dec ?x)}]
           :string-literal ["(def f [\"#(inc %)\" #(inc %)])" {:where {:pattern "#(inc %)"}}]
           :refused        ["(filter #(= (:a %) (:id %)) c)"
                            {:where {:pattern '(filter (?reader-fn = ?k (:id %)) ?c)}
                             :to    '(get-by ?c ?k)}]}
   :gen (gen/tuple (gen/elements ["(def f #(inc %))" "(inc 1)" "[inc 1]" "{{{ " ""])
                   (gen/elements [{:where {:pattern '(?reader-fn inc %)} :to '(?reader-fn dec %)}
                                  {:where {:pattern '(inc ?x)} :to '(dec ?x)}
                                  {:where {:pattern "#?(:clj 1)"}}]))
   :pred vector?
   :mutations [["no-results" (fn [& _] [])]
               ["list-only" (fn [& _] [{:old-body-str "(inc %)"}])]
               ["refusal-dropped" (fn [source spec]
                                    (mapv #(update % :suggestion dissoc :refused)
                                          (unmutated-scan-source source spec)))]]})

(deftest data-scan-takes-pattern-data-witness
  (testing "a recipe spells a fn literal (?reader-fn …), and the template keeps the #()"
    (let [[hit :as hits] (data-scan/scan-source "(def f #(inc %))"
                                                {:where {:pattern '(?reader-fn inc %)}
                                                 :to    '(?reader-fn dec %)})]
      (is (= 1 (count hits)))
      (is (= "#(inc %)" (:old-body-str hit)))
      (is (= "#(dec %)" (get-in hit [:suggestion :new-body])))))
  (testing "a string in recipe data is a string literal, never parsed as source"
    (is (= ["\"#(inc %)\""]
           (mapv :old-body-str (data-scan/scan-source "(def f [\"#(inc %)\" #(inc %)])"
                                                      {:where {:pattern "#(inc %)"}})))))
  (testing "scan-source stays total: a reader conditional in a string pattern is data"
    (is (= [] (data-scan/scan-source "(f 1)" {:where {:pattern "#?(:clj 1)"}}))))
  (testing "a refused suggestion names its reason instead of a silent nil"
    (is (= [:rewrite/escaped-placeholder]
           (mapv #(get-in % [:suggestion :refused :reason])
                 (data-scan/scan-source "(filter #(= (:a %) (:id %)) c)"
                                        {:where {:pattern '(filter (?reader-fn = ?k (:id %)) ?c)}
                                         :to    '(get-by ?c ?k)}))))))
