;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.complexity-test
  "Coverage for the structural-complexity detector.

   The metric core is a pure source->map projection, so it is covered by a
   golden table plus two invariants that hold for ANY body: wrapping a body
   in one `when` adds exactly one to both cyclomatic and nesting-depth, and
   wrapping it in one `and` of two operands adds one to cyclomatic and none
   to nesting-depth. Those two separate the axes the detector claims are
   independent.

   `over-thresholds` gets the trifecta — it is the decision the row shape
   rests on, and its mutants are the ways a threshold check goes wrong.

   `acme-corpus-calibration` is the recall/precision measurement against the
   acme-smells corpus and its ground-truth manifest. It is tagged
   ^:calibration and skips when the corpus is absent, because the corpus is
   a sibling project rather than a test resource."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.detectors.complexity :as cx]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.carto-editing.queries :as cq]
            [rewrite-clj.zip :as z]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-dsl.result :as r]
            [hive-carto.cartography.detectors.rebinding :as rb]))

;; =============================================================================
;; Golden table — hand-computed metrics for shapes the detector must separate
;; =============================================================================

(def ^:private cases
  [{:label "trivial"
    :source "(defn f [x] x)"
    :expect {:cyclomatic 1 :nesting-depth 0 :arity 1 :rebinding 0}}

   {:label "one if"
    :source "(defn f [x] (if x 1 2))"
    :expect {:cyclomatic 2 :nesting-depth 1 :arity 1 :rebinding 0}}

   ;; A cond ladder is branchy and FLAT — the discriminator against nesting.
   {:label "flat cond ladder"
    :source "(defn f [x]\n  (cond (= x 1) :a (= x 2) :b (= x 3) :c :else :d))"
    :expect {:cyclomatic 4 :nesting-depth 1 :arity 1 :rebinding 0}}

   ;; :else is not a branch.
   {:label "cond without else"
    :source "(defn f [x] (cond (= x 1) :a (= x 2) :b))"
    :expect {:cyclomatic 3 :nesting-depth 1 :arity 1 :rebinding 0}}

   ;; and/or contribute (count args)-1 and do NOT nest.
   {:label "and does not nest"
    :source "(defn f [a b c] (if (and a b c) 1 2))"
    :expect {:cyclomatic 4 :nesting-depth 1 :arity 3 :rebinding 0}}

   ;; A pyramid is both branchy and deep — let counts toward depth.
   {:label "let pyramid"
    :source "(defn f [m]\n  (if (map? m)\n    (let [x (:x m)]\n      (if x\n        (let [y (:y m)]\n          (if y :ok :no-y))\n        :no-x))\n    :not-map))"
    :expect {:cyclomatic 4 :nesting-depth 5 :arity 1 :rebinding 0}}

   ;; case: branches minus the trailing default.
   {:label "case with default"
    :source "(defn f [k] (case k :a 1 :b 2 :c 3 0))"
    :expect {:cyclomatic 4 :nesting-depth 1 :arity 1 :rebinding 0}}

   {:label "case without default"
    :source "(defn f [k] (case k :a 1 :b 2 :c 3))"
    :expect {:cyclomatic 4 :nesting-depth 1 :arity 1 :rebinding 0}}

   ;; catch clauses are branches; try nests.
   {:label "try with two catches"
    :source "(defn f [x]\n  (try (parse x)\n    (catch NumberFormatException _ nil)\n    (catch Exception _ nil)))"
    :expect {:cyclomatic 3 :nesting-depth 1 :arity 1 :rebinding 0}}

   ;; & is not a parameter; the rest symbol is.
   {:label "rest arglist"
    :source "(defn f [a b & more] a)"
    :expect {:cyclomatic 1 :nesting-depth 0 :arity 3 :rebinding 0}}

   ;; Multi-arity reports the WIDEST arglist.
   {:label "multi-arity takes the widest"
    :source "(defn f ([a] a) ([a b] a) ([a b c d] a))"
    :expect {:cyclomatic 1 :nesting-depth 0 :arity 4 :rebinding 0}}

   ;; A vector literal in the body is not an arglist.
   {:label "body vector is not an arglist"
    :source "(defn f [x] [x x x x x x x x])"
    :expect {:cyclomatic 1 :nesting-depth 0 :arity 1 :rebinding 0}}

   ;; `#(...)` is ONE node whose children are the elements — the head lives a
   ;; level up from where a `:list` guard looks for it, so a branch inside an
   ;; anonymous fn literal is exactly the case a naive walk drops.
   {:label "branch inside a fn literal is counted"
    :source "(defn f [xs] (map #(if % 1 2) xs))"
    :expect {:cyclomatic 2 :nesting-depth 1 :arity 1 :rebinding 0}}

   ;; The split-rebound-symbol precondition: 3 bindings of `s` = 2 rebinds.
   {:label "rebinding run"
    :source "(defn f [x]\n  (let [s x\n        s (inc s)\n        s (inc s)]\n    s))"
    :expect {:cyclomatic 1 :nesting-depth 1 :arity 1 :rebinding 2}}

   {:label "distinct bindings are not rebinding"
    :source "(defn f [x]\n  (let [a x\n        b (inc a)\n        c (inc b)]\n    c))"
    :expect {:cyclomatic 1 :nesting-depth 1 :arity 1 :rebinding 0}}])

(defn- metrics
  "Metrics of `source`, or nil when `metrics-of` refuses it."
  [source]
  (:ok (cx/metrics-of source)))

(deftest metrics-of-golden
  (doseq [{:keys [label source expect]} cases]
    (testing label
      (let [got (metrics source)]
        (is (some? got) (str label " must parse"))
        (doseq [[k v] expect]
          (is (= v (get got k))
              (str label " :" (name k) " expected " v " got " (get got k))))))))

(deftest metrics-of-tolerates-unparseable
  (is (= :source/unreadable (:error (cx/metrics-of "(defn f [x"))))
  (is (= :source/unreadable
         (:error (rb/generate-rebinding "acme.test/f" "(let [s 1 s (inc s)] s"))))
  (is (= :complexity/not-a-threadable-let
         (:error (rb/generate-rebinding "acme.test/f" "(let [a 1 b 2] b)"))))
  (is (= :complexity/invalid-qn (:error (rb/generate-rebinding "f" "(let [s 1 s (inc s)] s)")))))

(def ^:private gen-rebinding-chain
  (gen/let [sym   (gen/elements '[value s acc x])
            start gen/small-integer
            steps (gen/vector (gen/one-of [(gen/return 'inc)
                                           (gen/fmap #(list '+ %) gen/small-integer)
                                           (gen/fmap #(list '* %) gen/small-integer)]) 1 8)]
    (let [seed (list 'identity start)
          calls (map #(if (symbol? %) (list % sym) (list* (first %) sym (rest %))) steps)
          bindings (into [sym seed] (mapcat #(vector sym %)) calls)]
      {:sym sym :bindings bindings :thread (list* 'clojure.core/-> seed steps)})))

(defspec rebinding-generator-threads-one-symbol 200
  (prop/for-all [{:keys [sym bindings thread]} gen-rebinding-chain]
    (let [form (list 'let bindings sym)
          qn "acme.test/f"
          expected {:proposed thread
                    :allowed-new-edges [{:from qn :to "clojure.core/->"}]}]
      (every? (fn [input]
                (let [result (rb/generate-rebinding qn input)]
                  (= expected (some-> (:ok result) (update :proposed edn/read-string)))))
              [form (pr-str form)]))))

(defspec rebinding-generator-refuses-non-chains 200
  (prop/for-all [{:keys [sym bindings]} gen-rebinding-chain
                 ignored gen/small-integer]
    (let [last-step (dec (count bindings))]
      (every? (fn [bindings']
                (r/err? (rb/generate-rebinding "acme.test/f" (list 'let bindings' sym))))
              [(into ['other ignored 'other '(inc other)] bindings)
               (assoc bindings last-step (list 'inc ignored))
               (assoc bindings 0 [sym])
               (assoc bindings last-step (list '- ignored sym))
               (assoc bindings last-step (list '+ sym (list 'inc sym)))
               (assoc bindings last-step (list 'clojure.core/if sym 1 0))
               (assoc bindings last-step (list 'or sym ignored))]))))

(deftest row->smell-contract-table
  (let [metrics {:rebinding 2 :cyclomatic 12 :nesting-depth 8 :arity 5 :body-loc 50}
        common {:qn "acme.test/f" :file "acme/test.clj" :line 42 :metrics metrics}
        dimensions [:nesting-depth :cyclomatic :rebinding :arity :body-loc]]
    (doseq [worst dimensions]
      (let [flagged (vec (distinct (cons worst dimensions)))
            row (assoc common :worst worst :dimensions flagged :kind :ignored
                       :confidence 0.95 :score 2 :reason "ignored" :proposal {})
            smell (cx/row->smell row)]
        (is (= (assoc common :kind worst :dimensions flagged) smell))
        (is (m/validate cx/ComplexitySmell smell))
        (is (not (m/validate cx/ComplexitySmell (assoc smell :proposal {}))))))
    (is (nil? (cx/row->smell (assoc common :worst :unknown))))))

(deftest complexity-rows-carry-formula-proposals-for-supported-dimensions
  (let [base {:qn "acme.test/f" :file "acme/test.clj" :line 42}
        nesting "(defn f [x] (if x (when x x) nil))"
        rebinding "(defn f [] (let [s 1 s (inc s)] s))"]
    (doseq [[kind source thresholds] [[:nesting-depth nesting {:nesting-depth 1}]
                                      [:rebinding rebinding {}]]]
      (let [row (cx/source->row (assoc base :source source :thresholds thresholds))
            smell (assoc (select-keys row [:qn :file :metrics :dimensions]) :kind kind)]
        (is (= kind (:worst row)))
        (is (m/validate cx/ComplexitySmell smell))
        (is (= {:formula-smell smell :command (str "carto formula smell=" (pr-str smell))}
               (:proposal row)))))
    (let [row (cx/source->row (assoc base :source nesting :thresholds {:arity 0}))]
      (is (= :arity (:worst row)))
      (is (not (contains? row :proposal))))))

(deftest threadable-lets-table
  (let [lets (fn [source]
               (mapv #(select-keys % [:symbol :rebindings])
                     (rb/threadable-lets (z/of-string source))))]
    (doseq [[label source expect]
            [["one threadable let"
              "(defn f [x] (let [s x s (inc s) s (+ s 2)] s))"
              [{:symbol 's :rebindings 2}]]
             ["a let that is not a chain"
              "(defn f [x] (let [a x b (inc a)] b))"
              []]
             ["two lets across arities, source order"
              "(defn f ([x] (let [s x s (inc s)] s)) ([x y] (let [t y t (dec t) t (dec t)] t)))"
              [{:symbol 's :rebindings 1} {:symbol 't :rebindings 2}]]
             ["no let at all" "(defn f [x] x)" []]]]
      (testing label
        (is (= expect (lets source)))))))

(deftest rebinding-action-plan-selects-the-sole-match
  (let [plan (fn [source n] (rb/rebinding-action-plan "demo/f" nil source n))
        chain "(defn f [x] (let [s x s (inc s)] s))"]
    (testing "one match yields the request envelope"
      (is (= {:command "action_plan" :verb "split-rebound-symbol" :qn "demo/f" :symbol "s"}
             (select-keys (:ok (plan chain 1)) [:command :verb :qn :symbol]))))
    (testing "scope rides along only when given"
      (is (= "demo" (get-in (rb/rebinding-action-plan "demo/f" "demo" chain 1) [:ok :scope])))
      (is (not (contains? (:ok (plan chain 1)) :scope))))
    (testing "every refusal names its reason"
      (doseq [[source n reason]
              [[chain 2 :complexity/no-unique-threadable-let]
               [chain 0 :complexity/no-rebinding]
               ["(defn f ([x] (let [s x s (inc s)] s)) ([x y] (let [t y t (dec t)] t)))" 1
                :complexity/no-unique-threadable-let]
               ["(def f (let [s 1 s (inc s)] s))" 1 :source/not-a-defn]
               ["(defn f [x" 1 :source/unreadable]]]
        (is (= reason (:error (plan source n))) source)))))

;; =============================================================================
;; forms-by-name — the per-file collect inversion (pure)
;; =============================================================================

(def ^:private multi-defn-file
  (str "(ns acme.core)\n\n"
       "(defn alpha [x] (if x 1 2))\n\n"
       "(defn- beta [a b] (and a b))\n\n"
       ";; a plain def is not a defn\n"
       "(def not-a-defn 42)\n\n"
       "(defn ^:private gamma\n  \"doc\"\n  [x]\n  (let [y x] y))\n"))

(deftest forms-by-name-indexes-every-defn
  (let [m (cx/forms-by-name multi-defn-file)]
    (is (some? m) "source must parse")
    (testing "defn, defn- and a metadata-named defn are all indexed"
      (is (contains? m "alpha"))
      (is (contains? m "beta"))
      (is (contains? m "gamma")))
    (testing "a non-defn def and the ns form are not indexed"
      (is (not (contains? m "not-a-defn")))
      (is (not (contains? m "acme.core"))))
    (testing "each singly-defined name maps to exactly one verbatim source"
      (is (= 1 (count (get m "alpha"))))
      (is (= 1 (count (get m "gamma")))))
    (testing "the indexed source is byte-parity with metrics-of on the literal"
      (is (= (metrics "(defn alpha [x] (if x 1 2))")
             (metrics (first (get m "alpha")))))
      (is (= (metrics "(defn- beta [a b] (and a b))")
             (metrics (first (get m "beta"))))))))

(deftest forms-by-name-marks-collisions-ambiguous
  (testing "a name defined twice maps to a vector of both sources, so the caller falls back"
    (let [m (cx/forms-by-name "(defn dup [x] x)\n\n(defn dup [x y] (if x y x))\n")]
      (is (= 2 (count (get m "dup"))))))
  (testing "unparseable source yields nil, not a throw"
    (is (nil? (cx/forms-by-name "(defn oops [x")))))

(deftest file-defns-names-each-defn-by-its-namespace
  (is (= [{:qn "a.b/f" :line 2} {:qn "a.b/g" :line 4}]
         (mapv #(dissoc % :source)
               (cx/file-defns "(ns a.b)\n(defn f [x] x)\n(def y 1)\n(defn- g [] 2)"))))
  (testing "undesired: a file with no ns form or unreadable source yielding rows"
    (is (= [] (cx/file-defns "(defn f [x] x)")))
    (is (= [] (cx/file-defns "(ns a.b) (defn f [x")))))

(deftest abs-paths-reads-relative-paths-against-the-root
  (is (= ["/r/src" "/abs/x" "/r/test"] (cx/abs-paths "/r/" ["src" "/abs/x/" " " "./test"])))
  (is (= ["/r/src"] (cx/abs-paths "/r" "src")))
  (is (= ["/abs"] (cx/abs-paths nil ["rel" "/abs"])) "no root: a relative path is dropped"))

(deftest run-fn-with-paths-measures-only-that-slice
  (let [root  (.toFile (java.nio.file.Files/createTempDirectory
                        "cx-paths" (make-array java.nio.file.attribute.FileAttribute 0)))
        write (fn [rel src] (let [f (io/file root rel)] (io/make-parents f) (spit f src)))
        deep  "(defn deep [x] (if x (if x (if x (if x (if x (if x (if x (if x (if x (if x 1)))))))))))"]
    (write "src/a/one.clj" (str "(ns a.one)\n" deep "\n(defn ok [] 1)"))
    (write "src/b/two.clj" (str "(ns b.two)\n" deep))
    (write ".worktrees/x/src/a/one.clj" (str "(ns a.one)\n" deep))
    (let [run (fn [paths] (cx/run-fn {:scope (.getPath root) :paths paths}))]
      (testing "desired: only defns under the path, with their file and line"
        (let [rows (run ["src/a"])]
          (is (= ["a.one/deep"] (mapv :qn rows)))
          (is (= 2 (:line (first rows))))
          (is (str/ends-with? (:file (first rows)) "/src/a/one.clj"))))
      (testing "desired: a worktree copy under the root is never read"
        (is (= #{"a.one/deep" "b.two/deep"} (set (map :qn (run ["."]))))))
      (testing "undesired: a path with no source answering rows"
        (is (= [] (run ["nope"])))))))

(deftest a-search-that-fills-its-cap-is-recorded-as-truncated
  (let [{:keys [results]}
        (with-redefs [cq/carto-search (fn [{:keys [limit]}]
                                        (vec (repeat limit {:qn "a/b" :file ""})))
                      cq/carto-source (constantly nil)]
          (cerr/capture-run-results #(cx/run-fn {:scope "some-scope"})))]
    (is (seq results))
    (is (every? #(= :carto/budget-exhausted (get-in % [1 :result :error])) results))))

;; =============================================================================
;; Invariants that separate the two axes
;; =============================================================================

(def ^:private gen-body
  (gen/elements ["x"
                 "(if x 1 2)"
                 "(let [y x] y)"
                 "(cond (= x 1) :a :else :b)"
                 "(case x :a 1 0)"
                 "(map #(inc %) x)"
                 "(try x (catch Exception _ nil))"]))

(defspec when-adds-exactly-one-to-both-axes 200
  (prop/for-all [body gen-body]
    (let [base (metrics (str "(defn f [x] " body ")"))
          wrapped (metrics (str "(defn f [x] (when x " body "))"))]
      (and (= (inc (:cyclomatic base)) (:cyclomatic wrapped))
           (= (inc (:nesting-depth base)) (:nesting-depth wrapped))))))

(defspec and-adds-a-branch-but-no-depth 200
  (prop/for-all [body gen-body]
    (let [base (metrics (str "(defn f [x] " body ")"))
          wrapped (metrics (str "(defn f [x] (and x " body "))"))]
      (and (= (inc (:cyclomatic base)) (:cyclomatic wrapped))
           (= (:nesting-depth base) (:nesting-depth wrapped))))))

;; =============================================================================
;; round-half-up — host-free rounding (pure, clojure.core only)
;; =============================================================================

(def ^:private gen-non-negative-double
  (gen/double* {:min 0.0 :max 1e9 :NaN? false :infinite? false}))

(defspec round-half-up-equals-math-round 200
  (prop/for-all [x gen-non-negative-double]
    (= (#'hive-carto.cartography.detectors.complexity/round-half-up x) (Math/round x))))

;; Exact doubles where the lossy (+ x 0.5) implementation betrayed the
;; contract: at the float edge the addition itself rounds up.
(deftest round-half-up-float-edge
  (let [f #'hive-carto.cartography.detectors.complexity/round-half-up]
    (is (= 0          (f 0.49999999999999994)))
    (is (= 1          (f 0.5)))
    (is (= 3          (f 2.5)))
    (is (= 2          (f 2.4999999999999996)))
    (is (= 0          (f 0.0)))
    (is (= 1000000000 (f 1e9)))))

;; =============================================================================
;; ->limit — parse-long replacement for Long/parseLong
;; =============================================================================

(deftest ->limit-tests
  (testing "->limit examples"
    (let [f #'hive-carto.cartography.detectors.complexity/->limit]
      (is (= 12  (f "12")))
      (is (= 7   (f " 7 ")))
      (is (= nil (f "x")))
      (is (= nil (f "1.5")))
      (is (= 9   (f 9)))
      (is (= nil (f nil)))
      (is (= 3   (f 3.9))))))

;; =============================================================================
;; over-thresholds — the decision the row rests on
;; =============================================================================

(def ^:private gen-metrics
  (gen/let [c (gen/choose 1 40)
            n (gen/choose 0 16)
            a (gen/choose 0 10)
            l (gen/choose 1 300)
            r (gen/choose 0 6)]
    {:cyclomatic c :nesting-depth n :arity a :body-loc l :rebinding r}))

(def ^:private gen-args
  (gen/tuple gen-metrics (gen/return cx/default-thresholds)))

(def ^:private clean-metrics
  {:cyclomatic 1 :nesting-depth 0 :arity 1 :body-loc 3 :rebinding 0})

(deftrifecta over-thresholds
  hive-carto.cartography.detectors.complexity/over-thresholds
  {:golden-path "test/golden/carto/complexity-over-thresholds.edn"
   :apply?      true
   :cases
   {:clean          [clean-metrics cx/default-thresholds]
    ;; Exactly AT the limit is not over it.
    :at-the-limit   [(merge clean-metrics {:cyclomatic 9 :nesting-depth 6
                                           :arity 4 :body-loc 48 :rebinding 0})
                     cx/default-thresholds]
    :one-over       [(merge clean-metrics {:cyclomatic 10}) cx/default-thresholds]
    :nesting-only   [(merge clean-metrics {:nesting-depth 13}) cx/default-thresholds]
    :arity-only     [(merge clean-metrics {:arity 9}) cx/default-thresholds]
    :rebinding-only [(merge clean-metrics {:rebinding 5}) cx/default-thresholds]
    ;; Order is by remediation mechanicality, not by metric magnitude.
    :two-dims       [(merge clean-metrics {:cyclomatic 12 :nesting-depth 13})
                     cx/default-thresholds]
    :all-dims       [{:cyclomatic 67 :nesting-depth 14 :arity 9
                      :body-loc 301 :rebinding 6}
                     cx/default-thresholds]
    ;; An unknown dimension in the threshold map contributes nothing.
    :unknown-dim    [clean-metrics (assoc cx/default-thresholds :fanout 2)]}
   :gen       gen-args
   :pred      vector?
   :num-tests 300
   :mutations
   [;; >= instead of > — everything sitting exactly at the limit now trips.
    ;; Killed by :at-the-limit.
    ["inclusive-comparison"
     (fn [metrics thresholds]
       (into [] (filter (fn [dim]
                          (when-let [limit (get thresholds dim)]
                            (>= (get metrics dim 0) limit))))
             [:nesting-depth :cyclomatic :rebinding :arity :body-loc]))]
    ;; Report every dimension present, not only the ones over. Killed by :clean.
    ["report-all-dims"
     (fn [metrics _] (into [] (keys metrics)))]
    ;; Magnitude order instead of remediation order. Killed by :two-dims.
    ["sort-by-magnitude"
     (fn [metrics thresholds]
       (->> [:nesting-depth :cyclomatic :rebinding :arity :body-loc]
            (filter (fn [dim]
                      (when-let [limit (get thresholds dim)]
                        (> (get metrics dim 0) limit))))
            (sort-by #(- (get metrics % 0)))
            vec))]
    ;; A missing metric reads as over. Killed by :unknown-dim.
    ["missing-metric-trips"
     (fn [metrics thresholds]
       (into [] (filter (fn [dim] (> (get metrics dim 999) (get thresholds dim 0))))
             (keys thresholds)))]
    ["always-empty" (fn [_ _] [])]]})

;; =============================================================================
;; Calibration against the acme-smells corpus
;; =============================================================================

(def ^:private corpus-root
  (or (System/getenv "ACME_SMELLS_ROOT")
      "/home/charlie/PP/hive/acme-smells"))

(defn- corpus-source
  "Verbatim source of the top-level `defn` named `sym` in `file`, or nil.

   Walks top-level forms with a zipper rather than slicing the text: a
   regex slice cuts the form at the wrong place exactly when the body is
   complex, which is every form this test cares about."
  [file sym]
  (when (.exists (io/file file))
    (let [head (re-pattern (str "^\\(defn-? "
                                (java.util.regex.Pattern/quote sym)
                                "[\\s\\n]"))]
      (loop [loc (z/of-string (slurp file))]
        (when-not (or (nil? loc) (z/end? loc))
          (let [s (try (z/string loc) (catch Exception _ ""))]
            (if (re-find head s)
              s
              (recur (z/right loc)))))))))

(deftest ^:calibration acme-corpus-calibration
  (let [manifest-file (io/file corpus-root "resources/acme/manifest.edn")]
    (if-not (.exists manifest-file)
      (println "SKIP acme-corpus-calibration — corpus absent at" corpus-root)
      (let [manifest (edn/read-string (slurp manifest-file))
            planted (filter :metrics (:planted manifest))]
        (testing "every planted metric matches the detector's measurement"
          (doseq [{:keys [qn metrics]} planted]
            (let [[ns-part name-part] (clojure.string/split qn #"/")
                  file (io/file corpus-root "src"
                                (str (clojure.string/replace
                                      (clojure.string/replace ns-part "." "/")
                                      "-" "_")
                                     ".clj"))
                  source (corpus-source file name-part)]
              (is (some? source) (str "corpus source for " qn))
              (when source
                (let [got (metrics source)]
                  (doseq [[k v] metrics]
                    (is (= v (get got k))
                        (str qn " :" (name k) " manifest says " v
                             ", detector says " (get got k)))))))))))))
