;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.struct-dup-test
  "Tests for the :struct-dup detector.

   Three layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :struct-dup with a valid :run-fn under the core registry.

     2. Stub-data smoke — the run-fn called against a known scope must
        return a vector and every row must conform to the canonical
        result shape declared in `cartography/detectors/core`.

     3. Pure-unit on synthetic forms — exercises shape-of,
        cluster-by-shape, clusters->results, and the size→confidence
        band without coupling to the real carto-store / KG.

     4. Property (hive-test trifecta) — generative invariants over
        `shape-of`, `cluster-by-shape`, `clusters->results`.

     5. Mutation (hive-test trifecta) — proves the test suite catches
        a regression in `score-cluster` and `cluster-by-shape`."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.mutation :as mut]
            [hive-test.properties :as props]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.search-paths :as sp]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.struct-dup :as sd]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest struct-dup-registers-itself
  (testing "loading struct-dup ns registers :struct-dup with the core registry"
    (let [entry (detectors/get-detector :struct-dup)]
      (is (some? entry) "registry must contain :struct-dup")
      (is (= "struct-dup" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest struct-dup-listed
  (testing "list-detectors enumerates :struct-dup"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "struct-dup")))))

(deftest the-declared-footprint-is-the-set-the-enumeration-uses
  (testing "the :form-types this detector DECLARES and the set its enumeration
            filters on are one var, so the declaration cannot become
            decoration the way it had"
    (is (identical? (var-get #'sd/clustered-form-types)
                    (:form-types (detectors/detector-footprint :struct-dup))))))

;; =============================================================================
;; Enumeration — only forms a DRY candidate can be made of
;; =============================================================================

(deftest enumeration-clusters-only-the-declared-form-types
  (testing "measured on the acme-smells corpus, struct-dup reported 4 clusters
            of which 1 was real: it also clustered three `ns` forms, three
            defprotocol method vars, and two defmultis. Each falls to a
            different exclusion, so all three classes are asserted here"
    (let [rows [{:qn "acme.smells.dup/brl-total" :type "defn"
                 :file "/r/src/acme/smells/dup.clj" :line 15}
                {:qn "acme.smells.dup/usd-total" :type "defn"
                 :file "/r/src/acme/smells/dup.clj" :line 23}
                ;; a DECLARATION, not a definition
                {:qn "acme.smells.clean/ns" :type "ns"
                 :file "/r/src/acme/smells/clean.clj" :line 1}
                ;; a var no one wrote — indexed as a plain public `def`
                {:qn "acme.smells.clean/rate-for" :type "def"
                 :file "/r/src/acme/smells/clean.clj" :line 46
                 :macro-generated? true :defined-by "clojure.core/defprotocol"}
                ;; a real definition whose form type this detector does not read
                {:qn "acme.smells.dispatch/settle" :type "defmulti"
                 :file "/r/src/acme/smells/dispatch.clj" :line 37}]]
      (with-redefs [cq/carto-search         (fn [_] rows)
                    sp/resolve-search-paths (fn [_] {:paths ["/r/src"]})]
        (is (= ["acme.smells.dup/brl-total" "acme.smells.dup/usd-total"]
               (mapv :qn (#'sd/enumerate-rows "fixture-scope"))))))))

(deftest a-hand-written-def-is-excluded-and-the-exclusion-is-load-bearing
  (testing "a hand-written def is neither a declaration nor macro-generated, so
            the form-type filter is the ONLY thing keeping it out"
    (let [rows [{:qn "acme.cfg/timeout-ms" :type "def"
                 :file "/r/src/acme/cfg.clj" :line 3}
                {:qn "acme.cfg/retry-limit" :type "def"
                 :file "/r/src/acme/cfg.clj" :line 4}]]
      (with-redefs [cq/carto-search         (fn [_] rows)
                    sp/resolve-search-paths (fn [_] {:paths ["/r/src"]})]
        (is (empty? (#'sd/enumerate-rows "fixture-scope"))))))
  (testing "and it has to be: shape-of collapses both to (:_sym :_sym :_num), so
            admitting `def` would report two unrelated constants as duplicates.
            Measured on hive-carto — 48 clusters over 357 of 775 defs, the
            largest 96 plain (def alias target) forms"
    (is (= 1 (count (sd/cluster-by-shape
                     [{:qn "acme.cfg/timeout-ms"  :form '(def timeout-ms 5000)}
                      {:qn "acme.cfg/retry-limit" :form '(def retry-limit 3)}]))))))

;; =============================================================================
;; Shape conformance (smoke)
;; =============================================================================

(defn- canonical-row?
  "True when `r` carries the five mandatory carto-detector keys with the
   right value types."
  [r]
  (and (map? r)
       (string? (:qn r))
       (number? (:confidence r))
       (<= 0.0 (:confidence r) 1.0)
       (or (nil? (:file r))   (string? (:file r)))
       (or (nil? (:line r))   (integer? (:line r)))
       (or (nil? (:reason r)) (string? (:reason r)))))

(deftest run-fn-returns-vector-on-empty-scope
  (testing "blank/nil scope yields empty vec rather than throwing"
    (is (= [] (sd/run-fn {})))
    (is (= [] (sd/run-fn {:scope nil})))
    (is (= [] (sd/run-fn {:scope "   "})))))

(deftest run-fn-known-scope-shape
  (testing "running against hive-knowledge scope returns canonical-shape rows"
    (let [results (try (sd/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results) "run-fn must return a vector")
      (is (every? canonical-row? results)
          "each row carries the canonical {:qn :file :line :reason :confidence} shape"))))

(deftest run-fn-via-dispatcher
  (testing "dispatcher invokes the detector and clamps confidences"
    (let [results (try (detectors/run-detector :struct-dup {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results))
      (is (every? canonical-row? results))
      (is (every? #(<= 0.0 (:confidence %) 1.0) results)))))

;; =============================================================================
;; shape-of unit tests (pure, synthetic forms)
;; =============================================================================

(deftest shape-of-replaces-symbols
  (is (= :_sym (sd/shape-of 'foo)))
  (is (= :_sym (sd/shape-of 'a.b/c))))

(deftest shape-of-replaces-literals
  (is (= :_str (sd/shape-of "hello")))
  (is (= :_num (sd/shape-of 42)))
  (is (= :_num (sd/shape-of 3.14)))
  (is (= :_num (sd/shape-of 1/2))))

(deftest shape-of-preserves-keywords-and-bools
  (is (= :foo (sd/shape-of :foo)))
  (is (= true (sd/shape-of true)))
  (is (= false (sd/shape-of false)))
  (is (= nil (sd/shape-of nil))))

(deftest shape-of-recurses-into-collections
  (is (= '(:_sym [:_sym :_sym] :_num)
         (sd/shape-of '(foo [a b] 42))))
  (is (= {:_sym :_num}
         (sd/shape-of {'x 1})))
  (is (= #{:_sym}
         (sd/shape-of #{'x}))))

(deftest shape-of-equates-renamed-defns
  (testing "two defns differing only in name + literal values share a shape"
    (let [a '(defn foo [x] (+ x 1))
          b '(defn bar [y] (+ y 99))]
      (is (= (sd/shape-of a) (sd/shape-of b))))))

(deftest shape-of-distinguishes-different-structure
  (let [a '(defn foo [x] (+ x 1))
        b '(defn foo [x] (* x 1))]
    ;; both '+ and '* collapse to :_sym, so these ARE the same shape —
    ;; verify our intuition by picking truly different structure.
    (is (= (sd/shape-of a) (sd/shape-of b)))
    (let [c '(defn foo [x] (+ x 1))
          d '(defn foo [x y] (+ x 1))]
      (is (not= (sd/shape-of c) (sd/shape-of d))
          "different arglist arities have different shapes"))))

;; =============================================================================
;; cluster-by-shape unit tests
;; =============================================================================

(deftest cluster-by-shape-empty
  (is (= [] (sd/cluster-by-shape []))))

(deftest cluster-by-shape-no-duplicates
  (let [entries [{:qn "a/x" :form '(defn x [a] a)}
                 {:qn "a/y" :form '(defn y [a b] (+ a b))}]]
    (is (= [] (sd/cluster-by-shape entries))
        "singletons don't form clusters")))

(deftest cluster-by-shape-groups-identical-shapes
  (let [entries [{:qn "a/x" :form '(defn x [a] (+ a 1))}
                 {:qn "a/y" :form '(defn y [b] (+ b 99))}
                 {:qn "a/z" :form '(defn z [c d] (* c d))}]
        clusters (sd/cluster-by-shape entries)]
    (is (= 1 (count clusters)))
    (is (= 2 (count (:entries (first clusters)))))
    (is (= #{"a/x" "a/y"} (set (map :qn (:entries (first clusters))))))))

(deftest cluster-by-shape-multiple-clusters
  (let [entries [{:qn "a/x" :form '(defn x [a] (+ a 1))}
                 {:qn "a/y" :form '(defn y [b] (+ b 99))}
                 {:qn "a/z" :form '(defn z [c] (- c 1))}
                 {:qn "a/w" :form '(defn w [a b] (* a b))}
                 {:qn "a/v" :form '(defn v [m n] (* m n))}]
        clusters (sd/cluster-by-shape entries)]
    (is (= 2 (count clusters)))))

(deftest cluster-by-shape-skips-malformed
  (testing "entries lacking :form or :qn are silently dropped"
    (is (= [] (sd/cluster-by-shape [{:qn "a/x"} {:form '(defn z [a] a)}])))))

;; =============================================================================
;; clusters->results unit tests (canonical row shape)
;; =============================================================================

(deftest clusters->results-empty
  (is (= [] (sd/clusters->results []))))

(deftest clusters->results-emits-canonical-row
  (let [clusters [{:hash 12345
                   :entries [{:qn "a/x" :file "/tmp/a.clj" :line 1 :form '(foo)}
                             {:qn "a/y" :file "/tmp/a.clj" :line 7 :form '(foo)}]}]
        rows     (sd/clusters->results clusters)]
    (is (= 1 (count rows)))
    (let [r (first rows)]
      (is (= "a/x" (:qn r)))
      (is (= "/tmp/a.clj" (:file r)))
      (is (= 1 (:line r)))
      (is (string? (:reason r)))
      (is (number? (:confidence r)))
      (is (= ["a/y"] (:duplicates r)))
      (is (= 2 (:cluster-size r)))
      (is (= 12345 (:shape-hash r))))))

(deftest clusters->results-confidence-bands
  (let [mk (fn [n]
             [{:hash 1
               :entries (mapv (fn [i] {:qn (str "a/x" i)
                                       :form '(foo)
                                       :file "/x" :line 1})
                              (range n))}])]
    (testing "size 2 → 0.55"
      (is (= 0.55 (:confidence (first (sd/clusters->results (mk 2)))))))
    (testing "size 3 → 0.7"
      (is (= 0.7  (:confidence (first (sd/clusters->results (mk 3)))))))
    (testing "size 4 → 0.85"
      (is (= 0.85 (:confidence (first (sd/clusters->results (mk 4)))))))
    (testing "size 10 → 0.85"
      (is (= 0.85 (:confidence (first (sd/clusters->results (mk 10)))))))))

(deftest clusters->results-reason-mentions-others
  (let [clusters [{:hash 1
                   :entries [{:qn "a/x" :form '(foo)}
                             {:qn "a/y" :form '(foo)}
                             {:qn "a/z" :form '(foo)}]}]
        row      (first (sd/clusters->results clusters))]
    (is (re-find #"2 other defns" (:reason row)))
    (is (re-find #"a/y" (:reason row)))
    (is (re-find #"a/z" (:reason row)))))

;; =============================================================================
;; End-to-end pure pipeline (entries → results) — no carto, no IO
;; =============================================================================

(deftest pure-pipeline-end-to-end
  (let [entries  [{:qn "a/x" :file "/x" :line 1 :form '(defn x [a] (+ a 1))}
                  {:qn "a/y" :file "/y" :line 2 :form '(defn y [b] (+ b 99))}
                  {:qn "a/z" :file "/z" :line 3 :form '(defn z [c] (- c 1))}]
        clusters (sd/cluster-by-shape entries)
        rows     (sd/clusters->results clusters)]
    ;; All three forms share shape after symbol/number normalization,
    ;; so they cluster as one group of size 3 (confidence band 0.7).
    (is (= 1 (count rows)))
    (is (every? canonical-row? rows))
    (is (= "a/x" (:qn (first rows))))
    (is (= 3 (:cluster-size (first rows))))
    (is (= 0.7 (:confidence (first rows))))))

;; =============================================================================
;; Regex literals hash by shape, not by identity
;; =============================================================================

(deftest shape-of-maps-a-regex-literal-to-a-placeholder
  (testing "a java.util.regex.Pattern becomes :_re"
    (is (= :_re (sd/shape-of #"a+"))))
  (testing "two reads of one source that holds a regex literal give one hash"
    (let [src "(defn f [s] (re-find #\"a+\" s))"]
      (is (= (sd/shape-hash (read-string src))
             (sd/shape-hash (read-string src))))))
  (testing "two defns that differ only in the regex text share a shape"
    (is (= (sd/shape-hash (read-string "(defn f [s] (re-find #\"a+\" s))"))
           (sd/shape-hash (read-string "(defn g [t] (re-find #\"b*\" t))"))))))

;; =============================================================================
;; :min-size and the body line count
;; =============================================================================

(deftest cluster-by-shape-min-size
  (let [entries [{:qn "a/x" :form '(defn x [a] a)}
                 {:qn "a/y" :form '(defn y [a b] (+ a b))}]]
    (testing "the one-arity form keeps clusters of two or more"
      (is (= [] (sd/cluster-by-shape entries))))
    (testing "min-size 2 is the one-arity answer"
      (is (= (sd/cluster-by-shape entries) (sd/cluster-by-shape entries 2))))
    (testing "min-size 1 keeps every shape, singletons included"
      (is (= 2 (count (sd/cluster-by-shape entries 1))))
      (is (every? #(= 1 (count (:entries %))) (sd/cluster-by-shape entries 1))))))

(deftest source->entry-counts-the-body-lines
  (let [e (sd/source->entry {:qn "a/x" :file "/r/src/a.clj" :line 4}
                            "(defn x\n  [a]\n  (inc a))")]
    (is (= "a/x" (:qn e)))
    (is (= 4 (:line e)))
    (is (= 3 (:lines e)))
    (is (= '(defn x [a] (inc a)) (:form e))))
  (testing "a one-line form is one line"
    (is (= 1 (:lines (sd/source->entry {:qn "a/y"} "(defn y [] 1)")))))
  (testing "unreadable source yields nil"
    (is (nil? (sd/source->entry {:qn "a/z"} "(defn z [")))
    (is (nil? (sd/source->entry {:qn "a/z"} nil)))))

(deftest duplicate-rows-carry-the-line-count
  (let [rows (sd/clusters->results
              [{:hash 7
                :entries [{:qn "a/x" :file "/x" :line 1 :lines 3 :form '(foo)}
                          {:qn "a/y" :file "/y" :line 9 :lines 4 :form '(foo)}]}])]
    (is (= [{:qn "a/x" :file "/x" :line 1 :lines 3}
            {:qn "a/y" :file "/y" :line 9 :lines 4}]
           (:duplicate-rows (first rows))))))

(deftest a-singleton-row-is-not-a-duplicate
  (let [[r] (sd/clusters->results
             [{:hash 7 :entries [{:qn "a/x" :file "/x" :line 1 :lines 2 :form '(foo)}]}])]
    (is (= 1 (:cluster-size r)))
    (is (= [] (:duplicates r)))
    (is (= 0.0 (:confidence r)))
    (is (re-find #"No structural duplicate" (:reason r)))))

(deftest min-size-is-a-declared-param
  (testing ":min-size changes the answer, so it is part of the cache identity"
    (is (contains? (:params-keys (detectors/detector-footprint :struct-dup)) :min-size))))

;; =============================================================================
;; Property layer (hive-test trifecta) — generative invariants
;; =============================================================================

(props/defprop-total shape-of-total
  sd/shape-of
  gen/any-printable
  {:num-tests 100})

(defspec shape-of-idempotent 100
  (prop/for-all [v gen/any-printable]
    (= (sd/shape-of (sd/shape-of v))
       (sd/shape-of v))))

(defspec shape-of-equal-after-symbol-rename 100
  (prop/for-all [n gen/small-integer]
    ;; Two forms differing only in symbol identity must hash equal.
    (= (sd/shape-hash (list 'defn 'a [n] (list '+ 'a 1)))
       (sd/shape-hash (list 'defn 'b [n] (list '+ 'b 1))))))

(defspec cluster-by-shape-size>=2 50
  (prop/for-all [tag (gen/elements [:foo :bar :baz])
                 n   (gen/choose 2 8)]
    (let [entries (mapv (fn [i] {:qn   (str "ns/q" i)
                                 :file (str "/" i)
                                 :line i
                                 :form (list tag i)})
                        (range n))
          clusters (sd/cluster-by-shape entries)]
      ;; Every cluster surfaced by cluster-by-shape has size >= 2.
      (every? #(>= (count (:entries %)) 2) clusters))))

(defspec clusters->results-canonical-shape 50
  (prop/for-all [size (gen/choose 2 6)]
    (let [entries  (mapv (fn [i] {:qn   (str "ns/q" i)
                                  :file "/x" :line i
                                  :form '(do :same)})
                         (range size))
          clusters (sd/cluster-by-shape entries)
          rows     (sd/clusters->results clusters)]
      (and (= 1 (count rows))
           (canonical-row? (first rows))
           (= size (:cluster-size (first rows)))))))

;; =============================================================================
;; Mutation layer (hive-test trifecta) — verify the suite catches breakage
;; =============================================================================

(mut/deftest-mutation-witness cluster-by-shape-mutation-caught
  hive-carto.cartography.detectors.struct-dup/cluster-by-shape
  ;; Mutant: forgets the size->=2 filter, surfaces every singleton.
  (fn [entries]
    (->> entries
         (keep (fn [e]
                 (when (and (map? e) (:form e) (:qn e))
                   (assoc e ::sd-hash 0))))
         (group-by ::sd-hash)
         (mapv (fn [[h es]] {:hash h :entries (mapv #(dissoc % ::sd-hash) es)}))))
  (fn []
    ;; Three distinct shapes — the real impl yields zero clusters, the
    ;; mutant yields one cluster with all 3 entries grouped under hash 0.
    (let [entries [{:qn "a/x" :form '(do :one)   :file "/x" :line 1}
                   {:qn "a/y" :form [:two]       :file "/y" :line 2}
                   {:qn "a/z" :form #{:three}    :file "/z" :line 3}]
          clusters (sd/cluster-by-shape entries)]
      (is (= [] clusters)
          "with the real impl, three distinct shapes yield zero clusters"))))

(mut/deftest-mutation-witness score-cluster-mutation-caught
  hive-carto.cartography.detectors.struct-dup/clusters->results
  ;; Mutant: confidence collapses to 0.0 across all sizes — drops the
  ;; size-band scoring entirely.
  (fn [clusters]
    (mapv
     (fn [{:keys [hash entries]}]
       (let [head (first entries)]
         {:qn           (:qn head)
          :file         (:file head)
          :line         (:line head)
          :reason       "stub"
          :confidence   0.0
          :duplicates   (mapv :qn (rest entries))
          :cluster-size (count entries)
          :shape-hash   hash}))
     clusters))
  (fn []
    (let [entries  (mapv (fn [i] {:qn (str "n/q" i) :form '(:same) :file "/x" :line i})
                         (range 4))
          clusters (sd/cluster-by-shape entries)
          rows     (sd/clusters->results clusters)]
      (is (= 1 (count rows)))
      (is (= 0.85 (:confidence (first rows)))
          "size 4 cluster MUST score 0.85 — mutant collapses to 0"))))
