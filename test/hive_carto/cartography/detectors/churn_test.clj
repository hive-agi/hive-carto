;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.churn-test
  "Tests for the :churn detector.

   Three layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :churn with a valid :run-fn under the core registry.

     2. Pure scoring (`score-fn`, `clamp-confidence`) — covers the
        arithmetic kernel without touching git or the filesystem.

     3. Pure aggregation (`rows->candidates`) — synthesizes file→stats
        maps and asserts the canonical row shape, drop-zero rule,
        confidence ramp, and DESC sort by confidence.

   No git, no slurp, no carto-store coupling — the impure helpers are
   exercised only indirectly through the run-fn smoke test."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.mutation :as mut]
            [hive-test.properties :as props]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.test-support.repos :as repos]
            [hive-carto.cartography.detectors.churn :as churn]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest churn-registers-itself
  (testing "loading churn ns registers :churn with the core registry"
    (let [entry (detectors/get-detector :churn)]
      (is (some? entry) "registry must contain :churn")
      (is (= "churn" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest churn-listed
  (testing "list-detectors enumerates :churn"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "churn")))))

;; =============================================================================
;; Shape conformance (smoke against blank/nil scope — no git invoked)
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
    (is (= [] (churn/run-fn {})))
    (is (= [] (churn/run-fn {:scope nil})))
    (is (= [] (churn/run-fn {:scope "   "})))))

;; =============================================================================
;; Repo-root resolution
;; -----------------------------------------------------------------------------
;; Pre-fix bug: detector defaulted straight to JVM cwd when :repo-root
;; was absent, so `carto_detect detector=churn scope=hive-knowledge`
;; resolved every qn->file under the wrong tree (typically the cwd of
;; whatever JVM hosted the MCP server) and silently returned [].
;; =============================================================================

(deftest resolve-repo-root-precedence
  (testing "explicit :repo-root, :paths, scope-lookup, cwd fallback ordered"
    (let [resolve-repo-root @#'churn/resolve-repo-root
          paths->repo-root  @#'churn/paths->repo-root
          cwd               (System/getProperty "user.dir")]
      (testing "explicit :repo-root wins over :paths"
        (is (= "/tmp"
               (resolve-repo-root "hive-knowledge" "/tmp" ["/var"]))))
      (testing "blank/whitespace :repo-root ignored, :paths takes over"
        (is (= "/tmp"
               (resolve-repo-root "hive-knowledge" "   " ["/tmp"]))))
      (testing ":paths picks first existing-dir entry; nonexistent skipped"
        (is (= "/tmp"
               (paths->repo-root ["/does/not/exist/anywhere" "/tmp"]))))
      (testing ":paths empty/nil falls through"
        (is (nil? (paths->repo-root [])))
        (is (nil? (paths->repo-root nil))))
      (testing "no override AND no scope -> JVM cwd (last-resort fallback)"
        (is (= cwd (resolve-repo-root nil nil nil)))))))

(deftest run-fn-honors-explicit-paths
  (testing "caller-supplied :paths anchors the detector to that tree"
    ;; The sibling repo is DERIVED, not named as a /home/<user> literal, and its
    ;; absence SKIPS loudly instead of silently asserting nothing.
    (repos/when-sibling
     "run-fn-honors-explicit-paths" "hive-knowledge"
     (fn [hk]
       (let [rows (churn/run-fn {:scope "hive-knowledge" :paths [hk]})]
         (is (vector? rows))
         (when (seq rows)
           (let [r (first rows)]
             (is (canonical-row? r))
             (is (.startsWith ^String (:file r) hk)
                 "every emitted :file must live under the explicit :paths root"))))))))

;; =============================================================================
;; score-fn (pure)
;; =============================================================================

(deftest score-fn-basic
  (is (= 0 (churn/score-fn 0 0)))
  (is (= 0 (churn/score-fn 0 100)))
  (is (= 0 (churn/score-fn 5 0)))
  (is (= 50 (churn/score-fn 5 10)))
  (is (= 5000 (churn/score-fn 50 100))))

(deftest score-fn-defensive
  (testing "negative or non-numeric inputs collapse to 0"
    (is (= 0 (churn/score-fn -1 10)))
    (is (= 0 (churn/score-fn 10 -1)))
    (is (= 0 (churn/score-fn nil 10)))
    (is (= 0 (churn/score-fn 10 nil)))
    (is (= 0 (churn/score-fn "5" "10")))))

;; =============================================================================
;; clamp-confidence (pure)
;; =============================================================================

(deftest clamp-confidence-bounds
  (is (= 0.0 (churn/clamp-confidence 0 5000.0)))
  (is (= 1.0 (churn/clamp-confidence 5000 5000.0)))
  (is (= 1.0 (churn/clamp-confidence 99999 5000.0))
      "saturation: way-over-max clamps to 1.0")
  (is (= 0.5 (churn/clamp-confidence 2500 5000.0))))

(deftest clamp-confidence-defensive
  (testing "non-numeric score → 0; non-positive max → defaults to 1.0"
    (is (= 0.0 (churn/clamp-confidence nil 5000.0)))
    (is (= 0.0 (churn/clamp-confidence "x" 5000.0)))
    (is (= 1.0 (churn/clamp-confidence 5 0))
        "max=0 falls back to 1.0 then 5/1.0 → clamps to 1.0")
    (is (= 1.0 (churn/clamp-confidence 5 -10)))))

(deftest clamp-confidence-low-churn-small-file
  (testing "1 commit on a 50-loc file → score=50, confidence ~0.01 (deprioritized)"
    (let [s (churn/score-fn 1 50)
          c (churn/clamp-confidence s 5000.0)]
      (is (= 50 s))
      (is (< c 0.05)))))

;; =============================================================================
;; rows->candidates (pure aggregation)
;; =============================================================================

(deftest rows->candidates-empty
  (is (= [] (churn/rows->candidates {}))))

(deftest rows->candidates-drops-zero-score
  (let [stats {"a.clj" {:churn 0 :loc 100}
               "b.clj" {:churn 5 :loc 0}
               "c.clj" {:churn 0 :loc 0}}]
    (is (= [] (churn/rows->candidates stats))
        "any factor 0 → drop entry")))

(deftest rows->candidates-canonical-shape
  (let [stats   {"hot.clj" {:churn 10 :loc 200}}
        file->q {"hot.clj" "my.ns.core/foo"}
        rows    (churn/rows->candidates stats file->q)]
    (is (= 1 (count rows)))
    (let [r (first rows)]
      (is (canonical-row? r))
      (is (= "my.ns.core/__file__" (:qn r)))
      (is (= "hot.clj" (:file r)))
      (is (= 1 (:line r)))
      (is (= 10 (:churn r)))
      (is (= 200 (:loc r)))
      (is (= 2000 (:score r)))
      (is (re-find #"Hotspot:" (:reason r)))
      (is (re-find #"10 commits" (:reason r)))
      (is (re-find #"200 LOC" (:reason r))))))

(deftest rows->candidates-unknown-ns-fallback
  (testing "missing file→qn entry falls back to 'unknown' ns sentinel"
    (let [stats {"orphan.clj" {:churn 3 :loc 50}}
          rows  (churn/rows->candidates stats {})]
      (is (= 1 (count rows)))
      (is (= "unknown/__file__" (:qn (first rows)))))))

(deftest rows->candidates-sorted-desc
  (testing "rows sorted by :confidence DESC"
    (let [stats {"cold.clj" {:churn 1  :loc 50}    ;; score 50
                 "warm.clj" {:churn 10 :loc 100}   ;; score 1000
                 "hot.clj"  {:churn 50 :loc 200}}  ;; score 10000 → clamped 1.0
          rows  (churn/rows->candidates stats {})]
      (is (= 3 (count rows)))
      (is (= ["hot.clj" "warm.clj" "cold.clj"] (mapv :file rows)))
      (is (apply >= (mapv :confidence rows))))))

(deftest rows->candidates-confidence-saturation
  (let [stats {"big.clj" {:churn 100 :loc 100}}    ;; 10000 → clamped
        rows  (churn/rows->candidates stats {})]
    (is (= 1.0 (:confidence (first rows))))))

(deftest rows->candidates-since-days-in-reason
  (testing ":since-days option threads into the :reason string"
    (let [stats {"f.clj" {:churn 2 :loc 100}}
          rows  (churn/rows->candidates stats {} {:since-days 30})]
      (is (re-find #"30d" (:reason (first rows)))))))

(deftest rows->candidates-custom-max-score
  (testing ":max-score option replaces the default saturation point"
    (let [stats {"f.clj" {:churn 2 :loc 100}}      ;; score 200
          rows  (churn/rows->candidates stats {} {:max-score 200.0})]
      (is (= 1.0 (:confidence (first rows)))))))

;; =============================================================================
;; parse-name-only-log (pure) — the one-pass git log parser
;; =============================================================================

(def ^:private h1 (apply str (repeat 40 "a")))
(def ^:private h2 (apply str (repeat 40 "b")))
(def ^:private h3 (apply str (repeat 40 "c")))

(deftest parse-name-only-log-empty
  (is (= {} (churn/parse-name-only-log nil)))
  (is (= {} (churn/parse-name-only-log "")))
  (is (= {} (churn/parse-name-only-log "\n\n  \n"))))

(deftest parse-name-only-log-counts-distinct-commits
  (testing "each path counts the commits that list it"
    (let [out (str h1 "\nsrc/a.clj\nsrc/b.clj\n\n"
                   h2 "\nsrc/a.clj\n\n"
                   h3 "\ntest/c_test.clj\n")]
      (is (= {"src/a.clj" 2 "src/b.clj" 1 "test/c_test.clj" 1}
             (churn/parse-name-only-log out))))))

(deftest parse-name-only-log-merge-commits-and-blanks
  (testing "a merge header with no paths contributes nothing and does not
            steal the next commit's paths"
    (let [out (str h1 "\n"                ;; merge commit: header only
                   "\n"
                   h2 "\nsrc/a.clj\n"     ;; no blank separator before h3
                   h3 "\n\n\nsrc/a.clj\n\n\n")]
      (is (= {"src/a.clj" 2} (churn/parse-name-only-log out)))))
  (testing "trailing merge header at end of output is harmless"
    (is (= {"src/a.clj" 1}
           (churn/parse-name-only-log (str h1 "\nsrc/a.clj\n\n" h2))))))

(deftest parse-name-only-log-dedupes-within-a-commit
  (testing "a path repeated under one commit, or a repeated header, counts once"
    (is (= {"src/a.clj" 1}
           (churn/parse-name-only-log (str h1 "\nsrc/a.clj\nsrc/a.clj\n\n" h1 "\nsrc/a.clj\n"))))))

(deftest parse-name-only-log-ignores-orphan-paths-and-crlf
  (testing "path lines before any header are dropped; CRLF is tolerated"
    (is (= {"src/a.clj" 1}
           (churn/parse-name-only-log (str "stray.clj\r\n" h1 "\r\nsrc/a.clj\r\n"))))))

(deftest parse-name-only-log-sha256-headers
  (let [h (apply str (repeat 64 "d"))]
    (is (= {"x.clj" 1} (churn/parse-name-only-log (str h "\nx.clj\n"))))))

(deftest churn-for-files-joins-absolute-to-relative
  (testing "absolute indexed files join to repo-relative counts; misses read 0"
    (let [root "/tmp/churn-join-root"]
      (is (= {(str root "/src/a.clj")    3
              (str root "/src/b.clj")    0
              "/elsewhere/c.clj"         0}
             (churn/churn-for-files [(str root "/src/a.clj")
                                     (str root "/src/b.clj")
                                     "/elsewhere/c.clj"]
                                    {"src/a.clj" 3 "src/z.clj" 9}
                                    root)))))
  (testing "a non-canonical root (trailing ..) still joins"
    (is (= {"/tmp/src/a.clj" 2}
           (churn/churn-for-files ["/tmp/src/a.clj"] {"src/a.clj" 2} "/tmp/x/..")))))

(deftest collect-file-stats-non-git-root-is-zero-churn
  (testing "git failure (root is not a repo) → 0 churn, never throws"
    (let [collect @#'churn/collect-file-stats
          tmp     (str (System/getProperty "java.io.tmpdir") "/churn-nogit-"
                       (System/nanoTime))
          f       (str tmp "/a.clj")]
      (.mkdirs (java.io.File. tmp))
      (spit f "(ns a)\n(def x 1)\n")
      (try
        (is (= {f {:churn 0 :loc 2}}
               (collect [{:qn "a/x" :file f}] 90 tmp)))
        (finally
          (.delete (java.io.File. f))
          (.delete (java.io.File. tmp)))))))

;; =============================================================================
;; Property layer (hive-test trifecta) — generative invariants
;; =============================================================================

(def gen-non-neg-int
  (gen/such-that (complement neg?) gen/small-integer 100))

(defspec score-fn-non-negative 200
  (prop/for-all [c gen-non-neg-int
                 l gen-non-neg-int]
    (>= (churn/score-fn c l) 0)))

(defspec score-fn-multiplicative 200
  (prop/for-all [c gen-non-neg-int
                 l gen-non-neg-int]
    (= (churn/score-fn c l) (* c l))))

(defspec score-fn-zero-collapses 200
  (prop/for-all [x gen-non-neg-int]
    (and (zero? (churn/score-fn 0 x))
         (zero? (churn/score-fn x 0)))))

(defspec clamp-confidence-in-range 200
  (prop/for-all [s   gen/small-integer
                 max (gen/such-that pos? gen/small-integer 100)]
    (let [c (churn/clamp-confidence s max)]
      (and (>= c 0.0) (<= c 1.0)))))

(props/defprop-total clamp-confidence-total
  (fn [[s m]] (churn/clamp-confidence s m))
  (gen/tuple gen/small-integer gen/small-integer)
  {:num-tests 200})

(defspec rows->candidates-drops-zero-score-prop 100
  (prop/for-all [files (gen/vector gen/string-alphanumeric 1 6)]
    (let [stats (into {} (map (fn [f] [f {:churn 0 :loc 100}]) files))]
      (= [] (churn/rows->candidates stats)))))

(defspec rows->candidates-sorted-desc-prop 100
  (prop/for-all [pairs (gen/vector
                        (gen/tuple
                         gen/string-alphanumeric
                         (gen/such-that pos? gen/small-integer 100)
                         (gen/such-that pos? gen/small-integer 100))
                        2 8)]
    (let [stats (into {} (map (fn [[f c l]] [f {:churn c :loc l}])) pairs)
          confs (mapv :confidence (churn/rows->candidates stats))]
      (or (< (count confs) 2)
          (apply >= confs)))))

;; =============================================================================
;; Mutation layer (hive-test trifecta)
;; =============================================================================

(mut/deftest-mutation-witness score-fn-mutation-caught
  hive-carto.cartography.detectors.churn/score-fn
  ;; Mutant: addition instead of multiplication — wrong magnitude entirely.
  (fn [c l]
    (let [c' (if (and (number? c) (>= c 0)) (long c) 0)
          l' (if (and (number? l) (>= l 0)) (long l) 0)]
      (+ c' l')))
  (fn []
    (is (= 50 (churn/score-fn 5 10))
        "5 commits × 10 LOC = 50; mutant returns 15")
    (is (= 5000 (churn/score-fn 50 100))
        "50 × 100 = 5000; mutant returns 150")))

(mut/deftest-mutations clamp-confidence-mutations-caught
  hive-carto.cartography.detectors.churn/clamp-confidence
  [["no-upper-clamp"
    (fn [s m]
      (let [m' (if (and (number? m) (pos? m)) (double m) 1.0)
            s' (if (number? s) (double s) 0.0)]
        (max 0.0 (/ s' m'))))]
   ["constant-half"
    (fn [_ _] 0.5)]]
  (fn []
    (is (= 1.0 (churn/clamp-confidence 99999 5000.0))
        "way-over-max clamps to 1.0 — no-upper-clamp mutant returns ~20")
    (is (= 0.0 (churn/clamp-confidence 0 5000.0))
        "score 0 → confidence 0; constant-half mutant returns 0.5")))
