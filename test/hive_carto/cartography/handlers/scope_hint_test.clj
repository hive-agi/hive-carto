(ns hive-carto.cartography.handlers.scope-hint-test
  "Contract of the shared scope-provenance diagnostics: a zero answered from a
   cwd-guessed scope must say so, and a hint never rides along with results
   (an earlier bug report / 20260723194328-0090c6a3)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.scope-hint :as sh]))

(deftest zero-hit-hint-flags-a-guessed-scope
  (testing "a cwd-derived scope is named as INFERRED on a zero-hit result"
    (let [h (sh/zero-hit-hint {:hit-count 0 :scope "hive-mcp"
                               :scope-source :derived-from-cwd
                               :name-pattern "splice-form-at" :match-mode :glob})]
      (is (string? h))
      (is (str/includes? h "INFERRED"))
      (is (str/includes? h "hive-mcp"))))
  (testing "an explicitly named scope draws no scope hint"
    (is (nil? (sh/zero-hit-hint {:hit-count 0 :scope "hive-shape"
                                 :scope-source :explicit
                                 :name-pattern "nope" :match-mode :glob})))))

(deftest zero-hit-hint-flags-literal-metachars
  (testing "glob metachars matched literally are called out"
    (let [h (sh/zero-hit-hint {:hit-count 0 :scope "hive-shape" :scope-source :explicit
                               :name-pattern "*splice*" :match-mode :literal})]
      (is (string? h))
      (is (str/includes? h "LITERALLY"))
      (is (str/includes? h "glob"))))
  (testing "explicit glob/regex, a slash-wrapped regex, and metachar-free names
            draw no pattern hint"
    (doseq [[np mode] [["*splice*" :glob] ["*splice*" :regex]
                       ["/splice.*/" nil] ["splice-form-at" :literal]]]
      (is (nil? (sh/zero-hit-hint {:hit-count 0 :scope "s" :scope-source :explicit
                                   :name-pattern np :match-mode mode}))
          (str (pr-str np) " " mode)))))

(deftest zero-hit-hint-never-rides-along-with-results
  (testing "a non-zero hit count silences every hint"
    (is (nil? (sh/zero-hit-hint {:hit-count 1 :scope "hive-mcp"
                                 :scope-source :derived-from-cwd
                                 :name-pattern "*splice*" :match-mode :literal})))))

(deftest zero-hit-hint-needs-no-name-pattern
  (testing "a handler with no pattern surface still gets the scope clause"
    (is (str/includes? (sh/zero-hit-hint {:hit-count 0 :scope "hive-mcp"
                                          :scope-source :derived-from-cwd})
                       "INFERRED"))
    (is (nil? (sh/zero-hit-hint {:hit-count 0 :scope "hive-mcp"
                                 :scope-source :explicit})))))

(deftest scope-report-always-attributes-the-scope
  (testing ":scope-source is reported whether or not a hint fires"
    (is (= {:scope-source :explicit}
           (sh/scope-report {:hit-count 3 :scope "hive-carto" :scope-source :explicit})))
    (let [r (sh/scope-report {:hit-count 0 :scope "hive-mcp"
                              :scope-source :derived-from-cwd})]
      (is (= :derived-from-cwd (:scope-source r)))
      (is (str/includes? (:hint r) "INFERRED"))))
  (testing "a hit-bearing result carries no :hint key at all"
    (is (not (contains? (sh/scope-report {:hit-count 1 :scope "hive-mcp"
                                          :scope-source :derived-from-cwd})
                        :hint)))))

(deftest tag-search-hint-names-the-mode-a-pattern-was-read-in
  (testing "a bare name-pattern is EXACT, and the zero says so with the escape hatch"
    (let [h (sh/tag-search-hint {:hit-count 0 :name-pattern "rerank" :name-mode :exact})]
      (is (str/includes? h "EXACTLY"))
      (is (str/includes? h "/regex/"))))

  (testing "a bare ns-pattern is a PREFIX, and the zero offers the glob form"
    (let [h (sh/tag-search-hint {:hit-count 0 :ns-pattern "memory" :ns-mode :prefix})]
      (is (str/includes? h "PREFIX"))
      (is (str/includes? h "*memory*"))))

  (testing "modes the caller chose deliberately draw no hint"
    (doseq [m [:regex :glob :all]]
      (is (nil? (sh/tag-search-hint {:hit-count 0 :name-pattern "/x/" :name-mode m}))
          (str m))))

  (testing "a hit-bearing result is never annotated"
    (is (nil? (sh/tag-search-hint {:hit-count 1 :name-pattern "rerank" :name-mode :exact
                                   :ns-pattern "memory" :ns-mode :prefix}))))

  (testing "both clauses fire together when both patterns were whole-token"
    (let [h (sh/tag-search-hint {:hit-count 0 :name-pattern "rerank" :name-mode :exact
                                 :ns-pattern "memory" :ns-mode :prefix})]
      (is (str/includes? h "EXACTLY"))
      (is (str/includes? h "PREFIX")))))

(deftest a-regex-read-as-a-glob-is-called-out
  (testing "a slashless regex holding * was a GLOB; the zero names /.../"
    (doseq [np ["handle-.*" "^run*" "*(walk|run)*"]]
      (let [h (sh/tag-search-hint {:hit-count 0 :name-pattern np :name-mode :glob})]
        (is (str/includes? (str h) "GLOB") np)
        (is (str/includes? (str h) (str "/" np "/")) np))))
  (testing "an ns glob with regex syntax is called out; dots alone are a namespace"
    (is (str/includes? (str (sh/tag-search-hint {:hit-count 0 :ns-pattern "^hive-carto.*"
                                                 :ns-mode :glob}))
                       "GLOB"))
    (is (nil? (sh/tag-search-hint {:hit-count 0 :ns-pattern "hive-carto.*" :ns-mode :glob}))))
  (testing "a plain glob, or any hit, draws nothing"
    (is (nil? (sh/tag-search-hint {:hit-count 0 :name-pattern "*valid?" :name-mode :glob})))
    (is (nil? (sh/tag-search-hint {:hit-count 2 :name-pattern "handle-.*" :name-mode :glob})))))

;; =============================================================================
;; blind vs absent — kanban [CARTO-SEARCH-BLIND-VS-ABSENT] 20260728020157-5a9bc4ac
;;
;; A 0 from a scope carto never indexed is not evidence of absence. Advising
;; on pattern modes there is worse than saying nothing: it sends the caller to
;; retry with /regex/, collect another 0, and conclude the code is not there.
;; =============================================================================

(deftest blind-scope-names-the-remedy
  (let [h (sh/blind-scope-hint {:hit-count 0 :scope "unscanned-proj" :indexed? false})]
    (is (string? h))
    (is (re-find #"cannot SEE" h))
    (is (re-find #"carto scan :scope unscanned-proj" h)
        "the hint must carry the command that fixes it")))

(deftest an-indexed-scope-is-not-blind
  (is (nil? (sh/blind-scope-hint {:hit-count 0 :scope "s" :indexed? true}))))

(deftest a-hit-is-never-blind
  (is (nil? (sh/blind-scope-hint {:hit-count 3 :scope "s" :indexed? false}))))

(deftest unknown-index-state-says-nothing
  (testing "indexed? must be FALSE, not merely falsey — a caller that could not
            determine index state must not claim the scope is empty"
    (is (nil? (sh/blind-scope-hint {:hit-count 0 :scope "s"})))
    (is (nil? (sh/blind-scope-hint {:hit-count 0 :scope "s" :indexed? nil})))))

(deftest scope-report-prefers-blind-over-pattern-advice
  (let [r (sh/scope-report {:hit-count 0 :scope "s" :indexed? false
                            :scope-source :derived-from-cwd})]
    (is (= {:indexed? false} (:index r)) "index health is reported as data too")
    (is (re-find #"cannot SEE" (:hint r)))
    (is (not (re-find #"INFERRED" (:hint r)))
        "the cwd-guess clause is suppressed — a blind scope is the bigger fact")))

(deftest scope-report-omits-index-when-not-probed
  (let [r (sh/scope-report {:hit-count 0 :scope "s" :scope-source :explicit})]
    (is (not (contains? r :index)))))

;; =============================================================================
;; degraded index — a 0 from a source-only scan explains itself
;;
;; =============================================================================

(deftest source-only-scan-explains-its-own-zero
  (testing "a 0 from a degraded scan names source-only, the missing edges and
            the sidecar that has to be up for the rescan to fix it"
    (let [h (sh/blind-scope-hint {:hit-count 0 :scope "hive-carto"
                                  :index-probe :edges :degraded? true})]
      (is (string? h))
      (is (re-find #"SOURCE-ONLY" h))
      (is (re-find #"NO call-graph edges" h))
      (is (re-find #"analysis sidecar" h))
      (is (re-find #"carto scan :scope hive-carto" h)
          "the hint must carry the command that fixes it"))))

(deftest degraded-outranks-the-plain-rescan-advice
  (testing "degradation wins over the generic 'run carto scan' clause — that
            scan would reproduce the same 0 with the sidecar still down"
    (let [h (sh/blind-scope-hint {:hit-count 0 :scope "s" :index-probe :edges
                                  :indexed? false :degraded? true})]
      (is (re-find #"SOURCE-ONLY" h))
      (is (not (re-find #"cannot SEE" h))))))

(deftest a-healthy-index-draws-no-degradation-hint
  (testing "degraded? must be TRUE, not merely truthy — a caller that could not
            determine index health must not claim the scan was degraded"
    (is (nil? (sh/blind-scope-hint {:hit-count 0 :scope "s" :degraded? false})))
    (is (nil? (sh/blind-scope-hint {:hit-count 0 :scope "s" :degraded? nil}))))
  (testing "a hit-bearing result is never annotated"
    (is (nil? (sh/blind-scope-hint {:hit-count 3 :scope "s" :degraded? true})))))

(deftest scope-report-carries-index-health-as-data
  (testing ":degraded? / :edges-absent? ride in the :index map beside :indexed?"
    (let [r (sh/scope-report {:hit-count 0 :scope "s" :scope-source :explicit
                              :indexed? true :index-probe :edges
                              :degraded? true :edges-absent? true})]
      (is (= {:indexed? true :probe :edges :degraded? true :edges-absent? true}
             (:index r)))
      (is (re-find #"SOURCE-ONLY" (:hint r))
          "and the degraded clause is what the caller is told")))
  (testing "health the caller never determined is not fabricated"
    (let [r (sh/scope-report {:hit-count 0 :scope "s" :scope-source :explicit
                              :indexed? true})]
      (is (= {:indexed? true} (:index r))))))
