;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.cache-hostile-prompt-test
  "Coverage for the :cache-hostile-prompt detector.

   Layers:
     1. registry roundtrip.
     2. the measure itself: static text after the LAST placeholder.
     3. precision guards: a non-prompt format string, and a template whose
        variable part is already last, stay clean.
     4. the real regression: the hive-ingestor man-page template as it was
        (flagged) and as it is now (clean).
     5. run-fn over an injected `PromptSource` stub, and malli validity."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.cache-hostile-prompt :as chp]
            [hive-carto.cartography.detectors.core :as detectors]))

;; =============================================================================
;; Registry
;; =============================================================================

(deftest registers-itself
  (let [entry (detectors/get-detector :cache-hostile-prompt)]
    (is (some? entry))
    (is (= "cache-hostile-prompt" (:name entry)))
    (is (var? (:run-fn entry)))
    (is (fn? @(:run-fn entry)))))

;; =============================================================================
;; The measure
;; =============================================================================

(deftest the-tail-is-what-follows-the-last-placeholder
  (is (= " rules" (chp/tail-after-last-placeholder "head %s rules")))
  (is (= "" (chp/tail-after-last-placeholder "head %s")))
  (is (= "" (chp/tail-after-last-placeholder "no placeholder at all")))
  (testing "the LAST one, not the first: an early placeholder with a later one
            at the end is a shape that caches fine"
    (is (= "" (chp/tail-after-last-placeholder "Group %d of %d\n\n%s")))))

(deftest confidence-scales-with-the-unshareable-tail
  (is (< (chp/confidence-of 200) (chp/confidence-of 900)))
  (is (<= (chp/confidence-of 5000) 1.0))
  (is (>= (chp/confidence-of 200) 0.5)))

(deftest placeholders-are-counted-not-guessed
  (is (= 3 (chp/placeholder-count "%d %d %s")))
  (is (= 0 (chp/placeholder-count "100%% done"))))

;; =============================================================================
;; Precision guards
;; =============================================================================

(def ^:private long-tail
  (apply str (repeat 40 "static rules text ")))

(deftest a-non-prompt-format-string-is-not-flagged
  (testing "a log line or a SQL fragment has a tail too; only model-facing
            text is the detector's business"
    (is (nil? (chp/classify {:qn "a/b"} "log-line-format"
                            (str "worker %s failed after " long-tail) {})))))

(deftest a-template-whose-variable-part-is-last-is-clean
  (is (nil? (chp/classify {:qn "a/b"} "synthesis-prompt"
                          (str "You are a synthesis agent.\n\n" long-tail
                               "\n\n## Input\n\n%s")
                          {}))))

(deftest a-prompt-is-recognized-by-content-even-with-a-dull-name
  (let [finding (chp/classify {:qn "a/b" :file "f.clj" :line 1} "blob"
                              (str "You are a synthesis agent.\n\n%s\n\n" long-tail)
                              {})]
    (is (some? finding))
    (is (pos? (:tail-chars finding)))))

;; =============================================================================
;; The regression this detector was written from
;; =============================================================================

(def ^:private ingestor-template-before
  "The hive-ingestor man-page template as it stood on 2026-09-15: chunks in the
   middle, rules behind them."
  (str "You are extracting structured knowledge from a **man page**.\n\n"
       "## Input Chunks (Group %d, %d chunks)\n\n%s\n\n"
       "## Output Format\nReturn a JSON object with an \"entries\" array.\n\n"
       "## Rules\n"
       "- Every command-line flag gets its own L1 snippet\n"
       "- Every usage example gets its own L1 snippet\n"
       "- Snippet format: exact command with <ANGLE_BRACKET> variables\n"
       "- One L2 note per major section\n"
       "- Security warnings become an L3 convention\n"
       "- Tags MUST include the tool name on every entry\n"
       "- Extract ALL flags, completeness over brevity\n"
       "- Return ONLY the JSON object, no markdown fences"))

(def ^:private ingestor-template-after
  "The same text with the input section moved to the end."
  (str "You are extracting structured knowledge from a **man page**.\n\n"
       "## Output Format\nReturn a JSON object with an \"entries\" array.\n\n"
       "## Rules\n"
       "- Every command-line flag gets its own L1 snippet\n"
       "- Every usage example gets its own L1 snippet\n"
       "- Snippet format: exact command with <ANGLE_BRACKET> variables\n"
       "- One L2 note per major section\n"
       "- Security warnings become an L3 convention\n"
       "- Tags MUST include the tool name on every entry\n"
       "- Extract ALL flags, completeness over brevity\n"
       "- Return ONLY the JSON object, no markdown fences\n\n"
       "## Input Chunks (Group %d, %d chunks)\n\n%s"))

(deftest the-shape-that-cost-the-tokens-is-flagged
  (let [finding (chp/classify {:qn "hive-ingestor.synthesis.prompts/man-page-template"
                               :file "prompts.clj" :line 14}
                              "man-page-template" ingestor-template-before {})]
    (is (some? finding))
    (is (>= (:tail-chars finding) 200))
    (is (= 3 (:placeholders finding)))))

(deftest the-fixed-shape-is-clean
  (is (nil? (chp/classify {:qn "hive-ingestor.synthesis.prompts/man-page-instructions"
                           :file "prompts.clj" :line 14}
                          "man-page-instructions" ingestor-template-after {}))))

;; =============================================================================
;; run-fn over a stub source
;; =============================================================================

(defrecord StubSource [rows defs-by-file]
  chp/PromptSource
  (enumerate-forms [_ _scope] rows)
  (string-defs-for-file [_ file] (get defs-by-file file {})))

(defn- defs-map
  "`{name -> {:text s :meta m}}`, the shape a source hands back."
  [m]
  (into {} (map (fn [[k v]]
                  [k (if (map? v) v {:text v :meta nil})]))
        m))

(deftest run-fn-reports-only-the-hostile-template
  (let [rows [{:qn "app.prompts/bad"  :file "a.clj" :line 10 :type "def"}
              {:qn "app.prompts/good" :file "a.clj" :line 40 :type "def"}
              {:qn "app.core/handler" :file "b.clj" :line 3  :type "defn"}]
        defs {"a.clj" (defs-map {"bad"  ingestor-template-before
                                 "good" ingestor-template-after})}
        out  (chp/run-fn {:scope "probe"} (->StubSource rows defs))]
    (is (= ["app.prompts/bad"] (mapv :qn out)))
    (is (chp/valid-output? out))))

(deftest a-run-parameter-waiver-silences-a-finding
  (testing "a placeholder fixed for a whole run leaves the text byte-identical
            across the calls that matter, and the def says so in metadata"
    (let [rows [{:qn "app.prompts/bad" :file "a.clj" :line 10 :type "def"}]
          waived {"a.clj" {"bad" {:text ingestor-template-before
                                  :meta {chp/waiver-key true}}}}
          plain  {"a.clj" (defs-map {"bad" ingestor-template-before})}]
      (is (= [] (chp/run-fn {:scope "probe"} (->StubSource rows waived))))
      (is (seq (chp/run-fn {:scope "probe"} (->StubSource rows plain)))))))

(deftest run-fn-needs-a-scope-and-says-nothing-without-one
  (is (= [] (chp/run-fn {} (->StubSource [] {}))))
  (is (= [] (chp/run-fn {:scope "  "} (->StubSource [] {})))))

(deftest a-higher-threshold-silences-a-smaller-tail
  (let [rows [{:qn "app.prompts/bad" :file "a.clj" :line 10 :type "def"}]
        defs {"a.clj" (defs-map {"bad" ingestor-template-before})}
        src  (->StubSource rows defs)]
    (is (seq (chp/run-fn {:scope "probe"} src)))
    (is (= [] (chp/run-fn {:scope "probe" :min-tail-chars 100000} src)))))
