(ns hive-carto.cartography.scan.polyglot.promote-analysis-test
  "The engine's complexity measurements reach the form, or are absent.

  The engine computes these during indexing and carto asked for none of them
  until now. They ride the existing per-label node query, so the whole feature
  is a projection and a decode; these tests pin the decode."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.scan.polyglot.schema :as schema]))

(def spec cbm/row-spec)

(defn- row
  "A Function row, with `extra` merged over the required columns."
  [extra]
  (merge {"label" "Function" "name" "opts_u64"
          "qn" "c.src.quic_config.opts_u64" "file" "src/quic_config.rs"
          "line" "10" "end_line" "20" "exported" "true" "test" "false"
          "doc" ""}
         extra))

(defn- form-of [extra] (promote/row->form spec "/repo" (row extra)))

(deftest measurements-reach-the-form
  (let [a (:analysis (form-of {"complexity" "3" "cognitive" "5"
                               "transitive_loop_depth" "4"
                               "param_count" "2" "max_access_depth" "1"}))]
    (testing "each measured column decodes to a number"
      (is (= 3 (:complexity a)))
      (is (= 5 (:cognitive a)))
      (is (= 4 (:transitive-loop-depth a)))
      (is (= 2 (:param-count a)))
      (is (= 1 (:max-access-depth a))))))

(deftest a-zero-measurement-is-a-result-not-an-absence
  (testing "0 loops is something the engine measured, not something it skipped"
    (let [a (:analysis (form-of {"loop_count" "0" "loop_depth" "0"
                                 "linear_scan_in_loop" "0"}))]
      (is (contains? a :loop-count))
      (is (= 0 (:loop-count a)))
      (is (= 0 (:loop-depth a)))
      (is (= 0 (:linear-scan-in-loop a))))))

(deftest flags-decode-as-booleans
  (testing "true and false are both answers"
    (let [a (:analysis (form-of {"recursive" "true"
                                 "recursion_in_loop" "false"
                                 "unguarded_recursion" "false"}))]
      (is (true? (:recursive a)))
      (is (false? (:recursion-in-loop a)))
      (is (false? (:unguarded-recursion a)))))
  (testing "a false flag is still PRESENT, the same way a zero is"
    (is (contains? (:analysis (form-of {"recursive" "false"})) :recursive))))

(deftest a-provider-that-measures-nothing-carries-no-analysis
  (testing "absent rather than an empty map"
    (is (nil? (:analysis (form-of {}))))
    (is (not (contains? (form-of {}) :analysis)))))

(deftest blank-columns-do-not-become-keys
  (testing "the engine answers an absent property with an empty string"
    (let [a (:analysis (form-of {"complexity" "3" "cognitive" ""
                                 "loop_count" "   "}))]
      (is (= {:complexity 3} a))
      (is (not (contains? a :cognitive)))
      (is (not (contains? a :loop-count))))))

(deftest a-spec-without-the-analysis-keys-is-unaffected
  (testing "a provider spec written before these existed omits them entirely"
    (let [older (dissoc spec :analysis :analysis-flags)
          f (promote/row->form older "/repo" (row {"complexity" "3"}))]
      (is (some? f))
      (is (not (contains? f :analysis))))))

(deftest the-form-still-validates
  (testing "analysis does not put the form outside its schema"
    (is (schema/valid-form? (form-of {"complexity" "3" "recursive" "true"})))
    (is (schema/valid-form? (form-of {})))))

(deftest the-projection-asks-for-every-named-column
  (testing "row-spec and node-projection cannot drift apart"
    (doseq [col (concat (vals (:analysis spec)) (vals (:analysis-flags spec)))]
      (is (re-find (re-pattern (str "AS " col "\\b")) cbm/node-projection)
          (str col " is named in row-spec but not projected")))))

(deftest cyclomatic-is-not-a-property-the-engine-has
  (testing "the engine stores the cyclomatic number as `complexity`; asking for
            `cyclomatic` returns an empty column on every row, silently"
    (is (not (re-find #"AS cyclomatic\b" cbm/node-projection)))
    (is (re-find #"n\.complexity AS complexity" cbm/node-projection))))

;; ── the rendering gate ───────────────────────────────────────────────────────

(deftest an-ordinary-form-says-nothing-about-complexity
  (testing "the common case is unchanged, so 15k entries do not all grow a line"
    (is (nil? (promote/analysis-line {:complexity 3 :cognitive 5
                                      :loop-count 0 :loop-depth 0
                                      :linear-scan-in-loop 0
                                      :transitive-loop-depth 0
                                      :recursive false})))
    (is (nil? (promote/analysis-line {})))
    (is (nil? (promote/analysis-line nil)))))

(deftest a-measurement-over-its-floor-is-said
  (testing "each notable signal renders with its value"
    (is (= "hot-path: transitive-loop-depth 4"
           (promote/analysis-line {:transitive-loop-depth 4 :complexity 3})))
    (is (= "hot-path: linear-scan-in-loop 2"
           (promote/analysis-line {:linear-scan-in-loop 2})))
    (is (= "hot-path: complexity 20"
           (promote/analysis-line {:complexity 20}))
        "the floor itself is notable, not just above it")))

(deftest hazard-flags-are-said-but-plain-recursion-is-not
  (testing "recursion alone is ordinary; recursion in a loop is a hazard"
    (is (nil? (promote/analysis-line {:recursive true})))
    (is (= "hot-path: recursion-in-loop"
           (promote/analysis-line {:recursive true :recursion-in-loop true})))
    (is (= "hot-path: unguarded-recursion"
           (promote/analysis-line {:unguarded-recursion true})))))

(deftest several-signals-render-together-and-stably
  (testing "order is deterministic, so the content does not churn between scans"
    (let [a {:complexity 30 :transitive-loop-depth 4
             :linear-scan-in-loop 1 :recursion-in-loop true}]
      (is (= (promote/analysis-line a) (promote/analysis-line a)))
      (is (= "hot-path: complexity 30, linear-scan-in-loop 1, transitive-loop-depth 4, recursion-in-loop"
             (promote/analysis-line a))))))

(deftest the-line-reaches-the-embedded-content
  (testing "what is rendered is what a semantic query can match"
    (let [f (form-of {"complexity" "30" "transitive_loop_depth" "4"})]
      (is (re-find #"hot-path: complexity 30, transitive-loop-depth 4"
                   (promote/form->content f))))
    (testing "and an ordinary form's content is untouched"
      (let [f (form-of {"complexity" "3"})]
        (is (not (re-find #"hot-path" (promote/form->content f))))))))
