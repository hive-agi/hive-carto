;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.hotspot-test
  "The :hotspot join and the dispatcher's rank order."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.hotspot :as hotspot]
            [hive-carto.cartography.handlers.detectors :as handler]
            [clojure.data.json :as json]
            [hive-carto.cartography.tools :as tools]
            [hive-cache.config :as cache-config]))

(def ^:private cx-rows
  [{:qn "a/hot" :file "/r/src/a.clj" :line 1 :confidence 0.95 :score 6.0
    :worst :nesting-depth :dimensions [:nesting-depth]}
   {:qn "b/cold" :file "/r/src/b.clj" :line 1 :confidence 0.95 :score 9.0
    :worst :cyclomatic :dimensions [:cyclomatic]}
   {:qn "a-test/t" :file "/r/test/a_test.clj" :line 1 :confidence 0.95 :score 4.0
    :worst :body-loc :dimensions [:body-loc]}
   {:qn "c/legacy" :file "/r/src/c.clj" :line 1 :confidence 0.6 :overshoot 150
    :worst :arity :dimensions [:arity]}])

(def ^:private churn-rows
  [{:qn "a/__file__" :file "/r/src/a.clj" :churn 10}
   {:qn "a-test/__file__" :file "/r/test/a_test.clj" :churn 4}
   {:qn "c/__file__" :file "/r/src/c.clj" :churn 1}])

(deftest registers-itself
  (let [entry (detectors/get-detector :hotspot)]
    (is (= "hotspot" (:name entry)))
    (is (var? (:run-fn entry)))
    (is (fn? @(:run-fn entry)))
    (is (= :score (:rank-by entry)))
    (is (= :score (:rank-by (detectors/get-detector :complexity))))))

(deftest join-drops-cold-files-and-tests
  (let [rows (hotspot/join-hotspots cx-rows churn-rows {})
        by   (into {} (map (juxt :qn identity)) rows)]
    (testing "a file with no churn is not a hotspot"
      (is (not (contains? by "b/cold"))))
    (testing "test files are skipped by default"
      (is (not (contains? by "a-test/t"))))
    (testing "score = ratio x commits"
      (is (= 60.0 (:score (by "a/hot")))))
    (testing "ratio falls back to :overshoot when :score is absent"
      (is (= 1.5 (:ratio (by "c/legacy")))))
    (testing "confidence scales by churn saturation"
      (is (= 0.95 (:confidence (by "a/hot"))))
      (is (= 0.3 (:confidence (by "c/legacy")))))
    (testing "every row names a remediation for its worst dimension"
      (is (= :extract-stage (get-in (by "a/hot") [:proposal :refactor])))
      (is (= :parameter-object (get-in (by "c/legacy") [:proposal :refactor]))))))

(deftest join-keeps-tests-on-request
  (is (some #(= "a-test/t" (:qn %))
            (hotspot/join-hotspots cx-rows churn-rows {:include-tests true}))))

(deftest hotspot-proposals-carry-pasteable-formula-smells
  (let [base (first cx-rows)
        metrics {:cyclomatic 12 :nesting-depth 8 :arity 5 :body-loc 50 :rebinding 2}
        prefix "carto formula smell="]
    (doseq [[kind refactor] [[:nesting-depth :extract-stage] [:rebinding :split-rebound-symbol]]]
      (let [cx-row (assoc base :worst kind :dimensions [kind] :metrics metrics)
            [row] (hotspot/join-hotspots [cx-row] churn-rows {})
            {:keys [formula-smell command] :as proposal} (:proposal row)
            smell (assoc (select-keys cx-row [:qn :file :metrics :dimensions]) :kind kind)]
        (is (= refactor (:refactor proposal)))
        (is (= smell formula-smell))
        (is (= (str prefix (pr-str formula-smell)) command))))
    (let [[row] (hotspot/join-hotspots [(last cx-rows)] churn-rows {})]
      (is (= {:refactor :parameter-object
              :command "carto recipe recipe=parameter-object"
              :hint "Group the forwarded params into one map."}
             (:proposal row))))))

(deftest churn-saturation-bounds
  (is (= 0.0 (hotspot/churn-saturation 0 10)))
  (is (= 0.5 (hotspot/churn-saturation 1 10)))
  (is (= 1.0 (hotspot/churn-saturation 10 10)))
  (is (= 1.0 (hotspot/churn-saturation 50 10))))

(deftest run-fn-blank-scope
  (is (= [] (hotspot/run-fn {})))
  (is (= [] (hotspot/run-fn {:scope "  "}))))

(deftest rank-rows-breaks-confidence-ties-by-score
  (let [rows [{:qn "z" :confidence 1.0 :score 10}
              {:qn "y" :confidence 1.0 :score 900}
              {:qn "x" :confidence 1.0 :score 10}
              {:qn "v" :confidence 0.7 :score 999}
              {:qn "w" :confidence 0.2 :score 99999}]
        {:keys [total rows]} (handler/rank-rows rows 0.5 2 :confidence)]
    (is (= 4 total) "min-confidence filters before the cap")
    (is (= ["y" "x"] (mapv :qn rows))
        "confidence comes first; score and qn break ties")))

(deftest rank-rows-by-score-breaks-ties-by-confidence-and-qn
  (let [rows [{:qn "z" :confidence 0.8 :score 20}
              {:qn "a" :confidence 0.7 :score 20}
              {:qn "m" :confidence 0.9 :score 10}
              {:qn "b" :confidence 0.8 :score 20}
              {:qn "missing-score" :confidence 0.99}
              {:qn "filtered" :confidence 0.1 :score 99}]
        {:keys [total rows]} (handler/rank-rows rows 0.7 4 :score)]
    (is (= 5 total))
    (is (= ["b" "z" "a" "m"] (mapv :qn rows)))))

(deftest detect-rank-by-overrides-the-detector-default
  (let [detector :rank-by-test
        runs     (atom [])
        rows     [{:qn "confident" :confidence 0.9 :score 10}
                  {:qn "high-score" :confidence 0.8 :score 20}
                  {:qn "below-threshold" :confidence 0.1 :score 99}]
        entry    {:run-fn (fn [params] (swap! runs conj params) rows)}
        base     {"command" "carto_detect" "detector" (name detector)
                  "scope" (str "rank-by-test-" (System/nanoTime))
                  "limit" 1 "min_confidence" 0.5}
        run      (fn [extra]
                   (-> (tools/handle-codebase-map (merge base extra))
                       :text
                       (json/read-str :key-fn keyword)))
        qns      #(mapv :qn (:results %))]
    (try
      (with-redefs [cache-config/cache-enabled? (constantly true)
                    cache-config/detector-ttl-ms (constantly 60000)]
        (detectors/register! detector (assoc entry :rank-by :score))
        (is (= ["high-score"] (qns (run {}))))
        (let [overridden (run {"rank_by" "confidence"})]
          (is (= ["confident"] (qns overridden)))
          (is (= "hit" (get-in overridden [:cache :source]))))
        (is (= 1 (count @runs)))
        (is (not-any? #(contains? (first @runs) %) [:rank-by :rank_by]))
        (detectors/register! detector entry)
        (is (= ["confident"] (qns (run {}))))
        (is (= ["high-score"] (qns (run {"rank_by" "score"}))))
        (is (string? (:error (run {"rank_by" "unknown"})))))
      (finally (detectors/unregister! detector)))))

(deftest detect-rank-by-is-advertised
  (let [prop (get-in tools/tool-def [:inputSchema :properties :rank_by])]
    (is (= #{"confidence" "score" "cyclomatic" "nesting-depth" "arity" "body-loc" "rebinding"}
           (set (mapcat :enum (:oneOf prop)))))))
