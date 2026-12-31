(ns hive-carto.candidate.partition-carto-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [hive-carto.artisan.carto.read.cut-edges :as cut-edges]
   [hive-carto.artisan.carto.recipes.split-ns :as split-ns]
   [hive-carto.candidate.partition-carto :as carto]
   [hive-dsl.result :as r]
   [hive-schemas.test :as schemas-test]))

(schemas-test/deftrifecta-from-schema carto-partition-rejection-value
  clojure.core/identity
  {:in carto/CartoRejection
   :out carto/CartoRejection
   :rel =
   :mutation true
   :num-tests 40})

(def graph
  {:nodes #{"a" "b" "c" "d" "e" "f" "g" "h"}
   :edges #{["a" "b"] ["b" "c"] ["c" "a"] ["c" "d"]
            ["d" "e"] ["e" "f"] ["f" "d"] ["f" "g"]
            ["g" "h"]}})

(def baseline
  (zipmap (:nodes graph) (:nodes graph)))

(def options
  {:projection {:source-ns "demo.monolith"
                :source-file "src/demo/monolith.clj"}
   :min-alternatives 3
   :max-candidates 12})

(defrecord FakeSeamOracle [calls failure?]
  carto/IPartitionSeamOracle
  (analyze-seam [_ request]
    (swap! calls conj request)
    (if (and failure? (some #{"a"} (:qns request)))
      (r/err :test/seam-refused)
      (r/ok
       {:internal []
        :outbound []
        :inbound []
        :requires-needed #{}
        :callers-to-update #{}
        :min-cut {:flow-value 0.0
                  :cut-edges []
                  :algo :existing-min-cut}}))))

(defrecord FakeSplitPreviewer [calls failure?]
  carto/ISplitRecipePreviewer
  (preview-split [_ request]
    (swap! calls conj request)
    (if failure?
      (r/err :test/split-refused)
      (r/ok
       {:dry-run true
        :patch {:ops []}
        :facade-spit
        {:file (:source-file request)
         :content "(ns demo.monolith)"}
        :partition (:partition request)}))))

(defn- fake-ports
  ([]
   (fake-ports false false))
  ([seam-failure? split-failure?]
   {:seam-oracle (->FakeSeamOracle (atom []) seam-failure?)
    :split-previewer
    (->FakeSplitPreviewer (atom []) split-failure?)}))

(deftest existing-carto-oracles-enrich-before-scoring
  (let [ports (fake-ports)
        first-run
        (carto/generate-from-carto
         ports graph baseline options {:scope "hive-carto"})
        second-run
        (carto/generate-from-carto
         ports graph baseline options {:scope "hive-carto"})
        candidates (get-in first-run [:ok :partition/candidates])
        alternatives (remove :partition/baseline? candidates)]
    (is (r/ok? first-run) (pr-str first-run))
    (is (= first-run second-run))
    (is (<= 4 (count candidates)))
    (is (empty?
         (:partition/seam-evidence (first candidates))))
    (is (every? #(seq (:partition/seam-evidence %)) alternatives))
    (is (every? #(true?
                  (get-in %
                          [:partition/split-preview
                           :split-preview/result :dry-run]))
                alternatives))
    (is (every? #(= :carto/split-namespace
                    (get-in %
                            [:partition/projection
                             :projection/recipe]))
                alternatives))
    (is (every? string?
                (map #(get-in %
                              [:partition/split-preview
                               :split-preview/hash])
                     alternatives)))
    (is (seq @(-> ports :seam-oracle :calls)))
    (is (seq @(-> ports :split-previewer :calls)))))

(deftest adapter-refusals-cannot-escape-to-objective-scoring
  (testing "seam refusal removes every affected candidate"
    (let [result
          (carto/generate-from-carto
           (fake-ports true false)
           graph baseline options {:scope "hive-carto"})]
      (is (= :partition-carto/insufficient-projectable-candidates
             (:error result)))
      (is (every? #(= :seam (:rejection/stage %))
                  (get-in result
                          [:report :partition/carto-rejected])))))

  (testing "split refusal remains typed"
    (let [result
          (carto/generate-from-carto
           (fake-ports false true)
           graph baseline options {:scope "hive-carto"})]
      (is (= :partition-carto/insufficient-projectable-candidates
             (:error result)))
      (is (every? #(= :split-preview (:rejection/stage %))
                  (get-in result
                          [:report :partition/carto-rejected]))))))

(deftest concrete-ports-delegate-to-shipped-carto-surfaces
  (let [seam-calls (atom [])
        split-calls (atom [])
        ports (carto/carto-ports)]
    (with-redefs
     [cut-edges/compute-cut-edges
      (fn [request]
        (swap! seam-calls conj request)
        (r/ok {:internal [] :outbound [] :inbound []}))
      split-ns/split-namespace
      (fn [request]
        (swap! split-calls conj request)
        {:dry-run true :patch {:ops []}
         :partition (:partition request)})]
      (is (r/ok?
           (carto/analyze-seam
            (:seam-oracle ports)
            {:qns ["demo/a"] :scope "hive-carto"})))
      (is (r/ok?
           (carto/preview-split
            (:split-previewer ports)
            {:source-ns "demo"
             :source-file "src/demo.clj"
             :partition []})))
      (is (= [{:qns ["demo/a"] :scope "hive-carto"}]
             @seam-calls))
      (is (true? (:preview? (first @split-calls)))))))
