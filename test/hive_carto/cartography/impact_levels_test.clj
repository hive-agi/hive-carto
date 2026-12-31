(ns hive-carto.cartography.impact-levels-test
  "`impact` must answer from the same edges `callers` answers from.

   The BFS is pure over an injected `callers-fn`, so these run with no store:
   the seam is the point, not a convenience."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.query :as query]))

(defn- graph-fn
  "callers-fn over a literal {qn -> [qn]} map. A qn absent from the map has no
   carto entry at all (nil); a qn present with [] is indexed and uncalled."
  [m]
  (fn [qn]
    (when-let [callers (get m qn)]
      (mapv (fn [c] {:qn c}) callers))))

(defn- qns [levels] (mapv #(mapv :qn %) levels))

(deftest a-miss-and-an-empty-are-different-answers
  (testing "a qn with no carto entry is nil -- the caller can say 'run scan'"
    (is (nil? (query/impact-levels "nope/x" 2 (graph-fn {})))))

  (testing "an indexed qn nothing depends on is one EMPTY level, not a miss"
    (is (= [[]] (qns (query/impact-levels "a/x" 2 (graph-fn {"a/x" []})))))))

(deftest levels-walk-outward-one-hop-at-a-time
  (let [g (graph-fn {"a/x" ["b/1" "c/1"]
                     "b/1" ["d/1"]
                     "c/1" ["d/1"]
                     "d/1" []})]
    (testing "level 0 is the direct dependents"
      (is (= ["b/1" "c/1"] (first (qns (query/impact-levels "a/x" 1 g))))))

    (testing "depth 1 stops at direct -- the cap is honoured"
      (is (= 1 (count (query/impact-levels "a/x" 1 g)))))

    (testing "depth 2 reaches the second hop"
      (is (= [["b/1" "c/1"] ["d/1"]] (qns (query/impact-levels "a/x" 2 g)))))

    (testing "a qn reachable by two paths is reported once"
      (is (= 1 (count (second (query/impact-levels "a/x" 2 g))))))))

(deftest a-cycle-terminates-and-never-reports-the-target
  (let [g (graph-fn {"a/x" ["b/1"]
                     "b/1" ["a/x"]})
        levels (query/impact-levels "a/x" 5 g)]
    (testing "the walk stops instead of recurring forever"
      (is (= [["b/1"]] (qns levels))))

    (testing "the target is never its own dependent"
      (is (not (contains? (set (mapcat identity (qns levels))) "a/x"))))))

(defn- level-fn
  "A frontier-fn over the same literal graph: every dependent of a whole level
   in one call, counting the calls."
  [m calls]
  (fn [_rows raw]
    (swap! calls inc)
    (mapcat (fn [{:keys [qn]}] (map (fn [c] {:qn c}) (get m qn []))) raw)))

(deftest a-level-at-a-time-walk-answers-what-the-per-node-walk-answers
  (let [m {"a/x" ["b/1" "c/1"] "b/1" ["d/1" "e/1"] "c/1" ["d/1" "a/x"]
           "d/1" ["f/1"] "e/1" [] "f/1" ["b/1"]}]
    (doseq [depth [1 2 3 4 6]]
      (let [calls (atom 0)
            per-node (query/impact-levels "a/x" depth (graph-fn m))
            batched  (query/impact-levels "a/x" depth (graph-fn m) (level-fn m calls))]
        (is (= (mapv set (qns per-node)) (mapv set (qns batched))) (str "depth " depth))
        (is (<= @calls (max 0 (dec depth))) "one frontier call per level, never per node")))))

(deftest raw-rows-keep-every-entry-id-of-a-duplicated-qn
  (testing "a qn indexed under two ids still expands through both"
    (let [root     (fn [_] [{:qn "b/1" :id "b-old"} {:qn "b/1" :id "b-new"}])
          frontier (fn [_rows raw]
                     (when (= #{"b-old" "b-new"} (set (map :id raw)))
                       [{:qn "c/1" :id "c"}]))]
      (is (= ["c/1"] (second (qns (query/impact-levels "a/x" 2 root frontier))))))))

(deftest a-leaf-that-is-unindexed-is-not-an-error
  (testing "nil deeper in the walk is a leaf, not a miss -- level 0 survives"
    (is (= [["b/1"]]
           (qns (query/impact-levels "a/x" 3 (graph-fn {"a/x" ["b/1"]})))))))
