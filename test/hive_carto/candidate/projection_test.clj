(ns hive-carto.candidate.projection-test
  "An edge is bound to the layout it REALIZES, never to its index."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.partition :as partition]
            [hive-carto.candidate.preview :as preview]
            [hive-carto.candidate.projection :as projection]
            [hive-dsl.result :as r]))

(defn- move
  [qn to-file]
  {:adt/type :Action
   :adt/variant :action/move-form
   :qn qn
   :to-file to-file})

(defn- layout
  [id actions]
  {:preview/layout
   {:partition/id id
    :partition/baseline? false
    :partition/projection
    {:projection/recipe :carto/split-namespace
     :projection/actions (vec actions)
     :projection/migration-cost (count actions)}}})

(defn- edge
  [id action]
  {:edge/id id :edge/action action})

(def ^:private move-a (move "demo/a" "src/demo/left.clj"))
(def ^:private move-b (move "demo/b" "src/demo/left.clj"))
(def ^:private move-c (move "demo/c" "src/demo/right.clj"))

(def ^:private left (layout "left-layout" [move-a move-b]))
(def ^:private right (layout "right-layout" [move-c]))

(deftest a-layout-is-realized-only-by-the-moves-it-calls-for
  (let [candidate (:preview/layout left)]
    (is (true? (partition/realizes? candidate move-a)))
    (is (true? (partition/realizes? candidate move-b)))
    (testing "a move to a different destination is a different move"
      (is (false? (partition/realizes? candidate
                                       (move "demo/a" "src/demo/right.clj")))))
    (testing "the same qn under another layout does not count"
      (is (false? (partition/realizes? candidate move-c))))
    (testing "a non-move action can never realize a partition"
      (is (false? (partition/realizes?
                   candidate
                   {:adt/type :Action
                    :adt/variant :action/make-pure
                    :qn "demo/a"}))))
    (testing "a layout with no projection calls for nothing"
      (is (false? (partition/realizes? {:partition/id "bare"} move-a))))))

(deftest the-pairing-does-not-depend-on-enumeration-order
  (let [edges [(edge "e-003" move-c) (edge "e-001" move-a)
               (edge "e-002" move-b)]]
    (testing "each layout takes an edge that actually realizes it"
      (is (= "e-001" (:edge/id (projection/realizing-edge left edges))))
      (is (= "e-003" (:edge/id (projection/realizing-edge right edges)))))
    (testing "every permutation of the enumeration yields the same pairing"
      (doseq [permutation (list edges (vec (reverse edges)) (shuffle edges))]
        (is (= "e-001"
               (:edge/id (projection/realizing-edge left permutation))))
        (is (= "e-003"
               (:edge/id (projection/realizing-edge right permutation))))))
    (testing "ties among realizing edges resolve by :edge/id, not position"
      (is (= "e-001"
             (:edge/id
              (projection/realizing-edge
               left
               [(edge "e-002" move-b) (edge "e-001" move-a)])))))))

(deftest a-layout-no-edge-realizes-borrows-nothing
  (is (nil? (projection/realizing-edge right [(edge "e-001" move-a)])))
  (testing "the projector refuses rather than pairing by position"
    (let [result
          (preview/project-paths
           (projection/->EnumeratedPathProjector nil)
           {:preview/goal {:preview/world (fixtures/sealed-world "a")}
            :preview/enumeration
            {:enumeration/accepted [(edge "e-009" (move "demo/z" "src/demo/other.clj"))]}
            :preview/evaluations [left right]})]
      (is (r/err? result))
      (is (= :projection/no-projectable-paths (:error result)))
      (is (= 2 (:layouts result)))
      (is (= 2 (:unrealized result))
          "both layouts went unrealized; neither borrowed the stray edge"))))
