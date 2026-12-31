(ns hive-carto.cartography.impact-rows-test
  "An impact answer names the kind of edge behind each dependent, so a
   late-bound `requiring-resolve` reference never reads as a call, and says
   what it covers in one line. Pure: no store."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.impact-rows :as ir]
            [hive-carto.cartography.query :as query]
            [clojure.string :as str]))

(deftest edge-kinds-come-from-the-stored-source-type
  (is (= :call (ir/edge-via {:source-type :automated})))
  (is (= :call (ir/edge-via {})) "a row with no source-type is a static call")
  (is (= :call (ir/edge-via {:source-type :cbm-static})))
  (is (= :macro (ir/edge-via {:source-type "macroexpanded"})))
  (is (= :resolve (ir/edge-via {:source-type :quoted-symbol})))
  (is (= :edn (ir/edge-via {:source-type :edn-reference})))
  (is (= :runtime (ir/edge-via {:source-type :runtime}))))

(deftest a-resolve-only-dependent-is-distinguishable
  (let [rows [{:qn "a.core/f" :source-type :automated}
              {:qn "h.housekeeping/run" :source-type :quoted-symbol}]]
    (testing "desired: the quoted-only dependent is filed under :resolve"
      (is (= {:call ["a.core/f"] :resolve ["h.housekeeping/run"]} (ir/by-via rows))))
    (testing "undesired: a qn both called and quoted reads as resolve-only"
      (is (= {:call ["b/g"]}
             (ir/by-via [{:qn "b/g" :source-type :quoted-symbol}
                         {:qn "b/g" :source-type :automated}]))))
    (testing "each qn once, sorted; no invented kinds"
      (is (= {:call ["a/x" "b/y"]}
             (ir/by-via [{:qn "b/y"} {:qn "a/x"} {:qn "b/y" :line 9}])))
      (is (= {} (ir/by-via []))))))

(deftest require-sites-and-nameless-entries-are-not-dependents
  (is (= {:call ["a.core/f"]}
         (ir/by-via [{:qn "a.core/f"}
                     {:qn "a.core/ns"}
                     {:qn "8f0c2a4e-1b2c-5d3e-9f40-123456789abc" :missing-entry? true}]))))

(deftest later-levels-keep-the-strongest-edge-per-qn
  (let [root     (fn [_] [{:qn "b/1" :id "b"}])
        frontier (fn [_ _] [{:qn "c/1" :source-type :quoted-symbol}
                            {:qn "c/1" :source-type :automated}])]
    (is (= :call (ir/edge-via (first (second (query/impact-levels "a/x" 2 root frontier))))))))

(deftest every-dependent-is-labelled-with-its-hop-distance
  (let [levels [[{:qn "b.core/f"}]
                [{:qn "c.core/g"} {:qn "c.core/h" :source-type :quoted-symbol}]
                [{:qn "d.core/k"}]
                []]
        hops   (ir/by-hop levels)]
    (testing "desired: hop 2 and hop 3 are separate, never merged into one bucket"
      (is (= {2 {:call ["c.core/g"] :resolve ["c.core/h"]}
              3 {:call ["d.core/k"]}}
             hops))
      (is (= [2 3] (keys hops)) "hops ascend"))
    (testing "undesired: the direct level or an empty level gets a hop entry"
      (is (not (contains? hops 1)))
      (is (not (contains? hops 4))))
    (testing "a direct-only answer has no further hops"
      (is (= {} (ir/by-hop [[{:qn "b/f"}]]))))))

(deftest a-deeper-walk-keeps-the-two-hop-answer-intact
  (let [g     {"a/x" ["b/1"] "b/1" ["c/1"] "c/1" ["d/1"] "d/1" []}
        cfn   (fn [qn] (some->> (get g qn) (mapv (fn [c] {:qn c}))))
        hops3 (ir/by-hop (query/impact-levels "a/x" 3 cfn))]
    (testing "desired: re-running at a larger depth adds hop 3, hop 2 is unchanged"
      (is (= {2 {:call ["c/1"]}} (ir/by-hop (query/impact-levels "a/x" 2 cfn))))
      (is (= {2 {:call ["c/1"]} 3 {:call ["d/1"]}} hops3)))
    (testing "undesired: the hop-3 dependent reads as a two-hop dependent"
      (is (not (some #{"d/1"} (get-in hops3 [2 :call])))))))

(deftest the-summary-states-coverage-in-one-short-line
  (let [s (ir/summary {:call ["a.core/f" "a.core/g"] :resolve ["h.hk/run"]}
                      {2 {:macro ["d.web/h"]}} 2)]
    (testing "desired: counts, namespaces, per-hop split, depth and edge kinds"
      (is (str/starts-with? s "4 dependents in 3 ns (3 direct, 1 at hop 2, depth 2)"))
      (is (str/includes? s "2 call, 1 macro, 1 resolve (quoted, never called)")))
    (testing "desired: each further hop is counted on its own"
      (is (str/includes? (ir/summary {:call ["a/f"]} {2 {:call ["b/g"]} 3 {:call ["c/h" "c/i"]}} 3)
                         "(1 direct, 1 at hop 2, 2 at hop 3, depth 3)")))
    (testing "desired: the basis says text matches cannot occur"
      (is (str/includes? s "no docstring/comment hits")))
    (testing "undesired: a summary longer than one short line"
      (is (< (count s) 170))))
  (testing "undesired: a resolve caveat when nothing is late-bound"
    (is (not (str/includes? (ir/summary {:call ["a/f"]} {} 2) "never called")))))
