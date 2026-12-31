;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.query.ns-dag-trifecta-test
  "Trifecta for `query.ns-dag/ns-dag` — topological layers, cycles, fan-in
   and fan-out over an ns :require adjacency, plus the :prefix filter. And a
   port-stub test for the `ns-dag` handler boundary."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.query.ns-dag :as ns-dag]
            [hive-carto.cartography.handlers.ns-dag :as handler]
            [hive-carto.relocate.port :as port]))

(def diamond {"a" ["b" "c"] "b" ["d"] "c" ["d"] "d" []})
(def chain   {"x.a" ["x.b"] "x.b" ["x.c"] "x.c" []})
(def two-cycle {"p" ["q"] "q" ["p"] "r" ["p"]})
(def mixed   {"x.a" ["x.b" "y.z"] "x.b" [] "y.z" ["x.b"] "xy" ["x.a"]})

(def gen-ns (gen/elements ["a" "b" "c" "d" "e" "x.a" "x.b"]))

(def gen-deps
  (gen/fmap (fn [pairs] (reduce (fn [m [k v]] (update m k (fnil conj []) v)) {} pairs))
            (gen/vector (gen/tuple gen-ns gen-ns) 0 12)))

(def gen-args
  (gen/tuple gen-deps (gen/elements [nil "" "x" "a"])))

(deftrifecta ns-dag
  hive-carto.cartography.query.ns-dag/ns-dag
  {:golden-path "test/golden/carto/ns-dag.edn"
   :apply?      true
   :cases
   {:diamond   [diamond nil]
    :chain     [chain nil]
    :two-cycle [two-cycle nil]
    :prefix    [mixed "x"]
    :empty     [{} nil]}
   :gen       gen-args
   :pred      (fn [{:keys [layers cycles ns-count]}]
                (and (vector? layers) (vector? cycles)
                     (= ns-count (count (apply concat layers)))))
   :num-tests 200
   :mutations
   [["no-prefix-filter" (fn [deps _] (ns-dag/ns-dag deps nil))]
    ["flat-layers"
     (fn [deps p] (let [r (ns-dag/ns-dag deps p)]
                    (assoc r :layers [(vec (sort (apply concat (:layers r))))])))]
    ["no-cycles" (fn [deps p] (assoc (ns-dag/ns-dag deps p) :cycles []))]]})

(defspec acyclic-edges-point-to-lower-layers 200
  (prop/for-all [[deps prefix] gen-args]
    (let [{:keys [layers cycles]} (ns-dag/ns-dag deps prefix)
          layer-of (into {} (mapcat (fn [i l] (map vector l (repeat i))) (range) layers))
          in-cycle (into #{} cat cycles)]
      (every? (fn [[from tos]]
                (every? (fn [to]
                          (or (not (contains? layer-of from))
                              (not (contains? layer-of to))
                              (in-cycle from) (in-cycle to)
                              (< (layer-of to) (layer-of from))))
                        tos))
              deps))))

(defspec fan-in-sums-equal-fan-out-sums 200
  (prop/for-all [[deps prefix] gen-args]
    (let [{:keys [fan-in fan-out]} (ns-dag/ns-dag deps prefix)]
      (= (reduce + (vals fan-in)) (reduce + (vals fan-out))))))

(defrecord StubFs [files]
  port/IRepoFs
  (-source-files [_ _] (vec (keys files)))
  (-source-roots [_ _] ["src"])
  (-read-file [_ path] (get files path))
  (-git-clean? [_ _] true))

(defrecord StubLayering [deps]
  port/INsLayering
  (-ns-deps [_ _ _] deps))

(deftest handler-runs-through-the-ports
  (let [fs  (->StubFs {"/r/src/a.clj" "(ns a)" "/r/src/b.clj" "(ns b)"})
        res (handler/collect-ns-dag {:root "/r" :fs fs
                                     :layering (->StubLayering {"a" ["b"] "b" []})})]
    (testing "layers come from the layering port"
      (is (= [["b"] ["a"]] (:layers res)))
      (is (= "/r" (:root res))))))
