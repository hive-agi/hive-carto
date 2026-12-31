(ns hive-carto.cartography.search-degraded-test
  "A multi-search names every mode that ran but could not contribute: an
   errored mode, or a semantic arm that answered no rows. Collectors are
   stubs."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.multi-search :as ms]
            [hive-carto.cartography.search-degraded :as search-degraded]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn degraded-case
  "search-degraded/degraded over [modes-run per-mode error-modes]."
  [[modes per-mode error-modes]]
  (search-degraded/degraded modes per-mode (mapv (fn [m] {:mode m}) error-modes)))

(def inputs
  [[[:tag] {:tag 3} []]
   [[:semantic] {:semantic 0} []]
   [[:semantic] {:semantic 4} []]
   [[:tag :semantic] {:tag 2 :semantic 0} []]
   [[:semantic] {:semantic 0} [:semantic]]
   [[:tag :structural] {:tag 0 :structural 1} [:tag]]])

(deftrifecta degraded
  hive-carto.cartography.search-degraded-test/degraded-case
  {:golden-path "test/golden/cartography/search-degraded.edn"
   :cases       (into {} (map (fn [i] [(pr-str i) i])) inputs)
   :gen         (gen/elements inputs)
   :pred        map?
   :num-tests   30
   :mutations   [["empty-semantic-unflagged"
                  (fn [[_ _ error-modes]] (into {} (map (fn [m] [m :errored])) error-modes))]
                 ["errors-ignored"
                  (fn [[modes per-mode _]]
                    (if (and (some #{:semantic} modes) (zero? (get per-mode :semantic 0)))
                      {:semantic :empty}
                      {}))]]})

(def ^:private stub-collectors
  {:tag-fn        (fn [_] [{:scope "s" :qn "a/b" :name "b" :ns "a"}])
   :semantic-fn   (fn [_] [])
   :structural-fn (fn [_] [])
   :scope->dir-fn (fn [_] nil)
   :kg-rank-fn    (fn [_] {})})

(deftest an-empty-semantic-arm-is-reported-degraded
  (let [out (ms/multi-search {:scope "s" :query "find b" :ns-pattern "a"} stub-collectors)]
    (is (= {:semantic :empty} (:degraded out)) (pr-str (dissoc out :results)))))

(deftest a-contributing-search-carries-no-degraded-key
  (let [out (ms/multi-search {:scope "s" :ns-pattern "a"} stub-collectors)]
    (is (not (contains? out :degraded)))))
