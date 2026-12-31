(ns hive-carto.cartography.multi-search-lexical-fallback-test
  "A prose query whose semantic leg fails (an embed failure) answers the
   forms whose names carry the query's words, labelled as a lexical
   fallback, instead of an empty result.
   an earlier bug report, hypothesis 20261020123027-0312d9d9.
   Collectors are stubs."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.multi-search :as ms]
            [hive-carto.cartography.search-degraded :as sd]))

(def ^:private rows
  [{:scope "s" :qn "acme.store/save-order" :file "/s/store.clj" :line 3}
   {:scope "s" :qn "acme.store/load-config" :file "/s/store.clj" :line 9}])

(defn- collectors
  "Stub collectors: the semantic leg answers `semantic`, the tag leg
   filters `rows` by the name-pattern it was called with and records the
   calls."
  [semantic tag-calls]
  {:tag-fn        (fn [params]
                    (swap! tag-calls conj params)
                    (let [pat (:name-pattern params)]
                      (if (and pat (> (count pat) 2))
                        (let [re (re-pattern (subs pat 1 (dec (count pat))))]
                          (filterv #(re-find re (subs (:qn %) (inc (.indexOf ^String (:qn %) "/"))))
                                   rows))
                        rows)))
   :semantic-fn   semantic
   :structural-fn (fn [_] [])
   :scope->dir-fn (fn [_] nil)
   :kg-rank-fn    (fn [_] {})})

(def ^:private embed-failed
  (fn [_] (throw (ex-info "embedding failed" {:error :qdrant/embed-failed}))))

(deftest lexical-pattern-keeps-content-words
  (is (= "/(?i)(?:\\Qsave\\E|\\Qorder\\E)/" (sd/lexical-pattern "how do we save an order")))
  (is (nil? (sd/lexical-pattern "it is on")))
  (is (nil? (sd/lexical-pattern nil))))

(deftest an-embed-failure-falls-back-to-name-search
  (let [calls (atom [])
        out   (ms/multi-search {:scope "s" :query "save the order"}
                               (collectors embed-failed calls))]
    (testing "the hits come from a name search over the query's words"
      (is (= ["acme.store/save-order"] (mapv :qn (:results out))) (pr-str out))
      (is (= 1 (count @calls))))
    (testing "the answer says it degraded, and how"
      (is (= :lexical (get-in out [:fallback :mode])))
      (is (= 1 (get-in out [:fallback :count])))
      (is (= {:semantic :errored} (:degraded out)))
      (is (true? (:vector-skipped? out))))))

(deftest a-working-semantic-leg-runs-no-fallback
  (let [calls (atom [])
        out   (ms/multi-search {:scope "s" :query "save the order"}
                               (collectors (fn [_] [{:qn "acme.store/save-order" :score 0.9}])
                                           calls))]
    (is (not (contains? out :fallback)))
    (is (empty? @calls))))
