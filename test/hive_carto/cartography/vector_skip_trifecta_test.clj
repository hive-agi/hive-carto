(ns hive-carto.cartography.vector-skip-trifecta-test
  "A ranked carto answer SAYS when its vector leg was skipped
   (an earlier bug report, item 2).

   The facade throws :carto/vector-store-unresponsive when the store misses
   its deadline. Before this change, collect-similar flattened that into
   :carto/backend-search-failed, and multi-search answered with the tag and
   structural legs alone, giving no top-level sign that the semantic leg was
   missing. The collectors are injected through multi-search's collector port,
   with no with-redefs."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.multi-search :as ms]
            [hive-carto.cartography.semantic-grep :as sg]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.search-degraded :as search-degraded]))

(def ^:private unresponsive
  (ex-info "The :carto vector store did not answer :search-similar within 60000ms"
           {:error :carto/vector-store-unresponsive :op :search-similar}))

(def ^:private semantic-fns
  "scenario -> :semantic-fn collector."
  {:stalled     (fn [{:keys [query scope]}] (sg/backend-failure unresponsive query scope))
   :threw       (fn [_] (throw (ex-info "boom" {})))
   :healthy     (fn [{:keys [scope]}]
                  [{:qn "foo/bar" :ns "foo" :name "bar" :form-type "defn"
                    :score 0.9 :scope scope}])})

(def ^:private collectors
  {:tag-fn        (fn [_] [{:qn "foo/bar" :ns "foo" :name "bar" :scope "s1"}])
   :structural-fn (fn [_] [])
   :scope->dir-fn (fn [_] nil)
   :kg-rank-fn    (fn [_] {:qn->caller-cnt {}})})

(defn skip-outcome
  "Run multi-search over a semantic leg in `scenario`.
   -> {:skipped? bool :has-results? bool :reasons n}."
  [scenario]
  (let [res (ms/multi-search {:scopes ["s1"] :query "bar" :ns-pattern "foo"
                              :modes ["tag" "semantic"]}
                             (assoc collectors :semantic-fn (get semantic-fns scenario)))]
    {:skipped?     (true? (:vector-skipped? res))
     :has-results? (pos? (:count res))
     :reasons      (count (:vector-skip-reasons res))}))

(deftrifecta failed-vector-leg-is-announced
  hive-carto.cartography.vector-skip-trifecta-test/skip-outcome
  {:golden-path "test/golden/hive-carto/vector-leg-skipped.edn"
   :cases       {:stalled :stalled :threw :threw :healthy :healthy}
   :gen         (gen/elements [:stalled :threw])
   :pred        #(= {:skipped? true :has-results? true :reasons 1} %)
   :num-tests   6
   :mutations   [["silent-fallback (pre-fix)"
                  (fn [_] {:skipped? false :has-results? true :reasons 0})]]})

(deftest healthy-vector-leg-is-not-marked
  (is (= {:skipped? false :has-results? true :reasons 0} (skip-outcome :healthy))))

(deftest backend-failure-keeps-the-deadline-category
  (testing "a missed deadline stays :carto/vector-store-unresponsive"
    (let [e (sg/backend-failure unresponsive "q" "s")]
      (is (r/err? e))
      (is (= :carto/vector-store-unresponsive (:error e)))
      (is (true? (:vector-skipped? e)))))
  (testing "an untyped throw is :carto/backend-search-failed"
    (is (= :carto/backend-search-failed
           (:error (sg/backend-failure (RuntimeException. "x") "q" "s"))))))

(deftest vector-skip-reads-only-semantic-errors
  (is (nil? (search-degraded/vector-skip [{:mode :tag :scope "a" :reason "x"}] ["a"])))
  (is (= {:vector-skipped? true :vector-skip-reasons [{:scope "a" :reason "r"}]}
         (search-degraded/vector-skip [{:mode :semantic :scope "a" :reason "r"}] ["a"]))))
