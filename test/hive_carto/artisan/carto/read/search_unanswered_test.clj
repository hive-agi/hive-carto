;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.search-unanswered-test
  "A store that does not ANSWER is not a scope with no forms.

   Measured 2026-10-13: `carto detect detector=orphaned-comments` on scope
   hive-mcp answered total 0, partial false after about 15 s, while the same
   detector run directly found 5. The whole-scope scroll had passed the
   facade's 15 s read deadline; `entry-query` turns that throw into nil, the
   read model turned nil into an empty catalog, and `carto-search` attached an
   OK result to the empty rows. Nothing downstream could tell.

   Hermetic: `resolve/query-memory` and `resolve/resolve-scope` are stubbed."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.cartography.detectors.cache :as cache]
            [hive-carto.cartography.read-model :as read-model]))

(use-fixtures :each (fn [t] (read-model/clear!) (t) (read-model/clear!)))

(defn- entry [nm]
  {:id         (str "id-" nm)
   :project-id "s"
   :tags       ["carto" "ns:demo.core" "form:defn" "vis:public"
                (str "qn:demo.core/" nm) (str "name:" nm) "lang:clj"
                "file:/scope/s/src/demo/core.clj" "line:3"]})

(defn- search-with
  "Run carto-search against a store whose every query answers `store-answer`
   (nil = did not answer). -> {:rows :result :incomplete?}"
  [store-answer params]
  (with-redefs [resolve/query-memory  (fn [& _] store-answer)
                resolve/resolve-scope (fn [s] {:pid s :scopes [s]})]
    (let [{:keys [value results]} (cerr/capture-run-results
                                   #(search/carto-search params))]
      {:rows        value
       :result      (cerr/result-of value)
       :incomplete? (cache/snapshot-incomplete? results 0)})))

(def ^:private whole-scope {:scope "s" :ns-pattern "" :code-only? true :limit 10})
(def ^:private exact-name  {:scope "s" :name-pattern "alive" :limit 10})

(deftest an-unanswered-whole-scope-read-is-an-error-result
  (let [{:keys [rows result incomplete?]} (search-with nil whole-scope)]
    (is (= [] rows))
    (is (cerr/err? result))
    (is (= :carto/query-failed (:error result)))
    (is (true? incomplete?) "the detector cache must see this run as partial")))

(deftest an-unanswered-exact-name-read-is-an-error-result
  (let [{:keys [rows result incomplete?]} (search-with nil exact-name)]
    (is (= [] rows))
    (is (cerr/err? result))
    (is (true? incomplete?))))

(defn- search-with-answers
  "Run carto-search against a store whose n-th query answers the n-th of
   `answers` (nil = did not answer; the last one repeats).
   -> {:rows :result :incomplete? :calls}"
  [answers params]
  (let [calls (atom 0)]
    (with-redefs [resolve/query-memory  (fn [& _]
                                          (let [n (dec (swap! calls inc))]
                                            (nth answers (min n (dec (count answers))))))
                  resolve/resolve-scope (fn [s] {:pid s :scopes [s]})]
      (let [{:keys [value results]} (cerr/capture-run-results
                                     #(search/carto-search params))]
        {:rows        value
         :result      (cerr/result-of value)
         :incomplete? (cache/snapshot-incomplete? results 0)
         :calls       @calls}))))

(deftest an-unanswered-fallback-scan-is-an-error-result
  (testing "the selective query answers nothing, the whole-scope scan does not answer"
    (let [{:keys [rows result incomplete? calls]} (search-with-answers [[] nil] exact-name)]
      (is (= 2 calls) "the fallback scan ran")
      (is (= [] rows))
      (is (cerr/err? result))
      (is (= :carto/query-failed (:error result)))
      (is (true? incomplete?))))
  (testing "the selective query does not answer, the scan answers nothing"
    (let [{:keys [result incomplete?]} (search-with-answers [nil []] exact-name)]
      (is (cerr/err? result))
      (is (true? incomplete?))))
  (testing "a fallback scan that finds the name is a complete answer"
    (let [{:keys [rows result incomplete?]} (search-with-answers [[] [(entry "alive")]] exact-name)]
      (is (= ["demo.core/alive"] (mapv :qn rows)))
      (is (cerr/ok? result))
      (is (false? incomplete?)))))

(deftest an-answered-empty-scope-stays-a-complete-answer
  (doseq [params [whole-scope exact-name]]
    (let [{:keys [rows result incomplete?]} (search-with [] params)]
      (is (= [] rows))
      (is (cerr/ok? result))
      (is (false? incomplete?)))))

(deftest an-answered-scope-returns-its-rows
  (let [{:keys [rows result incomplete?]} (search-with [(entry "alive")] whole-scope)]
    (is (= ["demo.core/alive"] (mapv :qn rows)))
    (is (cerr/ok? result))
    (is (false? incomplete?))))

(deftest the-read-model-marks-and-never-caches-an-unanswered-load
  (testing "nil from the loader is the store not answering"
    (let [answer (read-model/entries ["p"] 10 (constantly nil) ::store)]
      (is (= [] (:entries answer)))
      (is (true? (:unanswered? answer)))
      (is (true? (read-model/unanswered? answer [])))))
  (testing "the next load reads the store again instead of serving the miss"
    (let [answer (read-model/entries ["p"] 10 (constantly [(entry "alive")]) ::store)]
      (is (= 1 (count (:entries answer))))
      (is (false? (:cached? answer)))
      (is (not (contains? answer :unanswered?)))))
  (testing "an answered empty load carries no marker"
    (let [answer (read-model/entries ["q"] 10 (constantly []) ::store)]
      (is (not (contains? answer :unanswered?)))
      (is (false? (read-model/unanswered? answer [])))))
  (testing "a direct read is marked through empty-rows"
    (is (true? (read-model/unanswered? nil (read-model/empty-rows nil))))
    (is (false? (read-model/unanswered? nil (read-model/empty-rows []))))
    (is (= [] (read-model/empty-rows nil)))))
