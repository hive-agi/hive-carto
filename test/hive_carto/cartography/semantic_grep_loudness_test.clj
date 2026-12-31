;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.semantic-grep-loudness-test
  "The silent zero.

   The carto vector backend returned 5 points for `parse edn config` while
   semantic-grep reported 0 hits — and nothing errored. Chain:
     store hands back undecoded scored points
       -> granular/normalize-semantic degrades each to {:opaque true} (no :qn)
       -> rows->hits' (filter :qn) drops them all
       -> [] — indistinguishable from an honest miss.

   These tests pin the two contracts that make that impossible to repeat:
   rows the pipeline cannot read are an ERROR, and a failing backend envelope
   is an ERROR. A genuinely empty backend is still, correctly, []."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.handlers.semantic-grep :as h]
            [hive-carto.cartography.semantic-grep :as sg]))

(deftest all-opaque-rows-are-an-error-not-empty
  (testing "N backend points that carry no :qn => :carto/opaque-backend-rows"
    (with-redefs [sg/collect-similar
                  (fn [_] {:success? true :count 3
                           :results [(Object.) (Object.) (Object.)]})]
      (let [res (sg/semantic-grep {:query "x" :scope "hive-mcp"})]
        (is (not= [] res) "a populated backend must never read as 'no matches'")
        (is (r/err? res))
        (is (= :carto/opaque-backend-rows (:error res)))
        (is (= 3 (:n res)))))))

(deftest failing-backend-envelope-is-an-error
  (testing "{:success? false :error :qdrant/no-embedder} => r/err, not []"
    (with-redefs [sg/collect-similar
                  (fn [_] {:success? false :error :qdrant/no-embedder
                           :count 0 :results []})]
      (let [res (sg/semantic-grep {:query "x" :scope "hive-mcp"})]
        (is (r/err? res))
        (is (= :qdrant/no-embedder (:error res)))))))

(deftest genuinely-empty-backend-is-still-empty
  (testing "zero rows is an honest miss, not an error"
    (with-redefs [sg/collect-similar (fn [_] {:success? true :count 0 :results []})]
      (is (= [] (sg/semantic-grep {:query "x" :scope "hive-mcp"}))))
    (with-redefs [sg/collect-similar (fn [_] [])]
      (is (= [] (sg/semantic-grep {:query "x" :scope "hive-mcp"}))))))

(deftest readable-rows-still-project-to-hits
  (testing "decoded rows (the post-fix store shape) yield ranked hits"
    ;; Both scores sit above the planner's default relevance floor (0.45):
    ;; this test pins row projection, the floor has its own trifecta.
    (with-redefs [sg/collect-similar
                  (fn [_] {:success? true :count 2
                           :results [{:id "e1" :score 0.9
                                      :tags ["carto" "ns:foo" "qn:foo/bar" "form:defn" "vis:public"]
                                      :content "(defn bar [] 1)"}
                                     {:id "e2" :score 0.5
                                      :tags ["carto" "ns:foo" "qn:foo/baz" "form:defn" "vis:public"]
                                      :content "(defn baz [] 2)"}]})]
      (let [hits (sg/semantic-grep {:query "bar" :scope "hive-mcp"})]
        (is (vector? hits))
        (is (= ["foo/bar" "foo/baz"] (mapv :qn hits)))
        (is (apply distinct? (map :score hits))
            "all-identical scores are the zero-vector signature")))))

(deftest mixed-rows-filter-normally
  (testing "an untagged row among readable ones is dropped, not an error"
    (with-redefs [sg/collect-similar
                  (fn [_] {:success? true :count 2
                           :results [{:id "e1" :score 0.9 :tags ["carto" "qn:foo/bar"]
                                      :content "x"}
                                     {:id "e2" :score 0.4 :tags ["carto"] :content "y"}]})]
      (let [hits (sg/semantic-grep {:query "bar" :scope "hive-mcp"})]
        (is (vector? hits))
        (is (= ["foo/bar"] (mapv :qn hits)))))))

(deftest a-throwing-backend-is-an-error
  (testing "collect-similar no longer swallows a backend exception into []"
    (with-redefs [sg/carto-search-fn (constantly (fn [& _] (throw (ex-info "grpc down" {}))))]
      (let [res (sg/collect-similar {:query "x" :scope "hive-mcp"})]
        (is (r/err? res))
        (is (= :carto/backend-search-failed (:error res)))))))

(deftest handler-surfaces-the-error
  (testing "the boundary reports a backend failure instead of {:count 0}"
    (with-redefs [sg/semantic-grep (fn [_] (r/err :carto/opaque-backend-rows {:n 3}))]
      (let [resp (h/handle-semantic-grep {:query "x" :scope "hive-mcp"})]
        (is (re-find #"opaque-backend-rows" (:text resp)))
        (is (re-find #"error" (:text resp)))))))
