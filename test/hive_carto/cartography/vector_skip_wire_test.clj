;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vector-skip-wire-test
  "The skipped-vector-leg marker as a carto CALLER reads it
   (an earlier bug report, item 2).

   The MCP answer is JSON, and the encoder drops a keyword's namespace: a
   marker keyed :vector/skipped? reaches the wire as \"skipped?\", which does
   not say what was skipped. This suite pins the wire names through the real
   handler, and the cases the in-process suites did not cover: a leg that
   failed for some scopes only, a store that reports failure as an envelope
   instead of throwing, and a thrown :error that is not a keyword."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.multi-search :as h]
            [hive-carto.cartography.multi-search :as ms]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.search-degraded :as search-degraded]
            [hive-carto.cartography.semantic-grep :as sg]
            [hive-dsl.result :as r]))

(def ^:private unresponsive
  (ex-info "The :carto vector store did not answer :search-similar within 200ms"
           {:error :carto/vector-store-unresponsive :op :search-similar}))

(defn- collectors
  "Tag leg answers one row for s1. The semantic leg fails for every scope in
   FAILING and answers one embedding hit for any other scope."
  [failing]
  {:tag-fn        (fn [_] [{:qn "foo/bar" :ns "foo" :name "bar" :scope "s1"
                            :file "/w/s1/src/foo.clj"}])
   :semantic-fn   (fn [{:keys [query scope]}]
                    (if (failing scope)
                      (sg/backend-failure unresponsive query scope)
                      [{:qn "foo/baz" :ns "foo" :name "baz" :form-type "defn"
                        :score 0.9}]))
   :structural-fn (fn [_] [])
   :scope->dir-fn (fn [_] nil)
   :kg-rank-fn    (fn [_] {:qn->caller-cnt {}})})

(defn- search [scopes failing]
  (ms/multi-search {:scopes scopes :query "bar" :ns-pattern "foo"
                    :modes ["tag" "semantic"]}
                   (collectors failing)))

(defn- wire
  "The handler's JSON answer, string-keyed exactly as a caller receives it,
   with the pipeline run over injected collectors."
  [scopes failing]
  (let [real ms/multi-search]
    (with-redefs [ms/multi-search (fn [p] (real p (collectors failing)))]
      (binding [anchor/*anchor* (reify anchor/IPathAnchor
                                  (-root [_ s] (when (= s "s1") "/w/s1"))
                                  (-exists? [_ _] false))]
        (json/read-str (:text (h/handle-multi-search
                               {:scopes scopes :query "bar" :ns-pattern "foo"
                                :modes ["tag" "semantic"]})))))))

(deftest the-wire-answer-names-the-vector-leg
  (let [body (wire ["s1"] #{"s1"})]
    (testing "the marker says WHICH leg was skipped"
      (is (true? (get body "vector-skipped?")) (pr-str (keys body)))
      (is (= ["s1"] (mapv #(get % "scope") (get body "vector-skip-reasons")))))
    (testing "and no unqualified leftover of a namespaced key reaches the wire"
      (is (not (contains? body "skipped?")))
      (is (not (contains? body "skip-reasons"))))
    (testing "the legs that worked are still answered"
      (is (= 1 (get body "count"))))))

(deftest a-healthy-wire-answer-carries-no-marker
  (let [body (wire ["s1"] #{})]
    (is (not-any? #(contains? body %)
                  ["vector-skipped?" "vector-partial?" "vector-skip-reasons"
                   "skipped?" "skip-reasons"]))))

(deftest a-leg-that-failed-for-some-scopes-is-partial-not-skipped
  (let [out (search ["s1" "s2"] #{"s1"})]
    (testing "the answer holds an embedding hit, so the leg was not skipped"
      (is (= 1 (get-in out [:per-mode :semantic])))
      (is (not (contains? out :vector-skipped?))))
    (testing "but it still says which scopes are missing"
      (is (true? (:vector-partial? out)))
      (is (= ["s1"] (mapv :scope (:vector-skip-reasons out))))))
  (testing "every scope failing is a skipped leg"
    (let [out (search ["s1" "s2"] #{"s1" "s2"})]
      (is (true? (:vector-skipped? out)))
      (is (not (contains? out :vector-partial?)))
      (is (= ["s1" "s2"] (mapv :scope (:vector-skip-reasons out)))))))

(deftest vector-skip-is-pure-over-errors-and-scopes
  (is (nil? (search-degraded/vector-skip [{:mode :tag :scope "a" :reason "x"}] ["a"])))
  (is (= {:vector-skipped? true :vector-skip-reasons [{:scope "a" :reason "r"}]}
         (search-degraded/vector-skip [{:mode :semantic :scope "a" :reason "r"}] ["a"])))
  (is (= {:vector-partial? true :vector-skip-reasons [{:scope "a" :reason "r"}]}
         (search-degraded/vector-skip [{:mode :semantic :scope "a" :reason "r"}] ["a" "b"]))))

(deftest a-failure-envelope-is-marked-like-a-thrown-failure
  (let [res (sg/project-facade-result {:query "bar" :scope "s1"}
                                      {:success? false :error :qdrant/no-embedder})]
    (is (r/err? res))
    (is (= :qdrant/no-embedder (:error res)))
    (is (true? (:vector-skipped? res)))))

(deftest a-thrown-failure-is-marked-with-an-un-namespaced-key
  (let [e (sg/backend-failure unresponsive "q" "s")]
    (is (true? (:vector-skipped? e)))
    (is (not (contains? e :vector/skipped?)))))

(deftest a-non-keyword-thrown-error-is-not-adopted-as-the-category
  (doseq [bad ["a string" {:nested 1} 42]]
    (is (= :carto/backend-search-failed
           (:error (sg/backend-failure (ex-info "m" {:error bad}) "q" "s")))
        (pr-str bad)))
  (is (= :store/broken
         (:error (sg/backend-failure (ex-info "m" {:error :store/broken}) "q" "s")))))
