;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi-search-test
  "Boundary tests for `handle-multi-search`. The pipeline body is mocked at
   `ms/multi-search` so these exercise ONLY the handler's boundary duties:
   param coercion (scopes / modes / pattern EDN / kg-rank? / limit), the
   usage guard, and the JSON-friendly envelope (sources → sorted vec).
   Mirrors carto_search_scopes_test discipline."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.data.json :as json]
            [hive-carto.cartography.handlers.multi-search :as h]
            [hive-carto.cartography.multi-search :as ms]
            [hive-carto.cartography.path-anchor :as anchor]))

(defn- parse [resp] (json/read-str (:text resp) :key-fn keyword))

(def ^:private empty-result
  {:results [] :count 0 :scopes [] :modes-run [] :per-mode {} :errors []})

;; =============================================================================
;; Usage guard
;; =============================================================================

(deftest requires-a-search-signal
  (testing "no query/pattern/filter → error, pipeline not invoked"
    (let [called (atom false)]
      (with-redefs [ms/multi-search (fn [_] (reset! called true) empty-result)]
        (let [body (parse (h/handle-multi-search {:scopes ["hk"]}))]
          (is (contains? body :error))
          (is (false? @called) "guard short-circuits before the pipeline"))))))

;; =============================================================================
;; Param coercion + forwarding
;; =============================================================================

(deftest scopes-de-duped-and-forwarded
  (let [cap (atom nil)]
    (with-redefs [ms/multi-search (fn [p] (reset! cap p)
                                    (assoc empty-result :scopes ["hk" "ha"]
                                           :modes-run [:semantic]))]
      (let [body (parse (h/handle-multi-search
                         {:scopes ["hk" "" "hk" "ha" "  "] :query "resolver"}))]
        (is (= ["hk" "ha"] (:scopes @cap)) "blanks + dupes stripped")
        (is (= "resolver" (:query @cap)))
        (is (= "carto_multi_search" (:command body)))
        (is (= ["hk" "ha"] (:scopes body)))))))

(deftest parses-edn-pattern-string
  (testing "MCP string pattern is read into a Clojure form for structural mode"
    (let [cap (atom nil)]
      (with-redefs [ms/multi-search (fn [p] (reset! cap p) empty-result)]
        (h/handle-multi-search {:scopes ["hk"]
                                :pattern "(try ?b (catch Exception _ nil))"})
        (is (= '(try ?b (catch Exception _ nil)) (:pattern @cap)))))))

(deftest blank-pattern-is-nil
  (let [cap (atom nil)]
    (with-redefs [ms/multi-search (fn [p] (reset! cap p) empty-result)]
      ;; query present so the guard passes; pattern blank → nil
      (h/handle-multi-search {:scopes ["hk"] :query "x" :pattern "   "})
      (is (nil? (:pattern @cap))))))

(deftest coerces-modes-kg-rank-and-limit
  (let [cap (atom nil)]
    (with-redefs [ms/multi-search (fn [p] (reset! cap p) empty-result)]
      (h/handle-multi-search {:scopes ["hk"] :query "x"
                              :modes ["tag" "semantic"] :kg-rank? "true" :limit "12"})
      (is (= ["tag" "semantic"] (:modes @cap)))
      (is (true? (:kg-rank? @cap)))
      (is (= 12 (:limit @cap))))))

(deftest limit-defaults-to-50
  (let [cap (atom nil)]
    (with-redefs [ms/multi-search (fn [p] (reset! cap p) empty-result)]
      (h/handle-multi-search {:scopes ["hk"] :query "x"})
      (is (= 50 (:limit @cap))))))

;; =============================================================================
;; Envelope shaping
;; =============================================================================

(deftest sources-rendered-as-sorted-vec
  (testing "verbose: MultiHit :sources set → sorted vec of names (sets don't survive JSON)"
    (with-redefs [ms/multi-search
                  (fn [_]
                    (assoc empty-result
                           :count 1 :scopes ["hk"] :modes-run [:tag]
                           :per-mode {:tag 1}
                           :results [{:qn "n/f" :scope "hk" :file "/w/hk/src/n.clj"
                                      :sources #{:tag :embedding} :score 0.7}]))]
      (let [body (binding [anchor/*anchor* (reify anchor/IPathAnchor
                                            (-root [_ s] (when (= s "hk") "/w/hk"))
                                            (-exists? [_ _] false))]
                   (parse (h/handle-multi-search {:scopes ["hk"] :ns-pattern "n" :verbose true})))]
        (is (= 1 (:count body)))
        (is (= ["embedding" "tag"] (-> body :results first :sources)))
        (is (= "n/f" (-> body :results first :qn)))))))

(deftest default-rows-are-compact-and-selectable
  (with-redefs [ms/multi-search
                (fn [_]
                  (assoc empty-result
                         :count 1 :scopes ["hk"] :modes-run [:tag] :per-mode {:tag 1}
                         :results [{:qn "n/f" :ns "n" :name "f" :scope "hk" :file "/w/hk/src/n.clj"
                                    :sources #{:tag :embedding} :embedding-score 0.6
                                    :score 0.712345 :visibility "public"}]))]
    (binding [anchor/*anchor* (reify anchor/IPathAnchor
                              (-root [_ s] (when (= s "hk") "/w/hk"))
                              (-exists? [_ _] false))]
    (let [row (-> (parse (h/handle-multi-search {:scopes ["hk"] :ns-pattern "n"}))
                  :results first)]
      (is (= {:qn "n/f" :file "src/n.clj" :score 0.712} row)))
    (is (= [{:qn "n/f"}]
           (:results (parse (h/handle-multi-search {:scopes ["hk"] :ns-pattern "n"
                                                    :select ["qn"]}))))))))

(deftest worktree-copies-are-left-out-of-search-rows
  (with-redefs [ms/multi-search
                (fn [_]
                  (assoc empty-result
                         :count 3 :scopes ["hk"] :modes-run [:structural]
                         :results [{:qn "n/f" :scope "hk" :file "/w/hk/src/n.clj"}
                                   {:qn "n/f" :scope "hk" :file "/w/hk/hk-wt/src/n.clj"}
                                   {:qn "n/g" :scope "hk" :file "/w/hk/test/n_test.clj"}]))]
    (binding [anchor/*anchor* (reify anchor/IPathAnchor
                                (-root [_ s] (when (= s "hk") "/w/hk"))
                                (-exists? [_ _] false))]
      (testing "desired: the -wt copy is dropped and counted"
        (let [body (parse (h/handle-multi-search {:scopes ["hk"] :ns-pattern "n"}))]
          (is (= ["src/n.clj" "test/n_test.clj"] (mapv :file (:results body))))
          (is (= {:worktree-copies 1} (:dropped body)))))
      (testing "desired: exclude-tests and include-worktrees are honoured"
        (is (= ["src/n.clj" "hk-wt/src/n.clj"]
               (mapv :file (:results (parse (h/handle-multi-search
                                             {:scopes ["hk"] :ns-pattern "n"
                                              :include-worktrees true
                                              :exclude-tests "true"}))))))))))

(deftest echoes-errors-and-per-mode
  (with-redefs [ms/multi-search
                (fn [_]
                  (assoc empty-result
                         :scopes ["hk" "bad"] :modes-run [:semantic]
                         :per-mode {:semantic 3}
                         :errors [{:mode :semantic :scope "bad" :reason "semantic-grep failed"}]))]
    (let [body    (parse (h/handle-multi-search {:scopes ["hk" "bad"] :query "x"}))
          verbose (parse (h/handle-multi-search {:scopes ["hk" "bad"] :query "x" :verbose true}))]
      (is (= 1 (count (:errors body))))
      (is (= "bad" (-> body :errors first :scope)))
      (testing "per-mode tallies and the limit echo are verbose-only"
        (is (not (contains? body :per-mode)))
        (is (not (contains? body :limit)))
        (is (= 3 (-> verbose :per-mode :semantic)))))))
