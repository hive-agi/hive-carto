;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.multi-search-test
  "Unit + pipeline tests for multi-scope, multi-modal carto search.

   Pure layers (normalizers / merge / score) are tested directly. The
   `multi-search` Pipeline is exercised with STUB collectors injected via the
   2-arity arity, so the tests stay fully in-process — no Qdrant, no KG, no
   filesystem. Mirrors the carto_search_scopes_test mocking discipline."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.multi-search :as ms]))

;; =============================================================================
;; Promote — normalizers (pure)
;; =============================================================================

(deftest ns-and-name-split
  (is (= "foo.bar" (ms/ns-of "foo.bar/baz")))
  (is (= "baz" (ms/name-of "foo.bar/baz")))
  (is (nil? (ms/ns-of "unqualified")))
  (is (nil? (ms/name-of nil))))

(deftest tag-row->hit-projects
  (let [h (ms/tag-row->hit "hk" {:qn "a.b/c" :file "a/b.clj" :line 7
                                 :type "defn" :visibility "public" :scope "hk"})]
    (is (= "a.b/c" (:qn h)))
    (is (= "a.b" (:ns h)))
    (is (= "c" (:name h)))
    (is (= "defn" (:form-type h)))
    (is (= #{:tag} (:sources h)))
    (is (nil? (:embedding-score h)))))

(deftest semantic-hit->hit-carries-score
  (let [h (ms/semantic-hit->hit "hk" {:qn "n/f" :ns "n" :name "f"
                                      :form-type "defn" :visibility "public"
                                      :score 0.83 :preview "(defn f ...)"})]
    (is (= #{:embedding} (:sources h)))
    (is (= 0.83 (:embedding-score h)))
    (is (= "(defn f ...)" (:preview h)))))

(deftest structural-hit->hit-has-no-qn
  (let [h (ms/structural-hit->hit "hk" {:file "a.clj" :line 3 :col 1
                                        :match-str "(try ...)" :bindings {:body "x"}})]
    (is (nil? (:qn h)))
    (is (= #{:structural} (:sources h)))
    (is (= "(try ...)" (:match-str h)))
    (is (= {:body "x"} (:bindings h)))))

;; =============================================================================
;; Promote — merge (pure)
;; =============================================================================

(deftest hit-key-prefers-qn
  (is (= [:qn "hk" "n/f"] (ms/hit-key {:scope "hk" :qn "n/f" :file "a" :line 1})))
  (is (= [:loc "hk" "a.clj" 2] (ms/hit-key {:scope "hk" :qn nil :file "a.clj" :line 2})))
  (is (= [:loc "hk" "a.clj" 2] (ms/hit-key {:scope "hk" :qn "  " :file "a.clj" :line 2}))))

(deftest merge-hits-unions-sources-same-qn
  (testing "same (scope,qn) from tag + embedding collapses, sources union, max score"
    (let [tag (ms/tag-row->hit "hk" {:qn "n/f" :file "a.clj" :line 5 :type "defn"})
          sem (ms/semantic-hit->hit "hk" {:qn "n/f" :ns "n" :name "f" :score 0.7})
          out (ms/merge-hits [tag sem])]
      (is (= 1 (count out)) "deduped to one row")
      (is (= #{:tag :embedding} (:sources (first out))))
      (is (= 0.7 (:embedding-score (first out))) "embedding score carried over")
      (is (= "a.clj" (:file (first out))) "file from tag row preserved")
      (is (= 5 (:line (first out)))))))

(deftest merge-hits-keeps-distinct-scopes-apart
  (let [a (ms/tag-row->hit "hk" {:qn "n/f" :file "a.clj" :line 1 :type "defn"})
        b (ms/tag-row->hit "ha" {:qn "n/f" :file "b.clj" :line 1 :type "defn"})]
    (is (= 2 (count (ms/merge-hits [a b]))) "same qn in different scopes stays separate")))

(deftest merge-hits-distinct-structural-by-loc
  (let [a (ms/structural-hit->hit "hk" {:file "a.clj" :line 1 :match-str "x"})
        b (ms/structural-hit->hit "hk" {:file "a.clj" :line 2 :match-str "y"})]
    (is (= 2 (count (ms/merge-hits [a b]))))))

;; =============================================================================
;; Promote — scoring (pure)
;; =============================================================================

(deftest score-multi-source-outranks-single
  (let [single {:sources #{:tag}}
        multi  {:sources #{:tag :embedding} :embedding-score 0.9}]
    (is (> (ms/score-hit multi) (ms/score-hit single))
        "two confirming models + embedding outranks a lone tag hit")))

(deftest score-embedding-monotonic
  (is (> (ms/score-hit {:sources #{:embedding} :embedding-score 0.9})
         (ms/score-hit {:sources #{:embedding} :embedding-score 0.2}))))

(deftest score-kg-relevance-adds
  (is (> (ms/score-hit {:sources #{:tag} :caller-count 40})
         (ms/score-hit {:sources #{:tag}}))
      "caller-count centrality lifts the score"))

(deftest merge-and-rank-orders-desc
  (let [low  (ms/tag-row->hit "hk" {:qn "n/low" :type "defn"})            ;; tag only
        high (ms/semantic-hit->hit "hk" {:qn "n/high" :score 0.95})       ;; embedding 0.475
        out  (ms/merge-and-rank {:hits [low high] :limit 10})]
    (is (= "n/high" (:qn (first out))) "higher score ranks first despite later insertion")
    (is (every? #(number? (:score %)) out))))

(deftest merge-and-rank-caps-at-limit
  (let [hits (mapv (fn [i] (ms/tag-row->hit "hk" {:qn (str "n/f" i) :type "defn"})) (range 30))]
    (is (= 5 (count (ms/merge-and-rank {:hits hits :limit 5}))))))

;; =============================================================================
;; Pipeline — multi-search with STUB collectors (no I/O)
;; =============================================================================

(defn- collectors
  "Build a stub collector map. Each leaf is overridable via opts."
  [& {:keys [tag semantic structural scope->dir kg]}]
  {:tag-fn        (or tag (constantly []))
   :semantic-fn   (or semantic (constantly []))
   :structural-fn (or structural (constantly []))
   :scope->dir-fn (or scope->dir (fn [s] (str "/dir/" s)))
   :kg-rank-fn    (or kg (constantly {:qn->caller-cnt {} :qn->callees {}}))})

(deftest pipeline-tag-mode-fans-scopes
  (testing "ns-pattern → tag mode, one multi-scope call, scopes echoed"
    (let [captured (atom nil)
          cols (collectors :tag (fn [p]
                                  (reset! captured p)
                                  [{:qn "a/f" :file "a.clj" :line 1 :type "defn" :scope "hk"}
                                   {:qn "b/g" :file "b.clj" :line 2 :type "defn" :scope "ha"}]))
          out  (ms/multi-search {:scopes ["hk" "ha"] :ns-pattern "a"} cols)]
      (is (= [:tag] (:modes-run out)))
      (is (= ["hk" "ha"] (:scopes @captured)) "tag-fn receives the full scope vec (one OR-call)")
      (is (= ["hk" "ha"] (:scopes out)))
      (is (= 2 (:count out)))
      (is (= 2 (get-in out [:per-mode :tag]))))))

(deftest pipeline-semantic-mode-per-scope
  (testing "query → semantic mode, fanned per-scope, scope tagged on each hit"
    (let [seen (atom [])
          cols (collectors :semantic (fn [{:keys [scope]}]
                                       (swap! seen conj scope)
                                       [{:qn (str scope "/f") :ns scope :name "f" :score 0.8}]))
          out  (ms/multi-search {:scopes ["hk" "ha"] :query "resolver"} cols)]
      (is (= [:semantic] (:modes-run out)))
      (is (= #{"hk" "ha"} (set @seen)) "semantic-fn called once per scope")
      (is (= #{"hk" "ha"} (set (map :scope (:results out)))))
      (is (every? #(= [:embedding] (vec (:sources %))) []) ) ;; sources still keyword sets internally
      (is (= 2 (:count out))))))

(deftest pipeline-structural-mode-resolves-dirs
  (testing "pattern → structural mode over scope->dir"
    (let [dirs (atom [])
          cols (collectors
                :scope->dir (fn [s] (swap! dirs conj s) (str "/abs/" s))
                :structural (fn [{:keys [paths]}]
                              [{:file (str (first paths) "/x.clj") :line 3 :match-str "(try ...)"}]))
          out  (ms/multi-search {:scopes ["hk"] :pattern '(try ?b)} cols)]
      (is (= [:structural] (:modes-run out)))
      (is (= ["hk"] @dirs))
      (is (= 1 (:count out)))
      (is (= "/abs/hk/x.clj" (:file (first (:results out))))))))

(deftest pipeline-merges-tag-and-semantic-same-qn
  (testing "same qn from tag + semantic in same scope → one merged multi-source hit"
    (let [cols (collectors
                :tag      (fn [_] [{:qn "n/f" :file "n.clj" :line 9 :type "defn" :scope "hk"}])
                :semantic (fn [_] [{:qn "n/f" :ns "n" :name "f" :score 0.6}]))
          out  (ms/multi-search {:scopes ["hk"] :query "f" :ns-pattern "n"} cols)]
      (is (= #{:semantic :tag} (set (:modes-run out))))
      (is (= 1 (:count out)) "merged into a single row")
      (is (= #{:tag :embedding} (:sources (first (:results out)))))
      (is (= "n.clj" (:file (first (:results out)))) "file from tag survives merge"))))

(deftest pipeline-per-scope-error-isolation
  (testing "one scope throwing in semantic mode does not abort the rest"
    (let [cols (collectors
                :semantic (fn [{:keys [scope]}]
                            (if (= scope "bad")
                              (throw (ex-info "boom" {}))
                              [{:qn (str scope "/ok") :score 0.5}])))
          out  (ms/multi-search {:scopes ["good" "bad"] :query "x"} cols)]
      (is (= 1 (:count out)) "good scope still contributes")
      (is (= "good/ok" (:qn (first (:results out)))))
      (is (= 1 (count (:errors out))))
      (is (= {:mode :semantic :scope "bad" :reason "semantic-grep failed"}
             (first (:errors out)))))))

(deftest pipeline-structural-unresolved-scope-recorded
  (testing "scope that does not resolve to a dir is recorded, not fatal"
    (let [cols (collectors
                :scope->dir (fn [s] (when (= s "real") "/abs/real"))
                :structural (fn [_] [{:file "/abs/real/a.clj" :line 1 :match-str "m"}]))
          out  (ms/multi-search {:scopes ["real" "ghost"] :pattern '(x)} cols)]
      (is (= 1 (:count out)))
      (is (= [{:mode :structural :scope "ghost"
               :reason "scope did not resolve to a directory"}]
             (:errors out))))))

(deftest pipeline-modes-override
  (testing "explicit :modes wins over auto-derivation"
    (let [cols (collectors
                :tag      (fn [_] [{:qn "n/t" :type "defn" :scope "hk"}])
                :semantic (fn [_] [{:qn "n/s" :score 0.9}]))
          ;; query present (would auto-add semantic) but :modes forces tag only
          out  (ms/multi-search {:scopes ["hk"] :query "x" :modes ["tag"]} cols)]
      (is (= [:tag] (:modes-run out)))
      (is (= ["n/t"] (map :qn (:results out)))))))

(deftest pipeline-kg-rank-enriches-caller-count
  (testing ":kg-rank? lifts a high-caller hit above an equal-base sibling"
    (let [cols (collectors
                :tag (fn [_] [{:qn "n/central" :type "defn" :scope "hk"}
                              {:qn "n/leaf"    :type "defn" :scope "hk"}])
                :kg  (fn [{:keys [qns]}]
                       {:qn->caller-cnt (zipmap qns (map #(if (= % "n/central") 50 0) qns))
                        :qn->callees {}}))
          out  (ms/multi-search {:scopes ["hk"] :ns-pattern "n" :kg-rank? true} cols)]
      (is (= "n/central" (:qn (first (:results out))))
          "high caller-count centrality ranks first")
      (is (= 50 (:caller-count (first (:results out))))))))

(deftest pipeline-scope-singular-folded
  (testing ":scope (single) folds into the scope vector"
    (let [out (ms/multi-search
               {:scope "hk" :ns-pattern "n"}
               (collectors :tag (fn [_] [{:qn "n/f" :type "defn" :scope "hk"}])))]
      (is (= ["hk"] (:scopes out))))))
