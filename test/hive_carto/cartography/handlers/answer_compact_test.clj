(ns hive-carto.cartography.handlers.answer-compact-test
  "What compaction drops from an answer, and what it must keep."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.answer-compact :as c]))

(def ^:private hit
  {:qn "a.b/f" :ns "a.b" :name "f" :file "src/a/b.clj" :line 3
   :scope "proj" :sources ["embedding" "tag"] :embedding-score 0.70171225
   :score 0.35085612535476685 :form-type "defn" :visibility "public"
   :preview "(defn f [])"})

(deftest search-row-drops-derivable-and-internal-fields
  (is (= {:qn "a.b/f" :file "src/a/b.clj" :line 3 :score 0.351
          :form-type "defn" :preview "(defn f [])"}
         (c/compact-search-row true hit)))
  (testing "a private form keeps its visibility, a multi-scope row its scope"
    (is (= {:visibility "private" :scope "proj"}
           (select-keys (c/compact-search-row false (assoc hit :visibility "private"))
                        [:visibility :scope]))))
  (testing "a row without :qn keeps :ns and :name"
    (is (= {:ns "a.b" :name "f"}
           (select-keys (c/compact-search-row true (dissoc hit :qn)) [:ns :name])))))

(deftest rows-keep-scope-only-when-scopes-differ
  (is (every? #(not (contains? % :scope))
              (c/compact-search-rows [hit (assoc hit :qn "a.b/g")])))
  (is (= ["proj" "other"]
         (mapv :scope (c/compact-search-rows [hit (assoc hit :scope "other")])))))

(deftest select-narrows-rows
  (is (= [{:qn "a.b/f" :line 3}] (c/select-row-keys ["qn" "line"] [hit])))
  (is (= [{:qn "a.b/f" :line 3}] (c/select-row-keys "qn, line" [hit])))
  (is (= [hit] (c/select-row-keys nil [hit])))
  (is (= [hit] (c/select-row-keys [] [hit]))))

(deftest envelope-drops-echoes-and-empty-errors
  (is (= {:command "carto_multi_search" :count 1 :roots {"proj" "/r"} :results []}
         (c/compact-search-envelope
          {:command "carto_multi_search" :count 1 :limit 8 :scopes ["proj"]
           :roots {"proj" "/r"} :modes-run ["semantic"] :per-mode {:semantic 16}
           :errors [] :form-type nil :results []})))
  (testing "errors and scopes that say something stay"
    (let [out (c/compact-search-envelope {:scopes ["a" "b"] :roots {"a" "/a"}
                                          :errors [{:mode :semantic}]})]
      (is (= ["a" "b"] (:scopes out)))
      (is (= [{:mode :semantic}] (:errors out))))))

(deftest read-form-collapses-unnamed-edges
  (let [ans {:qn "a/f" :content "(defn f \"doc\" [])" :docstring "doc"
             :entry-id "e1" :staleness 0.5 :file "/x.clj" :line 1
             :callers [{:id "u1" :confidence 0.95} {:id "u2" :confidence 0.95}]
             :callees [] :implements []}
        out (c/compact-read-form ans)]
    (is (= {:qn "a/f" :content "(defn f \"doc\" [])" :file "/x.clj" :line 1
            :callees [] :implements [] :edge-counts {:callers 2}}
           out))
    (testing "named edges and an informed staleness survive"
      (let [named (c/compact-read-form (assoc ans :callers [{:id "u1" :name "a/g"}]
                                              :staleness 0.8))]
        (is (= [{:id "u1" :name "a/g"}] (:callers named)))
        (is (= 0.8 (:staleness named)))
        (is (nil? (:edge-counts named)))))
    (testing "no content keeps the docstring"
      (is (= "doc" (:docstring (c/compact-read-form (dissoc ans :content))))))))
