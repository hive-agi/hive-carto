;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.semantic-grep-test
  "Unit tests for semantic-grep — pure layers + pipeline composition.

   Backend `search-similar` is mocked via with-redefs over the lazy
   resolver, so tests stay fully in-process (no chroma, no qdrant)."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.semantic-grep :as sg]
            [clojure.string]))

;; =============================================================================
;; Tag parsing — pure
;; =============================================================================

(deftest extract-tag-value-pulls-prefix-suffix
  (testing "returns suffix after `<prefix>:`"
    (is (= "foo.bar" (sg/extract-tag-value ["carto" "ns:foo.bar" "form:defn"] "ns")))
    (is (= "defn"    (sg/extract-tag-value ["carto" "form:defn" "vis:public"] "form")))
    (is (= "public"  (sg/extract-tag-value ["vis:public"] "vis")))))

(deftest extract-tag-value-nil-on-miss
  (testing "absent prefix → nil"
    (is (nil? (sg/extract-tag-value ["carto" "form:defn"] "ns")))
    (is (nil? (sg/extract-tag-value [] "ns")))
    (is (nil? (sg/extract-tag-value nil "ns")))))

(deftest parse-carto-tags-extracts-all-fields
  (let [out (sg/parse-carto-tags
              ["carto" "ns:srelaying.adapters.cred.resolver"
               "form:defn" "vis:public"
               "qn:srelaying.adapters.cred.resolver/resolve!"])]
    (is (= "srelaying.adapters.cred.resolver" (:ns out)))
    (is (= "defn" (:form-type out)))
    (is (= "public" (:visibility out)))
    (is (= "srelaying.adapters.cred.resolver/resolve!" (:qn out)))))

(deftest parse-carto-tags-tolerates-missing-fields
  (let [out (sg/parse-carto-tags ["carto" "ns:foo"])]
    (is (= "foo" (:ns out)))
    (is (nil? (:form-type out)))
    (is (nil? (:visibility out)))
    (is (nil? (:qn out)))))

;; =============================================================================
;; entry->hit projection — pure (consumes granular/normalize-semantic rows)
;; =============================================================================

(deftest entry->hit-projects-all-fields
  (let [hit (sg/entry->hit
              {:entry-id "abc-123"
               :score    0.8
               :content  "(defn resolve! [ctx] ...)"
               :tags     ["carto" "ns:cred" "form:defn" "vis:public"
                          "qn:cred/resolve!"]})]
    (is (= "cred/resolve!" (:qn hit)))
    (is (= "cred" (:ns hit)))
    (is (= "resolve!" (:name hit)))
    (is (= "defn" (:form-type hit)))
    (is (= "public" (:visibility hit)))
    (is (= "abc-123" (:id hit)))
    (is (= 0.8 (:score hit)))
    (is (re-find #"resolve!" (:preview hit)))))

(deftest entry->hit-handles-multiline-preview
  (testing "preview keeps first 3 lines"
    (let [content "(defn foo [x]\n  (+ x 1)\n  (* x 2)\n  (- x 3))"
          hit     (sg/entry->hit
                    {:entry-id "1" :score 0.9 :content content
                     :tags ["qn:n/foo"]})]
      (is (= 3 (count (clojure.string/split-lines (:preview hit))))))))

(deftest entry->hit-passes-score-through
  (testing "score is verbatim from the normalized row (floor/clamp is normalize-semantic's job)"
    (is (= 0.0  (:score (sg/entry->hit {:entry-id "1" :score 0.0  :content "x" :tags ["qn:n/x"]}))))
    (is (= 0.42 (:score (sg/entry->hit {:entry-id "2" :score 0.42 :content "y" :tags ["qn:n/y"]}))))))

(deftest entry->hit-nil-score-passes-through
  (let [hit (sg/entry->hit {:entry-id "1" :content "x" :tags ["qn:n/x"]})]
    (is (nil? (:score hit)))))

(deftest entry->hit-qn-fallback-to-row-qn
  (testing "untagged row falls back to the row's :qn; ns/form-type/visibility nil"
    (let [hit (sg/entry->hit {:entry-id "1" :score 0.5 :qn "n/m" :content "z"})]
      (is (= "n/m" (:qn hit)))
      (is (= "m" (:name hit)))
      (is (nil? (:ns hit)))
      (is (nil? (:form-type hit))))))

;; =============================================================================
;; apply-secondary-filters — pure
;; =============================================================================

(deftest apply-secondary-filters-no-filters-noop
  (let [hits [{:ns "a" :form-type "defn" :visibility "public"}
              {:ns "b" :form-type "def"  :visibility "private"}]]
    (is (= 2 (count (sg/apply-secondary-filters {} hits))))))

(deftest apply-secondary-filters-form-type-narrows
  (let [hits [{:ns "a" :form-type "defn" :visibility "public"}
              {:ns "b" :form-type "def"  :visibility "public"}]
        out  (sg/apply-secondary-filters {:form-type "defn"} hits)]
    (is (= 1 (count out)))
    (is (= "a" (:ns (first out))))))

(deftest apply-secondary-filters-visibility-narrows
  (let [hits [{:ns "a" :form-type "defn" :visibility "public"}
              {:ns "b" :form-type "defn" :visibility "private"}]
        out  (sg/apply-secondary-filters {:visibility "private"} hits)]
    (is (= 1 (count out)))
    (is (= "b" (:ns (first out))))))

(deftest apply-secondary-filters-ns-pattern-narrows
  (let [hits [{:ns "srelaying.adapters.cred.resolver" :form-type "defn" :visibility "public"}
              {:ns "srelaying.domain.edge"           :form-type "defn" :visibility "public"}]
        out  (sg/apply-secondary-filters {:ns-pattern "cred"} hits)]
    (is (= 1 (count out)))))

(deftest apply-secondary-filters-and-composition
  (let [hits [{:ns "a.cred"  :form-type "defn" :visibility "public"}
              {:ns "a.cred"  :form-type "def"  :visibility "public"}
              {:ns "b.other" :form-type "defn" :visibility "public"}]
        out  (sg/apply-secondary-filters
               {:ns-pattern "cred" :form-type "defn"} hits)]
    (is (= 1 (count out)))
    (is (= "a.cred" (:ns (first out))))
    (is (= "defn" (:form-type (first out))))))

;; =============================================================================
;; semantic-grep pipeline — Collect mocked
;; =============================================================================

(deftest semantic-grep-blank-query-returns-empty
  (is (= [] (sg/semantic-grep {:query ""})))
  (is (= [] (sg/semantic-grep {:query nil}))))

(deftest semantic-grep-no-backend-returns-empty
  (testing "when carto facade not on classpath, degrade to []"
    (with-redefs [sg/collect-similar (fn [_] [])]
      (is (= [] (sg/semantic-grep {:query "credential resolver"}))))))

(deftest semantic-grep-end-to-end-with-mocked-backend
  (with-redefs [sg/collect-similar
                (fn [{:keys [query]}]
                  (is (= "credential resolver" query))
                  [{:id "1" :content "(defn resolve! [c] ...)"
                    :tags ["carto" "ns:cred.resolver" "form:defn"
                           "vis:public" "qn:cred.resolver/resolve!"]
                    :distance 0.1}
                   {:id "2" :content "(defn lookup [c] ...)"
                    :tags ["carto" "ns:cred.lookup" "form:defn"
                           "vis:public" "qn:cred.lookup/lookup"]
                    :distance 0.4}])]
    (let [out (sg/semantic-grep {:query "credential resolver" :limit 10})]
      (is (= 2 (count out)))
      (is (= "cred.resolver/resolve!" (:qn (first out))))
      (is (= 0.9 (:score (first out)))))))

(deftest semantic-grep-respects-limit
  (with-redefs [sg/collect-similar
                (fn [_]
                  (mapv (fn [i]
                          {:id (str i) :content (str "(defn f" i " [])")
                           :tags ["qn:n/f" "form:defn"]
                           :distance (* 0.01 i)})
                        (range 50)))]
    (is (= 5 (count (sg/semantic-grep {:query "x" :limit 5}))))))

(deftest semantic-grep-applies-secondary-filters
  (with-redefs [sg/collect-similar
                (fn [_]
                  [{:id "1" :content "(defn a [])"
                    :tags ["qn:cred/a" "ns:cred" "form:defn" "vis:public"]
                    :distance 0.1}
                   {:id "2" :content "(def b 1)"
                    :tags ["qn:cred/b" "ns:cred" "form:def" "vis:public"]
                    :distance 0.2}])]
    (let [out (sg/semantic-grep {:query "x" :form-type "defn"})]
      (is (= 1 (count out)))
      (is (= "cred/a" (:qn (first out)))))))

(deftest semantic-grep-drops-hits-without-qn
  (with-redefs [sg/collect-similar
                (fn [_]
                  [{:id "1" :content "x" :tags ["carto"] :distance 0.1}
                   {:id "2" :content "y" :tags ["qn:n/y"] :distance 0.2}])]
    (let [out (sg/semantic-grep {:query "x"})]
      (is (= 1 (count out)))
      (is (= "n/y" (:qn (first out)))))))
