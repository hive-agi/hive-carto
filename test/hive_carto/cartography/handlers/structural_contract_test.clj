;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.structural-contract-test
  "Contract-driven facets for the pure routing + coercion core of
   `cartography.handlers.structural`, read back from its own `m/=>`
   contracts through `contract-io`.

   `AstText` pools s-expression text, identifier text, keywords, prose, regex
   syntax, blanks and ast-grep wildcards, so `classify-ast-param` reaches all
   three routes and `name-route` both its quoted and regex readings. The
   handlers themselves are pinned by the existing structural-grep
   characterization / loud / ns-edit-validation tests."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.handlers.structural :as st]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: an s-expression routes to structural-search unless form filters
;; ride along; identifier text routes to a name filter; prose is refused.
(hst/deftrifecta-from-schema classify-routes-by-shape
  st/classify-ast-param
  {:in  (cio/in #'st/classify-ast-param)
   :out (cio/out #'st/classify-ast-param)
   :rel (fn [[_k v params] {:keys [route]}]
          (cond
            (and (st/sexp-text? v) (seq (st/form-filters params))) (= :refuse route)
            (st/sexp-text? v) (contains? #{:structural-search :refuse} route)
            (and (not (st/ast-value? (:name-pattern params))) (st/name-route v)) (= :name-pattern route)
            :else (= :refuse route)))
   :golden-path "test/golden/carto/structural-classify.edn"
   :n-cases 8
   :num-tests 300})

;; THEOREM: name-route strips an ns prefix / keyword colon, refuses text with
;; inner whitespace, and otherwise answers a regex filter.
(hst/deftrifecta-from-schema name-route-answers-a-regex-filter
  st/name-route
  {:in  [:cat [:schema st/AstText]]
   :out (cio/out #'st/name-route)
   :rel (fn [[v] out]
          (let [t (.trim (str v))]
            (if (or (= "" t) (re-find #"\s" t))
              (nil? out)
              (and (= "regex" (:match-mode out))
                   (if (st/regex-source? t)
                     (= t (:name-pattern out))
                     (.startsWith ^String (:name-pattern out) "\\Q"))))))
   :golden-path "test/golden/carto/structural-name-route.edn"
   :n-cases 8
   :num-tests 300})

(deftest name-route-readings
  (is (= {:name-pattern "\\Qfoo-bar\\E" :match-mode "regex"} (st/name-route "foo-bar")))
  (is (= {:name-pattern "\\Qf\\E" :match-mode "regex"} (st/name-route "my.ns/f")))
  (is (= {:name-pattern "\\Qkw\\E" :match-mode "regex"} (st/name-route ":ns/kw")))
  (is (= {:name-pattern "^a|b$" :match-mode "regex"} (st/name-route "^a|b$")))
  (is (nil? (st/name-route "two words")))
  (is (nil? (st/name-route "   "))))

;; THEOREM: ast-param answers the first of :pattern / :query that carries a
;; request, as [key value], and nil when neither does.
(hst/deftrifecta-from-schema ast-param-picks-the-first-request
  st/ast-param
  {:in  (cio/in #'st/ast-param)
   :out (cio/out #'st/ast-param)
   :rel (fn [[params] out]
          (let [k (some #(when (st/ast-value? (get params %)) %) [:pattern :query])]
            (= out (when k [k (get params k)]))))
   :num-tests 300})

;; THEOREM: form-filters lists exactly the requested filters, in fixed order.
(hst/deftrifecta-from-schema form-filters-in-fixed-order
  st/form-filters
  {:in  (cio/in #'st/form-filters)
   :out (cio/out #'st/form-filters)
   :rel (fn [[params] out]
          (= out (filterv #(st/ast-value? (get params %)) [:name-pattern :form-type :arity :ns-pattern])))
   :golden-path "test/golden/carto/structural-form-filters.edn"
   :n-cases 6
   :num-tests 200})

;; THEOREM: coerce-limit is positive, and equals a positive integer input.
(hst/deftrifecta-from-schema limit-is-always-a-positive-cap
  st/coerce-limit
  {:in  [:cat [:or [:int {:min -3 :max 500}] [:string {:gen/elements ["7" " 12 " "0" "x" ""]}] :nil :keyword]]
   :out (cio/out #'st/coerce-limit)
   :rel (fn [[v] out]
          (cond (and (integer? v) (pos? v)) (= out v)
                (and (string? v) (= " 12 " v)) (= 12 out)
                (and (string? v) (= "7" v)) (= 7 out)
                :else (= 50 out)))
   :golden-path "test/golden/carto/structural-coerce-limit.edn"
   :n-cases 6
   :num-tests 300})

;; THEOREM: limit-matches keeps at most lim matches, counts what it kept, and
;; reports the uncapped total.
(hst/deftrifecta-from-schema limit-matches-caps-and-counts
  st/limit-matches
  {:in  [:cat [:or [:map [:error :string]]
               [:map [:command :string] [:count :int] [:matches [:vector {:gen/max 8} :int]]]]
         [:int {:min 1 :max 6}]]
   :out (cio/out #'st/limit-matches)
   :rel (fn [[answer lim] out]
          (if (:error answer)
            (= out answer)
            (and (= (:count out) (count (:matches out)) (min lim (count (:matches answer))))
                 (= (:total out) (count (:matches answer)))
                 (= (:truncated? out) (> (count (:matches answer)) lim)))))
   :num-tests 200})

;; THEOREM: segment-wildcards rewrites the ast-grep rest wildcards to fresh
;; ?&restN variables that collide with none the pattern already holds.
(deftest segment-wildcards-numbers-past-existing-rests
  (is (= '(f ?&rest2 ?&rest1) (st/segment-wildcards '(f $$$ ?&rest1))))
  (is (= '(g ?x) (st/segment-wildcards '(g $X))))
  (is (thrown? clojure.lang.ExceptionInfo (st/segment-wildcards '(h $1)))))

(deftest coercions
  (testing "match-mode"
    (is (= :glob (st/coerce-match-mode ":glob")))
    (is (nil? (st/coerce-match-mode "fuzzy"))))
  (testing "op"
    (is (= :add-require (st/coerce-op ":add-require")))
    (is (nil? (st/coerce-op 3))))
  (testing "arity"
    (is (= :variadic (st/coerce-arity "variadic")))
    (is (= #{1 2} (st/coerce-arity ["1" 2])))
    (is (nil? (st/coerce-arity {:a 1}))))
  (testing "name-pattern"
    (is (= 'f (st/coerce-name-pattern 'f)))
    (is (nil? (st/coerce-name-pattern 1))))
  (is (true? (st/regex-source? "^a")))
  (is (false? (st/regex-source? "a?b")))
  (is (false? (st/regex-source? "a|(")) "a regex that does not compile is not regex syntax"))

(deftest handlers-refuse-missing-params
  (doseq [[h params] [[st/handle-structural-search {}]
                      [st/handle-try-finally-scan {}]
                      [st/handle-ensure-require {:file "/tmp/x.clj"}]
                      [st/handle-ns-edit {}]
                      [st/handle-structural-grep {:pattern "(a)" :query "b"}]]]
    (let [r (h params)]
      (is (= "text" (:type r)))
      (is (.contains ^String (:text r) "error")))))

(deftest ns-edit-validation-names-what-is-wrong
  (is (= :carto/ns-edit-missing-op (:error-type (st/validate-ns-edit-params {}))))
  (is (= :carto/ns-edit-unknown-op (:error-type (st/validate-ns-edit-params {:op "frob"}))))
  (is (= [:ns] (:missing (st/validate-ns-edit-params {:op "add-require"}))))
  (is (nil? (st/validate-ns-edit-params {:op "add-require" :ns "a.b"}))))

(deftest-contract-coverage every-structural-handler-fn-is-contracted
  {:paths  ["src/hive_carto/cartography/handlers/structural.clj"]
   :exempt {}})
