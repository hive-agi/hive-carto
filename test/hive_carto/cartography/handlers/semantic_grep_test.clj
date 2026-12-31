;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.semantic-grep-test
  "Boundary tests for handle-semantic-grep — param coercion + envelope shape.

   Pipeline body is mocked at the semantic-grep namespace level so we test
   only the boundary layer's responsibilities: param validation, envelope
   construction, defaults."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.data.json :as json]
            [hive-carto.cartography.handlers.semantic-grep :as h]
            [hive-carto.cartography.semantic-grep :as sg]
            [hive-carto.cartography.config :as config]))

(defn- parse-text [resp]
  (json/read-str (:text resp) :key-fn keyword))

;; =============================================================================
;; Validation
;; =============================================================================

(deftest handle-rejects-blank-query
  (testing "missing query → :error envelope"
    (let [resp (h/handle-semantic-grep {})]
      (is (= "text" (:type resp)))
      (is (re-find #":query" (:text resp))))))

(deftest handle-rejects-empty-string-query
  (let [resp (h/handle-semantic-grep {:query "   "})]
    (is (re-find #":query" (:text resp)))))

;; =============================================================================
;; Envelope shape
;; =============================================================================

(deftest handle-builds-envelope
  (with-redefs [sg/semantic-grep
                (fn [_] [{:qn "n/f" :ns "n" :name "f"
                          :form-type "defn" :visibility "public"
                          :score 0.9 :preview "..." :id "1"}])]
    (let [resp (h/handle-semantic-grep {:query "credential" :scope "test"})
          body (parse-text resp)]
      (is (= "semantic-grep" (:command body)))
      (is (= "credential" (:query body)))
      (is (= "test" (:scope body)))
      (is (= 25 (:limit body)))
      (is (= 1 (:count body)))
      (is (= "n/f" (-> body :results first :qn))))))

(deftest handle-passes-filters-to-pipeline
  (let [captured (atom nil)]
    (with-redefs [sg/semantic-grep (fn [params]
                                     (reset! captured params)
                                     [])]
      (h/handle-semantic-grep {:query      "x"
                               :scope      "s"
                               :limit      5
                               :ns-pattern "cred"
                               :form-type  "defn"
                               :visibility "private"})
      (is (= "x"     (:query @captured)))
      (is (= "s"     (:scope @captured)))
      (is (= 5       (:limit @captured)))
      (is (= "cred"  (:ns-pattern @captured)))
      (is (= "defn"  (:form-type @captured)))
      (is (= "private" (:visibility @captured))))))

(deftest handle-coerces-string-limit
  (let [captured (atom nil)]
    (with-redefs [sg/semantic-grep (fn [p] (reset! captured p) [])]
      (h/handle-semantic-grep {:query "x" :limit "7"})
      (is (= 7 (:limit @captured))))))

(deftest handle-blank-ns-pattern-becomes-nil
  (let [captured (atom nil)]
    (with-redefs [sg/semantic-grep (fn [p] (reset! captured p) [])]
      (h/handle-semantic-grep {:query "x" :ns-pattern "   "})
      (is (nil? (:ns-pattern @captured))))))

(deftest handle-default-scope-when-omitted
  (testing "omitted :scope → envelope carries the resolver's scope"
    (with-redefs [sg/semantic-grep            (fn [_] [])
                  config/resolve-scope-or-pwd (fn [s] (or s "stub-scope"))]
      (let [body (parse-text (h/handle-semantic-grep {:query "x"}))]
        (is (= "stub-scope" (:scope body)))))))
