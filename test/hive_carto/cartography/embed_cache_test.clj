;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.embed-cache-test
  "Content embedded once is not sent to the embedder again, answers come back
   positionally and identical, and a failed batch stays a failure."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.embed-cache :as ec]))

(use-fixtures :each (fn [t] (ec/clear!) (try (t) (finally (ec/clear!)))))

(defn- recording-embedder
  "-> [calls-atom embed-fn]; each text embeds to [(count text) 0.5]."
  []
  (let [calls (atom [])]
    [calls (fn [texts]
             (swap! calls conj (vec texts))
             (mapv (fn [t] [(double (count t)) 0.5]) texts))]))

(deftest only-unseen-text-reaches-the-embedder
  (let [[calls f] (recording-embedder)]
    (is (= [[1.0 0.5] [2.0 0.5]] (ec/embed-batch f ["a" "bb"])))
    (testing "a second batch sends only the new text, once, and answers positionally"
      (is (= [[2.0 0.5] [3.0 0.5] [1.0 0.5] [3.0 0.5]]
             (ec/embed-batch f ["bb" "ccc" "a" "ccc"])))
      (is (= [["a" "bb"] ["ccc"]] @calls)))
    (testing "a fully cached batch makes no call at all"
      (ec/embed-batch f ["a" "bb" "ccc"])
      (is (= 2 (count @calls))))))

(deftest a-cached-answer-is-the-same-vector-of-doubles
  (let [[_ f] (recording-embedder)
        fresh  (first (ec/embed-batch f ["xyz"]))
        cached (first (ec/embed-batch f ["xyz"]))]
    (is (= fresh cached))
    (is (vector? cached))
    (is (every? #(instance? Double %) cached))))

(deftest a-failed-or-misaligned-batch-is-nil-and-caches-nothing
  (is (nil? (ec/embed-batch (constantly nil) ["a"])))
  (is (nil? (ec/embed-batch (constantly [[1.0]]) ["a" "b"])))
  (let [[calls f] (recording-embedder)]
    (ec/embed-batch f ["a" "b"])
    (is (= [["a" "b"]] @calls) "nothing from the failed batches was held")))

(def ^:private twenty (mapv #(str "text-" %) (range 20)))

(deftest a-failure-keeps-the-chunks-before-it-and-stops
  (let [[calls f] (recording-embedder)
        n         (atom 0)
        failing   (fn [texts] (if (= 2 (swap! n inc)) (throw (ex-info "queue full" {})) (f texts)))
        {:keys [vectors stopped]} (ec/embed-some failing twenty)]
    (is (= "queue full" stopped))
    (is (= 2 @n) "the embedder that failed is not asked again")
    (is (= (concat (repeat ec/chunk-size true) (repeat (- 20 ec/chunk-size) false))
           (map some? vectors)))
    (testing "the next run sends only what is still missing"
      (reset! calls [])
      (is (= {:vectors (mapv (fn [t] [(double (count t)) 0.5]) twenty)} (ec/embed-some f twenty)))
      (is (= (subvec twenty ec/chunk-size) (vec (apply concat @calls)))))))

(deftest embed-some-names-why-it-stopped
  (is (= {:vectors [nil] :stopped :no-answer} (ec/embed-some (constantly nil) ["a"])))
  (is (= {:vectors [nil nil] :stopped "the embedder answered 1 vectors for 2 texts"}
         (ec/embed-some (constantly [[1.0]]) ["a" "b"])))
  (is (= {:vectors []} (ec/embed-some (fn [_] (throw (ex-info "not reached" {}))) []))))

(deftest distinct-text-gets-distinct-keys
  (is (not= (ec/text-key "a") (ec/text-key "b")))
  (is (= (ec/text-key "same") (ec/text-key "same"))))
