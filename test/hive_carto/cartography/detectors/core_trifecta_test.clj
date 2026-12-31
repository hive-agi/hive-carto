;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.core-trifecta-test
  "Facets for the detector registry, driven by its `m/=>` contracts. Every
   test registers only `:zz-` keys and removes them afterwards, so the
   registry the rest of the suite sees is untouched."
  (:require [clojure.string]
            [clojure.test :refer [deftest is use-fixtures]]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.cartography.detectors.core :as dcore]
            [hive-carto.test-support.contract-io :as cio]))

(def ^:private raw-results
  "A detector's raw output, hostile on purpose: out-of-range, non-numeric and
   missing confidences, blank and missing qns, non-map junk."
  [:vector {:max 8}
   [:or
    [:map [:qn [:enum "a/b" "" "  " "c/d"]]
     [:confidence {:optional true} [:or :double :int :string :nil]]]
    :string :int :nil]])

(defn- run-with
  "Register a detector answering `results` under :zz-gen, run it, unregister it."
  [results]
  (dcore/register! :zz-gen {:run-fn (constantly results)})
  (try (dcore/run-detector :zz-gen {:scope "s"})
       (finally (dcore/unregister! :zz-gen))))

(defn- clamp [c] (cond (not (number? c)) 0.0 (< c 0.0) 0.0 (> c 1.0) 1.0 :else (double c)))

;; THEOREM: the dispatcher keeps exactly the maps with a non-blank :qn, in
;; order, each with its confidence clamped into [0, 1].
(hst/deftrifecta-from-schema run-detector-normalizes-raw-output
  run-with
  {:in  raw-results
   :out (cio/out #'dcore/run-detector)
   :rel (fn [raw out]
          (= out (vec (for [m raw
                            :when (and (map? m) (string? (:qn m))
                                       (not (clojure.string/blank? (:qn m))))]
                        (update m :confidence clamp)))))
   :num-tests 200})

(use-fixtures :each (fn [t] (try (t) (finally (doseq [k [:zz-a :zz-b :zz-gen]] (dcore/unregister! k))))))

(deftest-golden registry-lifecycle
  "test/golden/hive-carto/detectors-core-registry.edn"
  (let [a  (dcore/register! :zz-a {:run-fn (fn [_] []) :description "first"})
        b  (dcore/register! "zz-b" {:run-fn (fn [_] [{:qn "x/y" :confidence 2}])
                                    :footprint {:params-keys #{:scope :limit}}})
        a2 (dcore/register! :zz-a {:run-fn (fn [_] [])})
        listed    (filterv #(#{"zz-a" "zz-b"} (:key %)) (dcore/list-detectors))
        by-string (some? (dcore/get-detector "zz-a"))
        missing   [(dcore/get-detector nil) (dcore/get-detector 7) (dcore/detector-footprint :zz-none)]
        ck        [(dcore/cache-key :zz-a {:scope "s" :ns-pattern "p" :limit 3})
                   (dcore/cache-key "zz-b" {:scope "s" :ns-pattern "p" :limit 3})
                   (dcore/cache-key :zz-none {:scope "s"})]
        run       (dcore/run-detector :zz-b {})
        unknown   (try (dcore/run-detector :zz-none {})
                       (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))
        bad       (try (dcore/register! :zz-a {:run-fn :not-a-fn})
                       (catch clojure.lang.ExceptionInfo e (ex-message e)))
        unreg     [(dcore/unregister! :zz-a) (dcore/get-detector :zz-a)]]
    {:a            (dissoc a :run-fn :code-version)
     :b-footprint  (:footprint b)
     :reregistered (> (:code-version a2) (:code-version a))
     :listed       listed
     :by-string    by-string
     :missing      missing
     :cache-key    ck
     :run          run
     :unknown      unknown
     :bad-run-fn   bad
     :unregister   unreg}))

(deftest run-fn-failure-carries-the-schema-explanation
  (dcore/register! :zz-a {:run-fn (fn [_] (throw (ex-info "bad" {:error :schema/invalid
                                                                :explanation {:limit ["should be an int"]}})))})
  (let [data (try (dcore/run-detector :zz-a {}) nil
                  (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= ::dcore/run-fn-failed (:type data)))
    (is (= {:limit ["should be an int"]} (:explanation data)))))
