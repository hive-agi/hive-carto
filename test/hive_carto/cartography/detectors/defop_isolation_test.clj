(ns hive-carto.cartography.detectors.defop-isolation-test
  "MACRO-SYS-CARTO-0 seam prerequisites:

     (a) defop-test leaves nothing behind: its arg schema and its demo detector
         exist only while its own tests run;
     (c) a detector whose schema gate refuses its params says WHY: the gate's
         :explanation reaches the run-detector failure;
     (d) a schema-projected detector's advertised :input-schema keys are all
         part of its cache identity (footprint :params-keys), so two calls
         that differ in an advertised param never share a cache row."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [hive-spi.schema.registry :as sreg]
            [hive-carto.cartography.detectors.all]
            [hive-carto.cartography.detectors.cache]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.defop :as defop]))

;; -----------------------------------------------------------------------------
;; (a) no leak
;; -----------------------------------------------------------------------------

(def ^:private defop-test-ns 'hive-carto.cartography.detectors.defop-test)
(def ^:private op-args-key :hive-carto.cartography.detectors.defop-test/op-args)

(deftest defop-test-leaves-no-schema-or-detector-behind
  (require defop-test-ns :reload)
  (testing "loading the namespace registers nothing"
    (is (not (contains? (sreg/registered) op-args-key))))
  (testing "running its tests registers nothing that outlives them"
    (clojure.test/test-vars (filter (comp :test meta) (vals (ns-interns defop-test-ns))))
    (is (not (contains? (sreg/registered) op-args-key)))
    (is (not-any? #(re-find #"demo" (str (:key %))) (detectors/list-detectors)))))

;; -----------------------------------------------------------------------------
;; (c) the gate's explanation survives run-detector
;; -----------------------------------------------------------------------------

(def ^:private gated-key :defop-isolation-gated)

(deftest a-schema-refusal-carries-its-explanation
  (detectors/register! gated-key
                       (defop/schema->detector "defop-isolation-gated" "d"
                         [:map [:scope :string]] (fn [_] [])
                         {:params-keys #{:scope}}))
  (try
    (let [data (try (detectors/run-detector gated-key {:limit 3}) nil
                    (catch clojure.lang.ExceptionInfo e (ex-data e)))]
      (is (= :hive-carto.cartography.detectors.core/run-fn-failed (:type data)))
      (is (= {:scope ["missing required key"]} (:explanation data))
          "the gate's explanation is carried, not dropped")
      (is (re-find #"missing required key" (str (:cause data)))
          ":cause names the refused key"))
    (finally (detectors/unregister! gated-key))))

(deftest any-other-failure-keeps-its-message
  (detectors/register! gated-key {:name "defop-isolation-gated" :description "d"
                                  :run-fn (fn [_] (throw (ex-info "boom" {:error :other})))})
  (try
    (let [data (try (detectors/run-detector gated-key {}) nil
                    (catch clojure.lang.ExceptionInfo e (ex-data e)))]
      (is (= "boom" (:cause data)))
      (is (not (contains? data :explanation))))
    (finally (detectors/unregister! gated-key))))

;; -----------------------------------------------------------------------------
;; (d) ratchet: advertised keys are cache identity
;; -----------------------------------------------------------------------------

(def ^:private post-run-keys
  @(resolve 'hive-carto.cartography.detectors.cache/post-run-keys))

(defn- schema-key-drift
  "{detector-key #{advertised-key-missing-from-params-keys}} over every
   registered detector carrying :input-schema. Keys applied after the run
   (:limit, :min-confidence) are not cache identity and are exempt."
  []
  (into {}
        (for [{k :key} (detectors/list-detectors)
              :let     [kw    (keyword k)
                        entry (detectors/get-detector kw)]
              :when    (:input-schema entry)
              :let     [advertised (set (keys (get-in entry [:input-schema :properties])))
                        declared   (set (:params-keys (detectors/detector-footprint kw)))
                        missing    (set/difference advertised declared post-run-keys)]]
          [kw missing])))

(def ^:private ratchet-sound :defop-isolation-sound)
(def ^:private ratchet-drift :defop-isolation-drift)

(defn- register-ratchet-fixtures! []
  (detectors/register! ratchet-sound
                       (defop/schema->detector "defop-isolation-sound" "d"
                         [:map [:scope :string] [:depth {:optional true} :int]
                          [:limit {:optional true} :int]]
                         (fn [_] []) {:params-keys #{:scope :depth}}))
  (detectors/register! ratchet-drift
                       (defop/schema->detector "defop-isolation-drift" "d"
                         [:map [:scope :string] [:depth {:optional true} :int]]
                         (fn [_] []) {:params-keys #{:scope}})))

(deftest the-ratchet-sees-schema-projected-detectors
  (register-ratchet-fixtures!)
  (try
    (let [drift (schema-key-drift)]
      (testing "non-vacuous: the walk reaches schema-projected detectors"
        (is (contains? drift ratchet-sound))
        (is (contains? drift ratchet-drift)))
      (testing "it tells a sound footprint from a drifted one"
        (is (empty? (get drift ratchet-sound)))
        (is (= #{:depth} (get drift ratchet-drift)))))
    (finally
      (detectors/unregister! ratchet-sound)
      (detectors/unregister! ratchet-drift))))

(deftest every-registered-input-schema-key-is-cache-identity
  (doseq [[k missing] (schema-key-drift)]
    (testing (str k)
      (is (empty? missing)
          "an advertised param missing from :params-keys shares cache rows across its values"))))
