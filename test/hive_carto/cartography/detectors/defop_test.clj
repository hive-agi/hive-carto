(ns hive-carto.cartography.detectors.defop-test
  "defcarto-op projects a carto detector from ONE registered malli schema: the
   run-fn's coerce+validate guard and the detector's :input-schema both derive
   from the schema."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-spi.schema.registry :as sreg]
            [hive-carto.cartography.detectors.defop :as defop]
            [hive-carto.cartography.detectors.core :as detectors]))

(def ^:private demo-key
  "BARE key: list-detectors publishes (name k), so a namespaced key could
   collide with a real detector of the same name."
  :defop-test-demo-op)

(defn- with-op-args
  "::op-args exists only while this namespace's tests run. The schema and the
   detector registries are process-global; anything left there leaks into
   every later suite (ratchet-conflict-ceiling reads it)."
  [f]
  (sreg/register! ::op-args [:map [:scope :string] [:limit {:optional true} :int]])
  (try (f)
       (finally
         (detectors/unregister! demo-key)
         (sreg/deregister-all! [::op-args]))))

(use-fixtures :once with-op-args)

(defn run-it [{:keys [scope limit]}] [{:qn (str scope "/x") :n (or limit 0)}])

(deftest schema->detector-projects-and-guards
  (let [d (defop/schema->detector "my-op" "finds x" ::op-args run-it)]
    (testing "the detector carries the malli -> JSON-Schema projection"
      (is (= "my-op" (:name d)))
      (is (= "object" (get-in d [:input-schema :type])))
      (is (= #{:scope :limit} (set (keys (get-in d [:input-schema :properties]))))))
    (testing "run-fn coerces+validates params against the SAME schema"
      (is (= [{:qn "a/x" :n 3}] ((:run-fn d) {:scope "a" :limit 3})))
      (is (= :schema/invalid
             (try ((:run-fn d) {:limit 3}) :no-throw
                  (catch clojure.lang.ExceptionInfo e (:error (ex-data e)))))))))

(deftest defcarto-op-registers-a-schema-projected-detector
  ;; The registry is process-global: unregister in finally (and again in the
  ;; :once fixture), or the demo op's :scope/:limit leak into the wire schema
  ;; and every later suite reads them as detector-over-op-schema conflicts
  ;; (ratchet-conflict-ceiling).
  (try
    (let [entry (defop/defcarto-op :defop-test-demo-op
                  {:description "d" :schema ::op-args :run-fn run-it
                   :footprint {:params-keys #{:scope}}})]
      (testing "the macro projects + registers the detector, returning the entry"
        (is (= "defop-test-demo-op" (:name entry)))
        (is (= "object" (get-in entry [:input-schema :type])))
        (is (= [{:qn "z/x" :n 0}] ((:run-fn entry) {:scope "z"})))))
    (finally
      (detectors/unregister! demo-key))))
