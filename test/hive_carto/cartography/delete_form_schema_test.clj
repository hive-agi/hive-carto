(ns hive-carto.cartography.delete-form-schema-test
  "Public ABI guard for duplicate-safe coordinate deletion."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.op-schemas :as ops]
            [hive-spi.schema.derive :as der]))

(deftest delete-form-target-line-is-derived-and-strictly-typed
  (ops/install!)
  (let [op (der/compile-op :carto/delete-form-args)]
    (testing "integer coordinates pass through the public op schema"
      (is ((:validate op) {:qn "carto.coordinate/foo" :target-line 7})))
    (testing "string coordinates are rejected before comparison in the handler"
      (is (not ((:validate op) {:qn "carto.coordinate/foo" :target-line "7"}))))
    (testing "the generated MCP input surface advertises the coordinate"
      (is (contains? (ops/input-properties) :target-line)))))
