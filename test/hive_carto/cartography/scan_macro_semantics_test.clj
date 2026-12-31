(ns hive-carto.cartography.scan-macro-semantics-test
  "Tests dependency-macro semantic definitions promoted into Carto entries."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.collect :as collect]))

(deftest dependency-macro-var-definitions-become-carto-entries
  (let [file     "/tmp/project/src/demo/errors.clj"
        var-defs [{:ns 'demo.errors :name 'CartoError :row 10
                   :defined-by 'hive-dsl.adt/defadt}
                  {:ns 'demo.errors :name 'carto-error :row 10
                   :arglists ["[variant]" "[variant data]"]
                   :defined-by 'hive-dsl.adt/defadt}
                  {:ns 'demo.errors :name 'carto-error? :row 10
                   :arglists ["[value]"]
                   :defined-by 'hive-dsl.adt/defadt}
                  {:ns 'demo.errors :name '->carto-error :row 10
                   :arglists ["[tag]"]
                   :defined-by 'hive-dsl.adt/defadt}
                  {:ns 'demo.errors :name 'handle! :row 20
                   :arglists ["[request]"]
                   :defined-by 'vendor.dsl/defhandler}]
        entries  (collect/var-defs->entries var-defs file "demo.errors")
        ctor     (get entries "demo.errors/carto-error")
        handler  (get entries "demo.errors/handle!")]
    (testing "defadt and an arbitrary dependency macro expose generated vars"
      (is (= #{"demo.errors/CartoError"
               "demo.errors/carto-error"
               "demo.errors/carto-error?"
               "demo.errors/->carto-error"
               "demo.errors/handle!"}
             (set (keys entries))))
      (is (= "(defn carto-error ([variant] [variant data]))"
             (:content ctor)))
      (is (contains? (set (:tags ctor)) "macro-generated"))
      (is (contains? (set (:tags ctor))
                     "defined-by:hive-dsl.adt/defadt"))
      (is (contains? (set (:tags handler))
                     "defined-by:vendor.dsl/defhandler")))
    (testing "physical structural form remains authoritative on duplicate qn"
      (let [structural {"demo.errors/CartoError"
                        {:type "snippet"
                         :content "(defadt CartoError :carto/oops)"
                         :tags ["structural"]
                         :duration "long"}}
            merged     (collect/merge-var-def-entries
                        structural var-defs file "demo.errors")]
        (is (= (get structural "demo.errors/CartoError")
               (get merged "demo.errors/CartoError")))
        (is (some? (get merged "demo.errors/carto-error")))))))
