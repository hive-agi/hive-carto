(ns hive-carto.cartography.scan.alias-edge-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.alias-edge :as alias-edge]
            [hive-carto.cartography.scan.collectors :as collectors]
            [hive-carto.cartography.scan.edge :as edge]
            [malli.core :as m]))

(defn- temp-source
  [source]
  (let [file (doto (java.io.File/createTempFile "carto-def-alias-" ".clj")
               (.deleteOnExit))]
    (spit file source)
    (.getAbsolutePath file)))

(def source
  "(ns facade.api
     (:require [impl.core :as impl]
               [refer.core :refer [referred]]))

   (def direct impl.core/run)
   (def aliased impl/run)
   (def referred-alias referred)
   (def documented \"compatibility export\" impl/run)
   (def local-value local-target)
   (def invoked (impl/run))
   (def literal 42)")

(def ids
  {"facade.api/direct"         "direct-id"
   "facade.api/aliased"        "aliased-id"
   "facade.api/referred-alias" "referred-alias-id"
   "facade.api/documented"     "documented-id"
   "facade.api/local-value"    "local-id"
   "facade.api/invoked"        "invoked-id"
   "impl.core/run"             "run-id"
   "refer.core/referred"       "referred-id"})

(deftest source-facts-only-recognize-single-cross-ns-var-inits
  (testing "qualified, aliased, referred, and documented re-exports resolve"
    (is (= #{["facade.api/direct" "impl.core/run"]
             ["facade.api/aliased" "impl.core/run"]
             ["facade.api/referred-alias" "refer.core/referred"]
             ["facade.api/documented" "impl.core/run"]}
           (into #{} (map (juxt :from-qn :to-qn))
                 (alias-edge/source->def-aliases source "wrong.fallback")))))
  (testing "local symbols, calls, and literals are not alias facts"
    (is (= 4 (count (alias-edge/source->def-aliases source "facade.api"))))))

(deftest temp-file-collector-emits-dedicated-resolved-edges
  (let [file  (temp-source source)
        edges (alias-edge/collect-def-alias-edges {file "facade.api"} ids)]
    (is (= #{["direct-id" "run-id"]
             ["aliased-id" "run-id"]
             ["referred-alias-id" "referred-id"]
             ["documented-id" "run-id"]}
           (into #{} (map (juxt :from :to)) edges)))
    (is (= #{:def-alias} (set (map :relation edges))))
    (is (= #{:automated} (set (map :source-type edges))))
    (is (= #{1.0} (set (map :confidence edges))))
    (is (= #{file} (set (map :file edges))))
    (is (every? #(m/validate edge/CollectedEdge %) edges))))

(deftest shared-scan-collector-folds-def-alias-edges-into-call-family
  (let [file       (temp-source source)
        collector  (:collect-call-fn
                    (collectors/build-collectors
                     {:call-graph []
                      :var-defs []
                      :file-ns {file "facade.api"}
                      :collect-call (fn [_ _] [])
                      :collect-proto (fn [_ _] [])
                      :collect-edn (fn [_ _] [])}))
        alias-edges (filter #(= :def-alias (:relation %)) (collector ids))]
    (is (= 4 (count alias-edges)))
    (is (= #{"run-id" "referred-id"} (set (map :to alias-edges))))))
