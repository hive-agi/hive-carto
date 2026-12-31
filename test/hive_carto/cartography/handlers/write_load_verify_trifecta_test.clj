(ns hive-carto.cartography.handlers.write-load-verify-trifecta-test
  "Standalone write-form load verification through its live-compiler port."
  (:require [clojure.data.json :as json]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn write-load-outcome
  "Exercise a positional single-file edit without a KG or running compiler.
   Returns only stable observables, leaving the temp file to the JVM cleanup."
  [failure?]
  (let [f (doto (java.io.File/createTempFile "write-load-verify-" ".clj")
            (.deleteOnExit))
        path (.getAbsolutePath f)
        original "(ns demo.load-verify)\n(defn value [] :old)\n"
        calls (atom [])]
    (spit f original)
    (let [response (binding [form-ops/*load-verifier*
                             (fn [files & [qns]]
                               (swap! calls conj [files qns])
                               (if (and failure? (= 1 (count @calls)))
                                 {:load-ok? false :load-results [{:file path :status :error
                                                                  :error "compiler refused"}]}
                                 {:load-ok? true :load-results [{:file path :status :ok}]}))]
                     (form-ops/handle-write-form
                      {:file path :target-line 2 :new-body "(defn value [] :new)"
                       :verify-load? true :rollback-on-load-fail? true}))
          result (json/read-str (:text response) :key-fn keyword)]
      {:failed? (= "load-verify-failed" (:error result))
       :rolled-back? (:rolled-back? result)
       :load-ok? (get-in result [:load-verify :load-ok?])
       :calls (count @calls)
       :targeted? (every? #(= [path] (first %)) @calls)
       :restored? (= original (slurp f))})))

(deftrifecta standalone-write-load-contract
  hive-carto.cartography.handlers.write-load-verify-trifecta-test/write-load-outcome
  {:golden-path "test/golden/hive-carto/write-load-verify.edn"
   :cases {:success false :compile-failure true}
   :gen gen/boolean
   :pred #(and (true? (:targeted? %))
               (if (:failed? %)
                 (and (:rolled-back? %) (:restored? %) (= 2 (:calls %)))
                 (and (:load-ok? %) (false? (:restored? %)) (= 1 (:calls %)))))
   :num-tests 8
   :mutations [["skip-verifier"
                (fn [failure?]
                  {:failed? failure? :rolled-back? false :load-ok? true
                   :calls 0 :targeted? true :restored? true})]]})
